//! Resolve qualified declaration/builtin paths before the owned source check.
use super::declarations::{ConstructorSignature, PureFunction, StatementFunction, StructSignature};
use neco_rs_parser::{BindingPattern, Block, ElseBranch, PathExpression, Statement, Term};
use std::collections::HashMap;
use std::rc::Rc;
pub(super) const OWNED_VALUE_BUILTINS: &[&str] = &[
    "arena_fresh_identity",
    "owned_slots_new",
    "owned_slots_len",
    "owned_slots_occupied",
    "owned_slots_take_full",
    "owned_slots_put_empty",
    "owned_slots_free_empty",
    "rc_new",
    "rc_share",
    "rc_read",
    "rc_read_shared",
    "rc_release",
    "leak_box_new",
    "leak_box_read",
    "static_bytes_len",
    "static_bytes_get",
    "array_new",
    "arrayvl_new",
    "array_get",
    "array_share_get",
    "array_share_clone",
    "array_set",
    "array_len",
    "array_clone",
    "$array_clone",
    "array_free",
    "array_vec_free",
    "arrayvl_resize",
    "array_validate_prefix",
    "file_descriptor_code",
];

/// A one-way spelling of the builtin operation identity used by checked calls.
/// Keep it disjoint from lexical bindings and ordinary declaration keys.
pub(super) fn builtin_key(name: &str) -> String {
    if OWNED_VALUE_BUILTINS.contains(&name) {
        format!("@owned:{name}")
    } else if name == "never"
        || super::scalar::scalar_primitive(name).is_some()
        || matches!(name, "bool_and" | "bool_or" | "bool_not")
    {
        format!("@builtin:{name}")
    } else {
        name.into()
    }
}

// Keep local call heads distinct from normalized declarations, including a
// qualified declaration whose internal key happens to equal the local name.
fn shadow(name: &str, names: &mut HashMap<String, String>) {
    names.remove(name);
    names.insert(format!("@call:{name}"), format!("@local:{name}"));
}

fn path(p: &mut PathExpression, names: &HashMap<String, String>) {
    path_in_namespace(p, names, false)
}
fn path_in_namespace(p: &mut PathExpression, names: &HashMap<String, String>, call: bool) {
    let key = std::iter::once("#package")
        .filter(|_| p.token_keyword_package.is_some())
        .chain(p.segments.iter().map(|s| s.lexeme.as_str()))
        .collect::<Vec<_>>()
        .join("::");
    let target = call
        .then(|| names.get(&format!("@call:{key}")))
        .flatten()
        .or_else(|| names.get(&key))
        .cloned()
        .or_else(|| {
            // Type/builtin namespace aliases keep their member suffix. Module
            // aliases never enter this map; exact constructor keys take priority.
            let mut prefix = key.as_str();
            while let Some((parent, _)) = prefix.rsplit_once("::") {
                if let Some(target) = names.get(parent) {
                    return Some(format!("{target}{}", &key[parent.len()..]));
                }
                prefix = parent;
            }
            None
        });
    if let Some(n) = target {
        let mut token = p.segments.last().unwrap().clone();
        token.lexeme = n.clone();
        p.segments = vec![token];
        p.token_keyword_package = None;
    }
}
fn callee(t: &mut Term, names: &HashMap<String, String>) {
    match t {
        Term::Path(p) => path_in_namespace(p, names, true),
        Term::Group(t) => callee(t, names),
        _ => term(t, names),
    }
}
pub(super) fn term(t: &mut Term, names: &HashMap<String, String>) {
    match t {
        Term::Path(p) => path(p, names),
        Term::Group(t) => term(t, names),
        Term::Tuple(ts) => {
            for t in ts {
                term(t, names)
            }
        }
        Term::Application {
            callee: target,
            arguments,
        } => {
            callee(target, names);
            for t in arguments {
                term(t, names)
            }
        }
        Term::FieldAccess { receiver, .. } | Term::MethodCall { receiver, .. } => {
            term(receiver, names)
        }
        Term::StructLiteral { path: p, fields } => {
            path(p, names);
            for f in fields {
                term(&mut f.value, names)
            }
        }
        Term::Block(b) => block(b, names),
        Term::If(b) => branch(b, names),
        Term::Loop(l) => loop_expr(l, names),
        Term::Match(m) => {
            term(&mut m.scrutinee, names);
            for a in &mut m.arms {
                pattern(&mut a.pattern, names);
                let mut scoped = names.clone();
                remove_pattern(&a.pattern, &mut scoped);
                if let Some(guard) = &mut a.guard {
                    term(guard, &scoped);
                }
                term(&mut a.result, &scoped)
            }
        }
        Term::Arrow(a) => {
            let mut scoped = names.clone();
            match &mut a.parameter {
                neco_rs_parser::ArrowParameter::Binder(b) => {
                    term(&mut b.ty, names);
                    shadow(&b.name, &mut scoped);
                }
                neco_rs_parser::ArrowParameter::Domain(t) => term(t, names),
            }
            term(&mut a.result, &scoped)
        }
        Term::Forall(f) => {
            term(&mut f.binder.ty, names);
            let mut scoped = names.clone();
            shadow(&f.binder.name, &mut scoped);
            term(&mut f.body, &scoped)
        }
        Term::TypedBinder(b) => term(&mut b.ty, names),
        _ => {}
    }
}
fn pattern(p: &mut neco_rs_parser::Pattern, names: &HashMap<String, String>) {
    match p {
        neco_rs_parser::Pattern::Constructor {
            path: p,
            subpatterns,
        } => {
            path(p, names);
            for p in subpatterns {
                pattern(p, names);
            }
        }
        neco_rs_parser::Pattern::Tuple(ps) => {
            for p in ps {
                pattern(p, names);
            }
        }
        neco_rs_parser::Pattern::Struct { path: p, fields } => {
            path(p, names);
            for (_, p) in fields {
                pattern(p, names);
            }
        }
        _ => (),
    }
}

fn branch(b: &mut neco_rs_parser::IfStatement, names: &HashMap<String, String>) {
    term(&mut b.condition, names);
    block(&mut b.then_block, names);
    match &mut b.else_branch {
        Some(ElseBranch::Block(b)) => block(b, names),
        Some(ElseBranch::If(b)) => branch(b, names),
        None => {}
    }
}
fn loop_expr(l: &mut neco_rs_parser::LoopStatement, names: &HashMap<String, String>) {
    for p in &mut l.parameters {
        term(&mut p.binder.ty, names);
        term(&mut p.initial, names)
    }
    let mut scoped = names.clone();
    for p in &l.parameters {
        shadow(&p.binder.name, &mut scoped);
    }
    block(&mut l.body, &scoped)
}
fn remove_binding(p: &BindingPattern, names: &mut HashMap<String, String>) {
    match p {
        BindingPattern::Name(n) => {
            shadow(n, names);
        }
        BindingPattern::Tuple(ps) => {
            for p in ps {
                remove_binding(p, names)
            }
        }
        BindingPattern::Struct { fields, .. } => {
            for (_, p) in fields {
                remove_binding(p, names)
            }
        }
        BindingPattern::Wildcard => {}
    }
}
fn remove_pattern(p: &neco_rs_parser::Pattern, names: &mut HashMap<String, String>) {
    match p {
        neco_rs_parser::Pattern::Struct { fields, .. } => {
            for (_, p) in fields {
                remove_pattern(p, names);
            }
        }
        neco_rs_parser::Pattern::Bind(n) => {
            shadow(n, names);
        }
        neco_rs_parser::Pattern::Tuple(subpatterns)
        | neco_rs_parser::Pattern::Constructor { subpatterns, .. } => {
            for p in subpatterns {
                remove_pattern(p, names)
            }
        }
        _ => {}
    }
}
fn block(b: &mut Block, outer: &HashMap<String, String>) {
    let mut scope = outer.clone();

    for s in &mut b.statements {
        let names = &scope;
        match s {
            Statement::Let(b) => {
                term(&mut b.ty, names);
                term(&mut b.value, names);
                remove_binding(&b.binder, &mut scope);
            }
            Statement::Expression(t) => term(t, names),
            Statement::If(b) => branch(b, names),
            Statement::Loop(l) => loop_expr(l, names),
            Statement::Return(t) | Statement::Break(Some(t)) => term(t, names),
            Statement::Continue(ts) => {
                for t in ts {
                    term(t, names)
                }
            }
            _ => {}
        }
    }
    if let Some(t) = &mut b.tail {
        term(t, &scope)
    }
}
pub(super) fn normalize(
    functions: &mut HashMap<String, PureFunction>,
    statement_functions: &mut HashMap<String, StatementFunction>,
    structs: &mut HashMap<String, StructSignature>,
    constructors: &mut HashMap<String, ConstructorSignature>,
    builtin_aliases: &mut HashMap<String, String>,
    names: HashMap<String, String>,
    function_names: HashMap<String, Rc<HashMap<String, String>>>,
) {
    let operations: Vec<_> = builtin_aliases.values().cloned().collect();
    for id in operations {
        builtin_aliases.insert(builtin_key(&id), id);
    }
    for &id in OWNED_VALUE_BUILTINS {
        builtin_aliases.insert(builtin_key(id), id.into());
    }

    for (name, f) in functions {
        let mut scoped = function_names[name].as_ref().clone();
        for p in &mut f.parameters {
            term(&mut p.ty, &scoped);
            shadow(&p.name, &mut scoped);
        }
        term(&mut f.result_ty, &scoped);
        block(&mut f.body, &scoped)
    }
    for (name, f) in statement_functions {
        let mut scoped = function_names[name].as_ref().clone();
        for p in &mut f.parameters {
            term(&mut p.ty, &scoped);
            shadow(&p.name, &mut scoped);
        }
        term(&mut f.result_ty, &scoped);
        block(&mut f.body, &scoped)
    }
    for s in structs.values_mut() {
        for f in &mut s.fields {
            term(&mut f.ty, &names)
        }
    }
    for c in constructors.values_mut() {
        for p in &mut c.parameters {
            term(&mut p.ty, &names)
        }
    }
}
