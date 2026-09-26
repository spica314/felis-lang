//! Resolve qualified declaration/builtin paths before the owned source check.
use super::*;
use neco_rs_parser::{Block, PathExpression};
fn path(p: &mut PathExpression, names: &HashMap<String, String>) {
    let key = p
        .segments
        .iter()
        .map(|s| s.lexeme.as_str())
        .collect::<Vec<_>>()
        .join("::");
    if let Some(n) = names.get(&key) {
        let mut token = p.segments.last().unwrap().clone();
        token.lexeme = n.clone();
        p.segments = vec![token];
        p.token_keyword_package = None;
    }
}
fn term(t: &mut Term, names: &HashMap<String, String>) {
    match t {
        Term::Path(p) => path(p, names),
        Term::Group(t) => term(t, names),
        Term::Tuple(ts) => {
            for t in ts {
                term(t, names)
            }
        }
        Term::Application { callee, arguments } => {
            term(callee, names);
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
                term(&mut a.result, &scoped)
            }
        }
        Term::Arrow(a) => {
            match &mut a.parameter {
                neco_rs_parser::ArrowParameter::Binder(b) => term(&mut b.ty, names),
                neco_rs_parser::ArrowParameter::Domain(t) => term(t, names),
            }
            term(&mut a.result, names)
        }
        Term::Forall(f) => {
            term(&mut f.binder.ty, names);
            term(&mut f.body, names)
        }
        Term::TypedBinder(b) => term(&mut b.ty, names),
        _ => {}
    }
}
fn pattern(p: &mut neco_rs_parser::Pattern, names: &HashMap<String, String>) {
    if let neco_rs_parser::Pattern::Constructor {
        path: p,
        subpatterns,
    } = p
    {
        path(p, names);
        for p in subpatterns {
            pattern(p, names)
        }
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
        scoped.remove(&p.binder.name);
    }
    block(&mut l.body, &scoped)
}
fn remove_binding(p: &BindingPattern, names: &mut HashMap<String, String>) {
    match p {
        BindingPattern::Name(n) => {
            names.remove(n);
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
        neco_rs_parser::Pattern::Bind(n) => {
            names.remove(n);
        }
        neco_rs_parser::Pattern::Constructor { subpatterns, .. } => {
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
            Statement::Break(Some(t)) => term(t, names),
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
pub(super) fn normalize(state: &mut LoweringState, mut names: HashMap<String, String>) {
    for id in [
        "rc_new",
        "rc_share",
        "rc_read",
        "rc_release",
        "static_bytes_len",
        "static_bytes_get",
        "array_new",
        "arrayvl_new",
        "array_get",
        "array_set",
        "array_len",
        "array_clone",
        "array_free",
        "arrayvl_resize",
    ] {
        state
            .builtin_aliases
            .insert(format!("@owned:{id}"), id.into());
    }
    for name in state.statement_functions.keys() {
        names.remove(name);
    }

    for f in state.functions.values_mut() {
        let mut scoped = names.clone();
        for p in &mut f.parameters {
            term(&mut p.ty, &scoped);
            scoped.remove(&p.name);
        }
        term(&mut f.result_ty, &scoped);
        block(&mut f.body, &scoped)
    }
    for f in state.statement_functions.values_mut() {
        let mut scoped = names.clone();
        for p in &mut f.parameters {
            term(&mut p.ty, &scoped);
            scoped.remove(&p.name);
        }
        term(&mut f.result_ty, &scoped);
        block(&mut f.body, &scoped)
    }
    for s in state.structs.values_mut() {
        for f in &mut s.fields {
            term(&mut f.ty, &names)
        }
    }
    for c in state.constructors.values_mut() {
        for p in &mut c.parameters {
            term(&mut p.ty, &names)
        }
    }
}
