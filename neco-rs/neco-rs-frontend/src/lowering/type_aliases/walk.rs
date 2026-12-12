//! Syntax traversal with lexical binders. A local Type binding must shadow an
//! alias just as it shadows an ordinary nominal name. No source text rewriting.
use crate::Result;
use neco_rs_parser::*;
use std::collections::HashSet;
type Bound = HashSet<String>;
type Visit<'a> = dyn FnMut(&mut Term, &Bound) -> Result<()> + 'a;
fn bind(p: &BindingPattern, bound: &mut Bound) {
    match p {
        BindingPattern::Name(n) => {
            bound.insert(n.clone());
        }
        BindingPattern::Tuple(ps) => {
            for p in ps {
                bind(p, bound);
            }
        }
        BindingPattern::Struct { fields, .. } => {
            for (_, p) in fields {
                bind(p, bound);
            }
        }
        BindingPattern::Wildcard => (),
    }
}
fn pattern(p: &mut Pattern, bound: &mut Bound, visit: &mut Visit<'_>) -> Result<()> {
    match p {
        Pattern::Constructor { path, .. } | Pattern::Struct { path, .. } => {
            let mut target = Term::Path(path.clone());
            visit(&mut target, bound)?;
            if let Term::Path(p) = target {
                *path = p;
            }
        }
        _ => (),
    }
    match p {
        Pattern::Bind(n) => {
            bound.insert(n.clone());
        }
        Pattern::Tuple(ps)
        | Pattern::Constructor {
            subpatterns: ps, ..
        } => {
            for p in ps {
                pattern(p, bound, visit)?;
            }
        }
        Pattern::Struct { fields, .. } => {
            for (_, p) in fields {
                pattern(p, bound, visit)?;
            }
        }
        _ => (),
    }
    Ok(())
}
fn function(f: &mut FunctionDeclaration, bound: &Bound, visit: &mut Visit<'_>) -> Result<()> {
    term(&mut f.ty, bound, visit)?;
    let mut bound = bound.clone();
    let mut ty = &f.ty;
    while let Term::Arrow(a) = ty {
        if let ArrowParameter::Binder(b) = &a.parameter {
            bound.insert(b.name.clone());
        }
        ty = &a.result;
    }
    for requirement in &mut f.requirements {
        term(&mut requirement.target, &bound, visit)?;
    }
    block(&mut f.body, &bound, visit)
}
pub fn item(i: &mut Item, bound: &Bound, visit: &mut Visit<'_>) -> Result<()> {
    match i {
        Item::TypeAlias(_) => (), // targets were checked separately in their declaration scope
        Item::Function(f) => function(f, bound, visit)?,
        Item::Model(model) => {
            // Member bodies and guards are lowered and visited as pure functions.
            term(&mut model.state, bound, visit)?;
            for member in &mut model.members {
                term(&mut member.ty, bound, visit)?;
            }
        }
        Item::Struct(d) => {
            term(&mut d.ty, bound, visit)?;
            let mut bound = bound.clone();
            parameters(&d.ty, &mut bound);
            for f in &mut d.fields {
                term(&mut f.ty, &bound, visit)?;
            }
        }
        Item::Type(d) => {
            term(&mut d.ty, bound, visit)?;
            for c in &mut d.constructors {
                term(&mut c.ty, bound, visit)?;
            }
        }
        Item::Trait(d) => {
            term(&mut d.ty, bound, visit)?;
            let mut bound = bound.clone();
            parameters(&d.ty, &mut bound);
            for m in &mut d.methods {
                term(&mut m.ty, &bound, visit)?;
            }
        }
        Item::Implementation(d) => {
            term(&mut d.target, bound, visit)?;
            for m in &mut d.methods {
                function(m, bound, visit)?;
            }
        }
        Item::Prop(d) => {
            term(&mut d.ty, bound, visit)?;
            for c in &mut d.constructors {
                term(&mut c.ty, bound, visit)?;
            }
        }
        Item::Theorem(d) => {
            term(&mut d.statement, bound, visit)?;
            block(&mut d.body, bound, visit)?;
        }
        _ => (),
    }
    Ok(())
}
fn parameters(ty: &Term, bound: &mut Bound) {
    if let Term::Arrow(a) = ty {
        if let ArrowParameter::Binder(b) = &a.parameter {
            bound.insert(b.name.clone());
        }
        parameters(&a.result, bound);
    }
}
fn branch(b: &mut IfStatement, bound: &Bound, visit: &mut Visit<'_>) -> Result<()> {
    term(&mut b.condition, bound, visit)?;
    block(&mut b.then_block, bound, visit)?;
    match &mut b.else_branch {
        Some(ElseBranch::Block(b)) => block(b, bound, visit)?,
        Some(ElseBranch::If(b)) => branch(b, bound, visit)?,
        None => (),
    }
    Ok(())
}
fn loop_(l: &mut LoopStatement, bound: &Bound, visit: &mut Visit<'_>) -> Result<()> {
    for p in &mut l.parameters {
        term(&mut p.binder.ty, bound, visit)?;
        term(&mut p.initial, bound, visit)?;
    }
    let mut bound = bound.clone();
    for p in &l.parameters {
        bound.insert(p.binder.name.clone());
    }
    block(&mut l.body, &bound, visit)
}
fn block(b: &mut Block, bound: &Bound, visit: &mut Visit<'_>) -> Result<()> {
    let mut bound = bound.clone();
    for s in &mut b.statements {
        match s {
            Statement::Let(l) => {
                term(&mut l.ty, &bound, visit)?;
                term(&mut l.value, &bound, visit)?;
                bind(&l.binder, &mut bound);
            }
            Statement::Return(t) | Statement::Expression(t) | Statement::Break(Some(t)) => {
                term(t, &bound, visit)?
            }
            Statement::If(b) => branch(b, &bound, visit)?,
            Statement::Loop(l) => loop_(l, &bound, visit)?,
            Statement::Continue(ts) => {
                for t in ts {
                    term(t, &bound, visit)?;
                }
            }
            Statement::Item(i) => item(i, &bound, visit)?,
            _ => (),
        }
    }
    if let Some(t) = &mut b.tail {
        term(t, &bound, visit)?;
    }
    Ok(())
}
pub fn term(t: &mut Term, bound: &Bound, visit: &mut Visit<'_>) -> Result<()> {
    // Do not revisit an expanded target under the use-site scope: its names
    // already refer to the declaration scope, including colliding nominal names.
    if matches!(t, Term::Path(_)) {
        return visit(t, bound);
    }
    match t {
        Term::Group(t) => term(t, bound, visit)?,
        Term::Tuple(ts) => {
            for t in ts {
                term(t, bound, visit)?;
            }
        }
        Term::Application { callee, arguments } => {
            term(callee, bound, visit)?;
            for t in arguments {
                term(t, bound, visit)?;
            }
        }
        Term::FieldAccess { receiver, .. } | Term::MethodCall { receiver, .. } => {
            term(receiver, bound, visit)?
        }
        Term::StructLiteral { path, fields } => {
            let mut target = Term::Path(path.clone());
            visit(&mut target, bound)?;
            if let Term::Path(p) = target {
                *path = p;
            }
            for f in fields {
                term(&mut f.value, bound, visit)?;
            }
        }
        Term::Block(b) => block(b, bound, visit)?,
        Term::If(b) => branch(b, bound, visit)?,
        Term::Loop(l) => loop_(l, bound, visit)?,
        Term::Match(m) => {
            term(&mut m.scrutinee, bound, visit)?;
            for a in &mut m.arms {
                let mut bound = bound.clone();
                pattern(&mut a.pattern, &mut bound, visit)?;
                if let Some(g) = &mut a.guard {
                    term(g, &bound, visit)?;
                }
                term(&mut a.result, &bound, visit)?;
            }
        }
        Term::Arrow(a) => {
            let mut inner = bound.clone();
            match &mut a.parameter {
                ArrowParameter::Binder(b) => {
                    term(&mut b.ty, bound, visit)?;
                    inner.insert(b.name.clone());
                }
                ArrowParameter::Domain(t) => term(t, bound, visit)?,
            }
            term(&mut a.result, &inner, visit)?;
        }
        Term::Forall(f) => {
            term(&mut f.binder.ty, bound, visit)?;
            let mut bound = bound.clone();
            bound.insert(f.binder.name.clone());
            term(&mut f.body, &bound, visit)?;
        }
        Term::TypedBinder(b) => term(&mut b.ty, bound, visit)?,
        _ => (),
    }
    Ok(())
}
