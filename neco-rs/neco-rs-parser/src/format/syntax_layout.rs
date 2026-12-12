//! Index only actual source AST nodes. Parsing a token suffix as a Term alone
//! can confuse declaration binders or continue states with an application.
use crate::{
    ArrowParameter, Block, ElseBranch, FunctionDeclaration, IfStatement, Item, LoopStatement,
    SourceFile, Span, Statement, Term,
};
use std::collections::BTreeMap;

#[derive(Default)]
pub(super) struct SyntaxLayouts<'a> {
    pub struct_literals: BTreeMap<(usize, usize), &'a [crate::StructLiteralField]>,
    applications: BTreeMap<Option<(usize, usize)>, Vec<&'a Term>>,
    pub arms: BTreeMap<(usize, usize), &'a crate::MatchArm>,
    pub continuations: BTreeMap<(usize, usize), (Span, &'a [Term])>,
}

impl<'a> SyntaxLayouts<'a> {
    pub fn new(source: Option<&'a SourceFile>) -> Self {
        let mut layouts = Self::default();
        if let Some(source) = source {
            for item in &source.items {
                layouts.item(item);
            }
        }
        layouts
    }

    pub fn application(&self, term: &Term) -> bool {
        let key = term.source_span().map(|s| (s.start.r, s.start.c));
        self.applications
            .get(&key)
            .is_some_and(|terms| terms.contains(&term))
    }

    fn name(&mut self, name: &'a crate::DeclaredName) {
        for suffix in &name.suffixes {
            self.term(suffix);
        }
    }

    fn function(&mut self, f: &'a FunctionDeclaration) {
        self.name(&f.name);
        self.term(&f.ty);
        for r in &f.requirements {
            self.term(&r.target);
        }
        self.block(&f.body);
    }

    fn item(&mut self, item: &'a Item) {
        match item {
            Item::Function(f) => self.function(f),
            Item::Theorem(t) => {
                self.name(&t.name);
                self.term(&t.statement);
                self.block(&t.body);
            }
            Item::Model(model) => {
                self.term(&model.state);
                for member in &model.members {
                    self.term(&member.ty);
                    if let crate::ModelMemberKind::Action { guard: Some(guard), .. } = &member.kind {
                        self.term(&guard.condition);
                    }
                    self.block(&member.body);
                }
            }
            Item::Implementation(i) => {
                for p in &i.parameters {
                    self.term(&p.ty);
                }
                for r in &i.requirements {
                    self.term(&r.target);
                }
                self.term(&i.target);
                for f in &i.methods {
                    self.function(f);
                }
            }
            Item::Trait(t) => {
                self.name(&t.name);
                self.term(&t.ty);
                for m in &t.methods {
                    self.term(&m.ty);
                }
            }
            Item::Struct(s) => {
                self.name(&s.name);
                self.term(&s.ty);
                for f in &s.fields {
                    self.term(&f.ty);
                }
            }
            Item::Type(t) => {
                self.name(&t.name);
                self.term(&t.ty);
                for c in &t.constructors {
                    self.name(&c.name);
                    self.term(&c.ty);
                }
            }
            Item::Prop(p) => {
                self.name(&p.name);
                self.term(&p.ty);
                for c in &p.constructors {
                    self.name(&c.name);
                    self.term(&c.ty);
                }
            }
            Item::TypeAlias(t) => self.term(&t.target),
            Item::EntryPoint(_)
            | Item::Use(_)
            | Item::Mod(_)
            | Item::BindBuiltin(_)
            | Item::CompilePtx(_) => {}
        }
    }

    fn block(&mut self, block: &'a Block) {
        for (i, statement) in block.statements.iter().enumerate() {
            match statement {
                Statement::Let(l) => {
                    self.term(&l.ty);
                    self.term(&l.value);
                }
                Statement::If(i) => self.if_(i),
                Statement::Loop(l) => self.loop_(l),
                Statement::Return(t) | Statement::Expression(t) => self.term(t),
                Statement::Break(t) => {
                    if let Some(t) = t {
                        self.term(t);
                    }
                }
                Statement::Continue(states) => {
                    if let Some(Some(span)) = block.statement_spans.get(i) {
                        self.continuations
                            .insert((span.start.r, span.start.c), (*span, states));
                    }
                    for t in states {
                        self.term(t);
                    }
                }
                Statement::Item(i) => self.item(i),
            }
        }
        if let Some(tail) = &block.tail {
            self.term(tail);
        }
    }

    fn if_(&mut self, i: &'a IfStatement) {
        self.term(&i.condition);
        self.block(&i.then_block);
        match &i.else_branch {
            Some(ElseBranch::Block(b)) => self.block(b),
            Some(ElseBranch::If(i)) => self.if_(i),
            None => {}
        }
    }

    fn loop_(&mut self, l: &'a LoopStatement) {
        for p in &l.parameters {
            self.term(&p.binder.ty);
            self.term(&p.initial);
        }
        self.block(&l.body);
    }

    fn term(&mut self, term: &'a Term) {
        match term {
            Term::Application { callee, arguments } => {
                let key = term.source_span().map(|s| (s.start.r, s.start.c));
                self.applications.entry(key).or_default().push(term);
                self.term(callee);
                for a in arguments {
                    self.term(a);
                }
            }
            Term::Group(t)
            | Term::MethodCall { receiver: t, .. }
            | Term::FieldAccess { receiver: t, .. } => self.term(t),
            Term::Tuple(ts) => {
                for t in ts {
                    self.term(t);
                }
            }
            Term::TypedBinder(b) => self.term(&b.ty),
            Term::Block(b) => self.block(b),
            Term::Loop(l) => self.loop_(l),
            Term::If(i) => self.if_(i),
            Term::Match(m) => {
                self.term(&m.scrutinee);
                for a in &m.arms {
                    if let Some(span) = a.span {
                        self.arms.insert((span.start.r, span.start.c), a);
                    }
                    if let Some(g) = &a.guard {
                        self.term(g);
                    }
                    self.term(&a.result);
                }
            }
            Term::StructLiteral { path, fields } => {
                if let Some(span) = path.span {
                    self.struct_literals
                        .insert((span.end.r, span.end.c), fields);
                }
                for f in fields {
                    self.term(&f.value);
                }
            }
            Term::Arrow(a) => {
                match &a.parameter {
                    ArrowParameter::Binder(b) => self.term(&b.ty),
                    ArrowParameter::Domain(t) => self.term(t),
                }
                self.term(&a.result);
            }
            Term::Forall(f) => {
                self.term(&f.binder.ty);
                self.term(&f.body);
            }
            Term::Unit
            | Term::Path(_)
            | Term::StringLiteral(_)
            | Term::CharLiteral(_)
            | Term::IntegerLiteral(_) => {}
        }
    }
}
