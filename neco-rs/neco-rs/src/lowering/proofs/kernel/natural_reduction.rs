//! Reduce checked, closed natural-number programs using closures. Lexical
//! bindings hold thunks, so reducing beta redexes does not rebuild the code
//! or duplicate large arguments. A bounded worklist holds suspended forces
//! and eliminations while their arguments are evaluated.
use super::{
    Expr, Kernel, NaturalFunction, NaturalNumbers, SyntaxComparison, decimal_offset,
    natural_constructor,
};
use std::sync::Arc;
use std::{cell::OnceCell, rc::Rc};

#[derive(Clone)]
enum Code<'a> {
    Borrowed(&'a Expr),
    Shared(Arc<Expr>),
}

impl<'a> Code<'a> {
    fn expression(&self) -> &Expr {
        match self {
            Self::Borrowed(term) => term,
            Self::Shared(term) => term.as_ref(),
        }
    }

    fn child(&self, select: impl FnOnce(&Expr) -> &Expr) -> Self {
        match self {
            Self::Borrowed(term) => Self::Borrowed(select(term)),
            Self::Shared(term) => Self::Shared(Arc::new(select(term).clone())),
        }
    }
}

#[derive(Clone)]
struct Closure<'a> {
    code: Code<'a>,
    scope: Option<Rc<Binding<'a>>>,
}

impl<'a> Closure<'a> {
    fn closed(code: Code<'a>) -> Self {
        Self { code, scope: None }
    }

    fn with_code(&self, code: Code<'a>) -> Self {
        Self {
            code,
            scope: self.scope.clone(),
        }
    }

    fn bind(self, id: u64, value: Rc<Thunk<'a>>) -> Self {
        let scope = Some(Rc::new(Binding {
            id,
            value,
            parent: self.scope,
        }));
        Self {
            code: self.code,
            scope,
        }
    }
}

struct Binding<'a> {
    id: u64,
    value: Rc<Thunk<'a>>,
    parent: Option<Rc<Binding<'a>>>,
}

struct Thunk<'a> {
    value: Closure<'a>,
    result: OnceCell<Value<'a>>,
}

impl<'a> Thunk<'a> {
    fn new(value: Closure<'a>) -> Rc<Self> {
        Rc::new(Self {
            value,
            result: OnceCell::new(),
        })
    }
}

#[derive(Clone)]
struct Value<'a> {
    head: Closure<'a>,
    // The first argument is at the end, as in the application work list.
    arguments: Vec<Rc<Thunk<'a>>>,
}

struct Evaluator<'k> {
    kernel: &'k mut Kernel,
    numeric_depth: usize,
}

impl Evaluator<'_> {
    fn force<'a>(&mut self, value: &Thunk<'a>) -> Option<Value<'a>> {
        if let Some(result) = value.result.get() {
            return Some(result.clone());
        }
        let result = self.reduce(value.value.clone())?;
        value.result.set(result.clone()).ok()?;
        Some(result)
    }

    fn reduce<'a>(&mut self, term: Closure<'a>) -> Option<Value<'a>> {
        // Only decoding operands of intrinsic numeric operations recurses
        // into this evaluator. Forcing thunks and choosing branches use frames.
        self.numeric_depth = self.numeric_depth.checked_sub(1)?;
        let value = self.step(term);
        self.numeric_depth += 1;
        value
    }

    fn digits<'a>(&mut self, value: &Thunk<'a>, natural: &NaturalNumbers) -> Option<Arc<str>> {
        let mut current = self.force(value)?;
        let mut added = 0;
        loop {
            let head = current.head.code.expression();
            if let Expr::LeanNat(digits, found) = head
                && core::ptr::eq(natural, found.as_ref())
                && current.arguments.is_empty()
            {
                return Some(decimal_offset(digits, added));
            }
            if current.arguments.is_empty()
                && SyntaxComparison::new(2, None).equal(head, &natural.zero)
            {
                return Some(added.to_string().into());
            }
            if !SyntaxComparison::new(2, None).equal(head, &natural.successor) {
                return None;
            }
            let [prior] = current.arguments.as_slice() else {
                return None;
            };
            added += 1;
            current = self.force(prior)?;
        }
    }
}

type Arguments<'a> = Vec<Rc<Thunk<'a>>>;

enum Evaluation<'a> {
    Term(Closure<'a>, Arguments<'a>),
    Force(Rc<Thunk<'a>>, Arguments<'a>),
    Value(Value<'a>),
}

// A suspended reduction keeps the arguments that followed its head.
// Remembering a thunk resumes the frame above it with the same value.
enum Continuation<'a> {
    Remember(Rc<Thunk<'a>>),
    Apply(Arguments<'a>),
    Project(Closure<'a>, Arguments<'a>),
    Eliminate(Closure<'a>, Arguments<'a>),
    Fix(Closure<'a>, Arguments<'a>, usize),
}

impl Evaluator<'_> {
    fn step<'a>(&mut self, root: Closure<'a>) -> Option<Value<'a>> {
        let mut frames = Vec::new();
        let mut state = Evaluation::Term(root, Vec::new());
        const MAX_PENDING_FRAMES: usize = 8_192;
        loop {
            if frames.len() >= MAX_PENDING_FRAMES {
                return None;
            }
            state = match state {
                Evaluation::Term(mut term, mut pending) => loop {
                    self.kernel.tick().ok()?;
                    match term.code.expression() {
                        Expr::Apply(function, argument) => {
                            pending
                                .push(Thunk::new(term.with_code(Code::Shared(argument.clone()))));
                            term = term.with_code(Code::Shared(function.clone()));
                        }
                        Expr::Var(id) => {
                            let mut scope = term.scope.as_ref();
                            let binding = loop {
                                let binding = scope?;
                                if binding.id == *id {
                                    break binding;
                                }
                                scope = binding.parent.as_ref();
                            };
                            break Evaluation::Force(binding.value.clone(), pending);
                        }
                        Expr::Global(_, _, _, Some(body)) => {
                            term = Closure::closed(Code::Shared(body.clone()));
                        }
                        Expr::LeanUniverseInstance(body) => {
                            let body = self.kernel.specialize_lean_instance(body).ok()?;
                            term = Closure::closed(Code::Shared(body));
                        }
                        Expr::Lambda(id, _, body) if !pending.is_empty() => {
                            term = term
                                .with_code(Code::Shared(body.clone()))
                                .bind(*id, pending.pop()?);
                        }
                        Expr::Let(id, _, _, _) => {
                            let id = *id;
                            let value = term.code.child(|node| match node {
                                Expr::Let(_, _, value, _) => value,
                                _ => unreachable!(),
                            });
                            let value = Thunk::new(term.with_code(value));
                            term = term
                                .with_code(term.code.child(|node| match node {
                                    Expr::Let(_, _, _, body) => body,
                                    _ => unreachable!(),
                                }))
                                .bind(id, value);
                        }
                        Expr::LeanProject(_, _, info) if !info.proof_only => {
                            let major = term.with_code(term.code.child(|node| match node {
                                Expr::LeanProject(major, _, _) => major,
                                _ => unreachable!(),
                            }));
                            frames.push(Continuation::Project(term, pending));
                            break Evaluation::Term(major, Vec::new());
                        }
                        Expr::Eliminate(_) => {
                            let scrutinee = term.with_code(term.code.child(|node| match node {
                                Expr::Eliminate(e) => &e.scrutinee,
                                _ => unreachable!(),
                            }));
                            frames.push(Continuation::Eliminate(term, pending));
                            break Evaluation::Term(scrutinee, Vec::new());
                        }
                        Expr::Fix(id, _, body) => {
                            let major_index =
                                self.kernel.checked_structural_index(*id, body).ok()?;
                            if major_index >= pending.len() {
                                break Evaluation::Value(Value {
                                    head: term,
                                    arguments: pending,
                                });
                            }
                            let major = pending[pending.len() - 1 - major_index].clone();
                            frames.push(Continuation::Fix(term, pending, major_index));
                            break Evaluation::Force(major, Vec::new());
                        }
                        Expr::LeanNatOperation(info) if pending.len() >= 2 => {
                            let len = pending.len();
                            let left = self.digits(&pending[len - 1], &info.naturals);
                            if info.function == NaturalFunction::LessEqual
                                && left.as_deref() == Some("0")
                            {
                                pending.truncate(len - 2);
                                term = Closure::closed(Code::Shared(Arc::new(
                                    info.booleans.as_ref()?.1.clone(),
                                )));
                                continue;
                            }
                            let right = self.digits(&pending[len - 2], &info.naturals);
                            if let Some(result) =
                                left.zip(right).and_then(|(l, r)| info.compute(&l, &r))
                            {
                                self.kernel.record_natural_computation(info.function);
                                pending.truncate(len - 2);
                                term = Closure::closed(Code::Shared(Arc::new(result)));
                            } else {
                                term = Closure::closed(Code::Shared(info.body.clone()));
                            }
                        }
                        Expr::Global(..)
                        | Expr::LeanNat(..)
                        | Expr::Lambda(..)
                        | Expr::LeanNatOperation(..)
                        | Expr::Sort(..) => {
                            break Evaluation::Value(Value {
                                head: term,
                                arguments: pending,
                            });
                        }
                        _ => return None,
                    }
                },
                Evaluation::Force(thunk, pending) => {
                    if !pending.is_empty() {
                        frames.push(Continuation::Apply(pending));
                    }
                    if let Some(result) = thunk.result.get() {
                        Evaluation::Value(result.clone())
                    } else {
                        let closure = thunk.value.clone();
                        frames.push(Continuation::Remember(thunk));
                        Evaluation::Term(closure, Vec::new())
                    }
                }
                Evaluation::Value(value) => match frames.pop() {
                    None => return Some(value),
                    Some(Continuation::Remember(thunk)) => {
                        thunk.result.set(value.clone()).ok()?;
                        Evaluation::Value(value)
                    }
                    Some(Continuation::Apply(mut pending)) => {
                        pending.extend(value.arguments);
                        Evaluation::Term(value.head, pending)
                    }
                    Some(Continuation::Project(term, pending)) => {
                        let Expr::LeanProject(_, field, info) = term.code.expression() else {
                            unreachable!()
                        };
                        let Expr::Global(name, _, _, None) = value.head.code.expression() else {
                            return None;
                        };
                        if name != &info.constructor
                            || *field >= info.fields
                            || value.arguments.len() != info.parameters + info.fields
                        {
                            return None;
                        }
                        let index = value.arguments.len() - 1 - info.parameters - field;
                        Evaluation::Force(value.arguments[index].clone(), pending)
                    }
                    Some(Continuation::Eliminate(term, mut pending)) => {
                        if let Expr::LeanNat(digits, info) = value.head.code.expression() {
                            if !value.arguments.is_empty() {
                                return None;
                            }
                            let major = Closure::closed(Code::Shared(Arc::new(
                                natural_constructor(digits, info),
                            )));
                            frames.push(Continuation::Eliminate(term, pending));
                            Evaluation::Term(major, Vec::new())
                        } else {
                            let Expr::Eliminate(elimination) = term.code.expression() else {
                                unreachable!()
                            };
                            let Expr::Global(name, _, _, None) = value.head.code.expression()
                            else {
                                return None;
                            };
                            let index = elimination
                                .constructors
                                .iter()
                                .position(|(symbol, _)| symbol == name)?;
                            if value.arguments.len() < elimination.parameters
                                || index >= elimination.branches.len()
                            {
                                return None;
                            }
                            let fields = value.arguments.len() - elimination.parameters;
                            pending.extend(value.arguments.into_iter().take(fields));
                            let branch = term.with_code(term.code.child(|node| match node {
                                Expr::Eliminate(e) => &e.branches[index],
                                _ => unreachable!(),
                            }));
                            Evaluation::Term(branch, pending)
                        }
                    }
                    Some(Continuation::Fix(term, pending, major_index)) => {
                        let Expr::Fix(id, _, body) = term.code.expression() else {
                            unreachable!()
                        };
                        if !self.kernel.can_unfold_fix(
                            major_index,
                            body,
                            value.head.code.expression(),
                        ) {
                            return None;
                        }
                        let recursion = Thunk::new(term.clone());
                        let term = term
                            .with_code(Code::Shared(body.clone()))
                            .bind(*id, recursion);
                        Evaluation::Term(term, pending)
                    }
                },
            };
        }
    }
}

pub(super) fn natural_value(
    kernel: &mut Kernel,
    term: &Expr,
    naturals: Arc<NaturalNumbers>,
) -> Option<Expr> {
    let mut evaluator = Evaluator {
        kernel,
        numeric_depth: 64,
    };
    let value = Thunk::new(Closure::closed(Code::Borrowed(term)));
    let digits = evaluator.digits(&value, &naturals)?;
    Some(Expr::LeanNat(digits, naturals))
}

pub(super) fn boolean_value(
    kernel: &mut Kernel,
    term: &Expr,
    constructors: &[String; 2],
) -> Option<Expr> {
    let mut evaluator = Evaluator {
        kernel,
        numeric_depth: 64,
    };
    let value = evaluator.reduce(Closure::closed(Code::Borrowed(term)))?;
    let head = value.head.code.expression();
    if value.arguments.is_empty()
        && matches!(head, Expr::Global(name, _, _, None) if constructors.contains(name))
    {
        Some(head.clone())
    } else {
        None
    }
}

#[cfg(test)]
mod tests {
    use super::super::{Level, Sort};
    use super::*;

    #[test]
    fn closed_evaluation_forces_a_deep_chain_of_let_values() {
        let mut term = Expr::Sort(Sort::Prop);
        for id in 0..1_024 {
            term = Expr::Let(
                id,
                Box::new(Expr::Sort(Sort::Type(Level::number(1)))),
                Box::new(term),
                Box::new(Expr::Var(id)),
            );
        }
        let mut kernel = Kernel::new();
        let mut evaluator = Evaluator {
            kernel: &mut kernel,
            numeric_depth: 64,
        };
        let value = evaluator
            .reduce(Closure::closed(Code::Borrowed(&term)))
            .unwrap();
        assert!(value.arguments.is_empty());
        assert!(matches!(
            value.head.code.expression(),
            Expr::Sort(Sort::Prop)
        ));
    }
}
