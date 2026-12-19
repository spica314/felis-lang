//! Structural decrease and scope tracking for recursive calls.
use super::{Expr, KResult, application_head, spine};
use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet, HashSet},
    sync::Arc,
};

pub(super) fn structural_index(rec: u64, body: &Expr) -> KResult<usize> {
    let mut parameters = vec![];
    let mut term = body;
    while let Expr::Lambda(v, _, b) = term {
        parameters.push(*v);
        term = b;
    }
    for (index, root) in parameters.iter().enumerate() {
        if RecursionGuard::new(rec, index).visit(
            body,
            &BTreeSet::from([*root]),
            &BTreeMap::new(),
            0,
        ) {
            return Ok(index);
        }
    }
    Err("recursive logical definition is not structurally decreasing".into())
}
fn is_smaller(term: &Expr, smaller: &BTreeMap<u64, usize>) -> bool {
    let (head, arguments) = spine(term);
    matches!(head, Expr::Var(id) if smaller.get(id) == Some(&arguments.len()))
}

// Retain verified pieces of the immutable input DAG within one decreasing
// argument check. Branch fields and let aliases can change that judgment.
struct RecursionGuard {
    recursor: u64,
    argument: usize,
    next_scope: usize,
    checked: HashSet<(*const Expr, usize)>,
    #[cfg(test)]
    visited: usize,
}

impl RecursionGuard {
    fn new(recursor: u64, argument: usize) -> Self {
        Self {
            recursor,
            argument,
            next_scope: 0,
            checked: HashSet::new(),
            #[cfg(test)]
            visited: 0,
        }
    }

    fn scope(&mut self) -> usize {
        self.next_scope += 1;
        self.next_scope
    }

    fn shared(
        &mut self,
        term: &Arc<Expr>,
        known: &BTreeSet<u64>,
        smaller: &BTreeMap<u64, usize>,
        scope: usize,
    ) -> bool {
        if Arc::strong_count(term) == 1 || !term.has_scoped_children() {
            return self.visit(term, known, smaller, scope);
        }
        let key = (Arc::as_ptr(term), scope);
        if self.checked.contains(&key) {
            return true;
        }
        if !self.visit(term, known, smaller, scope) {
            return false;
        }
        // The root owns these allocations until the check finishes.
        // Further shared nodes can still be checked if the memo is full.
        if self.checked.len() < 65_536 {
            self.checked.insert(key);
        }
        true
    }

    fn visit(
        &mut self,
        term: &Expr,
        known: &BTreeSet<u64>,
        smaller: &BTreeMap<u64, usize>,
        scope: usize,
    ) -> bool {
        #[cfg(test)]
        {
            self.visited += 1;
        }
        match term {
            Expr::Product(ts) | Expr::Tuple(ts) => {
                ts.iter().all(|t| self.visit(t, known, smaller, scope))
            }
            Expr::Project(t, _) | Expr::LeanProject(t, _, _) => {
                self.visit(t, known, smaller, scope)
            }
            Expr::Var(v) => *v != self.recursor,
            Expr::Apply(..) => {
                let mut head = term;
                let mut args = Vec::new();
                while let Expr::Apply(function, argument) = head {
                    args.push(argument);
                    head = function;
                }
                args.reverse();
                // Visiting every function prefix would collect the same
                // spine repeatedly as its length grows.
                let allowed = if matches!(head, Expr::Var(v) if *v == self.recursor) {
                    args.get(self.argument)
                        .is_some_and(|arg| is_smaller(arg, smaller))
                } else {
                    self.visit(head, known, smaller, scope)
                };
                allowed
                    && args
                        .into_iter()
                        .all(|arg| self.shared(arg, known, smaller, scope))
            }
            Expr::Pi(_, a, b) | Expr::Lambda(_, a, b) | Expr::Fix(_, a, b) => {
                self.shared(a, known, smaller, scope) && self.shared(b, known, smaller, scope)
            }
            Expr::Let(v, t, a, b) => {
                if !self.visit(t, known, smaller, scope) || !self.visit(a, known, smaller, scope) {
                    return false;
                }
                if let Expr::Var(x) = &**a {
                    let known_alias = known.contains(x) && !known.contains(v);
                    let smaller_arity = smaller
                        .get(x)
                        .filter(|arity| smaller.get(v) != Some(*arity));
                    if known_alias || smaller_arity.is_some() {
                        let mut known = known.clone();
                        let mut smaller = smaller.clone();
                        if known_alias {
                            known.insert(*v);
                        }
                        if let Some(arity) = smaller_arity {
                            smaller.insert(*v, *arity);
                        }
                        let scope = self.scope();
                        return self.visit(b, &known, &smaller, scope);
                    }
                }
                self.visit(b, known, smaller, scope)
            }
            Expr::Eliminate(e) => {
                if !self.visit(&e.motive, known, smaller, scope)
                    || !self.visit(&e.scrutinee, known, smaller, scope)
                    || e.lean_k.as_ref().is_some_and(|pairs| {
                        pairs.iter().any(|(left, right)| {
                            !self.visit(left, known, smaller, scope)
                                || !self.visit(right, known, smaller, scope)
                        })
                    })
                {
                    return false;
                }
                let matched = matches!(&*e.scrutinee, Expr::Var(v) if known.contains(v))
                    || is_smaller(&e.scrutinee, smaller);
                for ((_, ct), branch) in e.constructors.iter().zip(&e.branches) {
                    let mut ty = ct;
                    for _ in 0..e.parameters {
                        let Expr::Pi(_, _, b) = ty else {
                            return false;
                        };
                        ty = b;
                    }
                    let mut b = branch;
                    let mut branch_smaller = Cow::Borrowed(smaller);
                    while let Expr::Pi(_, field, rest) = ty {
                        let Expr::Lambda(v, _, body) = b else {
                            return false;
                        };
                        if matched {
                            let mut arity = 0;
                            let mut result = &**field;
                            while let Expr::Pi(_, _, body) = result {
                                arity += 1;
                                result = body;
                            }
                            let head = application_head(result);
                            if matches!(head, Expr::Global(name, _, _, _)
                                if matches!(&*e.family, Expr::Global(family, _, _, _) if name == family))
                                && branch_smaller.get(v) != Some(&arity)
                            {
                                branch_smaller.to_mut().insert(*v, arity);
                            }
                        }
                        ty = rest;
                        b = body;
                    }
                    let branch_scope = if matches!(branch_smaller, Cow::Owned(_)) {
                        self.scope()
                    } else {
                        scope
                    };
                    if !self.visit(b, known, &branch_smaller, branch_scope) {
                        return false;
                    }
                }
                true
            }
            _ => true,
        }
    }
}

#[cfg(test)]
mod tests;
