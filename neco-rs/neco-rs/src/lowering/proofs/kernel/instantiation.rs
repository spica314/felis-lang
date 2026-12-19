//! Specialization of checked expressions and deferred global payloads.
use super::{AddressMap, Expr, KResult, Level, Sort, level::LevelTransformCache};
use std::{collections::BTreeMap, sync::Arc};

/// A closed checked type or definition with a delayed universe substitution.
#[derive(Debug)]
pub(in crate::lowering::proofs) struct UniverseInstance {
    pub template: Arc<Expr>,
    pub(super) levels: Arc<BTreeMap<String, Level>>,
}

impl UniverseInstance {
    pub(super) fn new(template: Arc<Expr>, levels: Arc<BTreeMap<String, Level>>) -> Self {
        Self { template, levels }
    }

    pub(super) fn specialize(&self, levels: &BTreeMap<String, Level>) -> KResult<Option<Self>> {
        let mut memo = None;
        let mut replacements = Vec::new();
        for (index, (name, level)) in self.levels.iter().enumerate() {
            let specialized = level.instantiate_in(levels, &mut memo)?;
            if replacements.is_empty() {
                if specialized == *level {
                    continue;
                }
                // Keep the existing map when there is no change. Copy the
                // checked prefix only when the first replacement is needed.
                replacements.reserve_exact(self.levels.len());
                replacements.extend(
                    self.levels
                        .iter()
                        .take(index)
                        .map(|(name, level)| (name.clone(), level.clone())),
                );
            }
            replacements.push((name.clone(), specialized));
        }
        Ok((!replacements.is_empty()).then(|| {
            Self::new(
                self.template.clone(),
                Arc::new(replacements.into_iter().collect()),
            )
        }))
    }
}

impl Expr {
    pub fn instantiate(&self, levels: &BTreeMap<String, Level>) -> KResult<Self> {
        self.instantiate_with(levels, &mut |_| Ok(()))
    }

    pub(super) fn instantiate_with(
        &self,
        levels: &BTreeMap<String, Level>,
        charge: &mut impl FnMut(usize) -> KResult<()>,
    ) -> KResult<Self> {
        UniverseInstantiation {
            levels,
            defer_payloads: None,
            charge,
            level_memo: None,
            payloads: AddressMap::default(),
            deferred_instances: AddressMap::default(),
        }
        .expression(self, 0)
    }

    /// Charge each visited expression. Nested checked global types and bodies
    /// remain delayed until the kernel actually needs them.
    pub(super) fn instantiate_lean_with(
        &self,
        levels: &Arc<BTreeMap<String, Level>>,
        charge: &mut impl FnMut(usize) -> KResult<()>,
    ) -> KResult<Self> {
        UniverseInstantiation {
            levels,
            defer_payloads: Some(levels.clone()),
            charge,
            level_memo: None,
            payloads: AddressMap::default(),
            deferred_instances: AddressMap::default(),
        }
        .expression(self, 0)
    }

    pub(in crate::lowering::proofs) fn defer_lean_instance(
        body: &Arc<Expr>,
        levels: &Arc<BTreeMap<String, Level>>,
    ) -> KResult<Arc<Expr>> {
        if let Self::LeanUniverseInstance(deferred) = body.as_ref() {
            return Ok(match deferred.specialize(levels)? {
                Some(changed) => Arc::new(Self::LeanUniverseInstance(Arc::new(changed))),
                None => body.clone(),
            });
        }
        Ok(Arc::new(Self::LeanUniverseInstance(Arc::new(
            UniverseInstance::new(body.clone(), levels.clone()),
        ))))
    }
}

struct UniverseInstantiation<'a, F> {
    levels: &'a BTreeMap<String, Level>,
    defer_payloads: Option<Arc<BTreeMap<String, Level>>>,
    charge: &'a mut F,
    // All levels visited here come from the same immutable source expression
    // and use the same universe assignment.
    level_memo: Option<LevelTransformCache>,
    payloads: AddressMap<Arc<Expr>>,
    deferred_instances: AddressMap<Arc<Expr>>,
}

impl<F: FnMut(usize) -> KResult<()>> UniverseInstantiation<'_, F> {
    fn payload(&mut self, term: &Arc<Expr>, depth: usize) -> KResult<Arc<Expr>> {
        // The source graph stays alive for the duration of instantiation.
        let key = Arc::as_ptr(term);
        if let Some(shared) = self.payloads.get(&key) {
            return Ok(shared.clone());
        }
        let instantiated = match self.specialize_expression(term, depth)? {
            Some(changed) => Arc::new(changed),
            None => term.clone(),
        };
        self.payloads.insert(key, instantiated.clone());
        Ok(instantiated)
    }

    fn global_payload(&mut self, term: &Arc<Expr>, depth: usize) -> KResult<Arc<Expr>> {
        let Some(substitution) = &self.defer_payloads else {
            return self.payload(term, depth);
        };
        let key = Arc::as_ptr(term);
        if let Some(shared) = self.deferred_instances.get(&key) {
            return Ok(shared.clone());
        }
        let deferred = Expr::defer_lean_instance(term, substitution)?;
        self.deferred_instances.insert(key, deferred.clone());
        Ok(deferred)
    }

    fn expression(&mut self, term: &Expr, depth: usize) -> KResult<Expr> {
        Ok(self
            .specialize_expression(term, depth)?
            .unwrap_or_else(|| term.clone()))
    }

    // None preserves the original allocation when this node is shared.
    fn specialize_expression(&mut self, term: &Expr, depth: usize) -> KResult<Option<Expr>> {
        (self.charge)(depth)?;
        let levels = self.levels;
        let mut recurse = |t: &Expr| self.expression(t, depth + 1);
        let mut e = |t: &Expr| recurse(t).map(Box::new);
        Ok(Some(match term {
            Expr::Product(ts) => {
                Expr::Product(ts.iter().map(&mut recurse).collect::<KResult<_>>()?)
            }
            Expr::Tuple(ts) => Expr::Tuple(ts.iter().map(&mut recurse).collect::<KResult<_>>()?),
            Expr::Project(t, i) => Expr::Project(e(t)?, *i),
            Expr::LeanProject(t, i, info) => Expr::LeanProject(e(t)?, *i, info.clone()),
            Expr::Eliminate(e) => Expr::Eliminate(Box::new(e.map(&mut recurse)?)),
            Expr::Fix(v, t, b) => {
                Expr::Fix(*v, self.payload(t, depth + 1)?, self.payload(b, depth + 1)?)
            }
            Expr::Sort(Sort::Type(level)) => {
                let specialized = level.instantiate_in(levels, &mut self.level_memo)?;
                if specialized == *level {
                    return Ok(None);
                }
                Expr::Sort(Sort::Type(specialized))
            }
            Expr::Sort(Sort::Lean(level)) => {
                let specialized = level.instantiate_in(levels, &mut self.level_memo)?;
                if specialized == *level {
                    return Ok(None);
                }
                Expr::Sort(Sort::Lean(specialized))
            }
            Expr::Sort(Sort::Prop)
            | Expr::Var(_)
            | Expr::LeanNat(..)
            | Expr::LeanString(..)
            | Expr::LeanNatOperation(_) => return Ok(None),
            Expr::LeanUniverseInstance(body) => match body.specialize(levels)? {
                Some(changed) => Expr::LeanUniverseInstance(Arc::new(changed)),
                None => return Ok(None),
            },
            Expr::LeanNestedRec(group, member, level) => Expr::LeanNestedRec(
                group.clone(),
                *member,
                level.instantiate_in(levels, &mut self.level_memo)?,
            ),
            Expr::LeanQuotElim(kind, constructor, args, ty) => {
                let arguments = args
                    .iter()
                    .map(|level| level.instantiate_in(levels, &mut self.level_memo))
                    .collect::<KResult<Vec<_>>>()?;
                if arguments == *args {
                    return Ok(None);
                }
                Expr::LeanQuotElim(
                    *kind,
                    constructor.clone(),
                    arguments,
                    self.payload(ty, depth + 1)?,
                )
            }
            Expr::Pi(v, a, b) | Expr::Lambda(v, a, b) => {
                let domain = self.payload(a, depth + 1)?;
                let body = self.payload(b, depth + 1)?;
                if Arc::ptr_eq(a, &domain) && Arc::ptr_eq(b, &body) {
                    return Ok(None);
                }
                match term {
                    Expr::Pi(..) => Expr::Pi(*v, domain, body),
                    _ => Expr::Lambda(*v, domain, body),
                }
            }
            Expr::Apply(a, b) => {
                let function = self.payload(a, depth + 1)?;
                let argument = self.payload(b, depth + 1)?;
                if Arc::ptr_eq(a, &function) && Arc::ptr_eq(b, &argument) {
                    return Ok(None);
                }
                Expr::Apply(function, argument)
            }
            Expr::Let(v, a, b, c) => Expr::Let(*v, e(a)?, e(b)?, e(c)?),
            Expr::Global(n, ls, t, b) => {
                let arguments = ls
                    .iter()
                    .map(|level| level.instantiate_in(levels, &mut self.level_memo))
                    .collect::<KResult<Vec<_>>>()?;
                // Checked global payloads are closed over their explicit
                // universe arguments. An unchanged instance shares its payload.
                if arguments == *ls {
                    return Ok(None);
                }
                Expr::Global(
                    n.clone(),
                    arguments,
                    self.global_payload(t, depth + 1)?,
                    b.as_ref()
                        .map(|body| self.global_payload(body, depth + 1))
                        .transpose()?,
                )
            }
        }))
    }
}
