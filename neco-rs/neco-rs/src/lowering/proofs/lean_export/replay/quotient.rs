use super::{Declaration, DeclarationKind, Replay, field, global_name, string, universe};
use crate::lowering::proofs::kernel::{Expr, KResult, KernelContext, Level, QuotientElimination, Sort, apply};
use neco_rs_json::JsonEntry;
use std::sync::Arc;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum Role {
    Type,
    Constructor,
    Lift,
    Induction,
}

impl Replay<'_> {
    pub(super) fn quotient(&mut self, fields: &[JsonEntry], name: u32) -> KResult<()> {
        let role = match (
            self.display_name(name).as_str(),
            string(field(fields, "kind")?)?,
        ) {
            ("Quot", "type") => Role::Type,
            ("Quot.mk", "ctor") => Role::Constructor,
            ("Quot.lift", "lift") => Role::Lift,
            ("Quot.ind", "ind") => Role::Induction,
            _ => return Err("unexpected Lean quotient name or kind".into()),
        };
        self.require_fresh_name(name)?;
        let parameters = self.parameters(fields)?;
        let levels = parameters
            .iter()
            .map(|id| Level::variable(universe(*id)))
            .collect::<Vec<_>>();
        let ty = self.term(fields, "type", &parameters)?;
        let expected = self.quotient_type(role, &levels)?;

        let mut kernel = self.kernel();
        kernel.sort(&ty, &mut KernelContext::new())?;
        if !kernel.equal(&ty, &expected)? {
            return Err("Lean quotient type differs from its canonical signature".into());
        }
        let body = match role {
            Role::Lift | Role::Induction => {
                let kind = if role == Role::Lift {
                    QuotientElimination::Lift
                } else {
                    QuotientElimination::Induction
                };
                let constructor = self.quotient_names[&Role::Constructor];
                Some(Expr::LeanQuotElim(
                    kind,
                    global_name(constructor).into(),
                    levels,
                    Arc::new(expected.clone()),
                ))
            }
            Role::Type | Role::Constructor => None,
        };
        self.publish(
            name,
            Declaration::new(parameters, expected, body)?,
            DeclarationKind::Quotient,
        )?;
        self.quotient_names.insert(role, name);
        Ok(())
    }

    fn quotient_type(&mut self, role: Role, levels: &[Level]) -> KResult<Expr> {
        let (source, target) = match (role, levels) {
            (Role::Lift, [source, target]) => (source, Some(target)),
            (Role::Type | Role::Constructor | Role::Induction, [source]) => (source, None),
            _ => return Err("wrong number of Lean quotient universe parameters".into()),
        };
        let alpha = self.fresh();
        let relation = self.fresh();
        let alpha_var = Expr::Var(alpha);
        let r_var = Expr::Var(relation);
        let alpha_sort = sort(source.clone());
        let prop = sort(Level::number(0));
        let relation_type = self.binary_relation_type(&alpha_var);
        let over_relation = |body| pi(alpha, alpha_sort.clone(), pi(relation, relation_type, body));
        if role == Role::Type {
            return Ok(over_relation(alpha_sort.clone()));
        }
        let quotient = self.quotient_applied(Role::Type, source, &alpha_var, &r_var)?;
        if role == Role::Constructor {
            return Ok(over_relation(pi(self.fresh(), alpha_var, quotient)));
        }

        let constructor = self.quotient_applied(Role::Constructor, source, &alpha_var, &r_var)?;
        let beta = self.fresh();
        let minor = self.fresh();
        let major = self.fresh();
        let a = self.fresh();
        let beta_var = Expr::Var(beta);
        let a_var = Expr::Var(a);
        let body = if let Some(target) = target {
            let b = self.fresh();
            let proof = self.fresh();
            let f = Expr::Var(minor);
            let b_var = Expr::Var(b);
            let hypothesis = apply(apply(r_var, a_var.clone()), b_var.clone());
            let eq = self.canonical_eq(target.clone())?;
            let result = apply(
                apply(apply(eq, beta_var.clone()), apply(f.clone(), a_var)),
                apply(f, b_var),
            );
            let respects = pi(
                a,
                alpha_var.clone(),
                pi(b, alpha_var.clone(), pi(proof, hypothesis, result)),
            );
            let f_type = pi(self.fresh(), alpha_var, beta_var.clone());
            let result = pi(major, quotient, beta_var);
            pi(
                beta,
                sort(target.clone()),
                pi(minor, f_type, pi(self.fresh(), respects, result)),
            )
        } else {
            let pred = pi(self.fresh(), quotient.clone(), prop);
            let on_mk = pi(
                a,
                alpha_var,
                apply(beta_var.clone(), apply(constructor, a_var)),
            );
            let result = pi(major, quotient, apply(beta_var, Expr::Var(major)));
            pi(beta, pred, pi(minor, on_mk, result))
        };
        Ok(over_relation(body))
    }

    pub(super) fn quotient_sound_type(&mut self, level: Level) -> KResult<Expr> {
        let alpha = self.fresh();
        let relation = self.fresh();
        let a = self.fresh();
        let b = self.fresh();
        let alpha_var = Expr::Var(alpha);
        let r = Expr::Var(relation);
        let a_var = Expr::Var(a);
        let b_var = Expr::Var(b);
        let quotient = self.quotient_applied(Role::Type, &level, &alpha_var, &r)?;
        let constructor = self.quotient_applied(Role::Constructor, &level, &alpha_var, &r)?;
        let equality = apply(
            apply(
                apply(self.canonical_eq(level.clone())?, quotient),
                apply(constructor.clone(), a_var.clone()),
            ),
            apply(constructor, b_var.clone()),
        );
        let hypothesis = apply(apply(r, a_var), b_var);
        let result = pi(self.fresh(), hypothesis, equality);
        let relation_type = self.binary_relation_type(&alpha_var);
        Ok(pi(
            alpha,
            sort(level),
            pi(
                relation,
                relation_type,
                pi(a, alpha_var.clone(), pi(b, alpha_var, result)),
            ),
        ))
    }

    fn binary_relation_type(&mut self, alpha: &Expr) -> Expr {
        pi(
            self.fresh(),
            alpha.clone(),
            pi(self.fresh(), alpha.clone(), sort(Level::number(0))),
        )
    }

    fn quotient_applied(
        &self,
        role: Role,
        level: &Level,
        alpha: &Expr,
        relation: &Expr,
    ) -> KResult<Expr> {
        let name = *self
            .quotient_names
            .get(&role)
            .ok_or("missing checked Lean quotient primitive")?;
        let base = self.declarations[&name].reference(name, vec![level.clone()])?;
        Ok(apply(apply(base, alpha.clone()), relation.clone()))
    }
}

fn sort(level: Level) -> Expr {
    Expr::Sort(Sort::Lean(level))
}

fn pi(id: u64, domain: Expr, codomain: Expr) -> Expr {
    Expr::Pi(id, Arc::new(domain), Arc::new(codomain))
}
