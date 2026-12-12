use std::sync::Arc;
use super::{Declaration, DeclarationKind, LeanAxiom, Replay, field, universe};
use crate::lowering::proofs::kernel::{Expr, KResult, Kernel, KernelContext, Level, Sort, apply};
use neco_rs_json::{JsonEntry, JsonValue};

impl Replay<'_> {
    pub(super) fn axiom(&mut self, fields: &[JsonEntry], name: u32) -> KResult<()> {
        let axiom = match self.display_name(name).as_str() {
            "propext" => LeanAxiom::Propext,
            "Quot.sound" => LeanAxiom::QuotSound,
            "Classical.choice" => LeanAxiom::ClassicalChoice,
            _ => return Err("unsupported Lean declaration: axiom".into()),
        };
        if !self.allowed_axioms.contains(&axiom) {
            return Err("unsupported Lean declaration: axiom requires explicit permission".into());
        }
        if field(fields, "isUnsafe")? != &JsonValue::Boolean(false) {
            return Err("only safe Lean axioms are supported".into());
        }
        self.require_fresh_name(name)?;
        let parameters = self.parameters(fields)?;
        let ty = self.term(fields, "type", &parameters)?;
        let mut kernel = self.kernel();
        let mut context = KernelContext::new();
        kernel.sort(&ty, &mut context)?;
        let expected = match axiom {
            LeanAxiom::Propext if parameters.is_empty() => self.propext_type(&mut kernel)?,
            LeanAxiom::Propext => return Err("invalid propext universe parameters".into()),
            LeanAxiom::QuotSound => {
                let [level] = parameters.as_slice() else {
                    return Err("invalid Quot.sound universe parameters".into());
                };
                self.quotient_sound_type(Level::variable(universe(*level)))?
            }
            LeanAxiom::ClassicalChoice => {
                let [level] = parameters.as_slice() else {
                    return Err("invalid Classical.choice universe parameters".into());
                };
                self.classical_choice_type(Level::variable(universe(*level)), &mut kernel)?
            }
        };
        if !kernel.equal(&ty, &expected)? {
            return Err("Lean axiom type differs from its canonical signature".into());
        }
        self.publish(
            name,
            Declaration::new(parameters, ty, None)?,
            DeclarationKind::Axiom,
        )
    }

    fn propext_type(&mut self, kernel: &mut Kernel) -> KResult<Expr> {
        let (iff, intro) = self.checked_singleton_inductive("Iff", "Iff.intro", vec![])?;
        let eq = self.canonical_eq(Level::number(1))?;
        let prop = Expr::Sort(Sort::Lean(Level::number(0)));
        let p = self.fresh();
        let q = self.fresh();
        let p_var = Expr::Var(p);
        let q_var = Expr::Var(q);
        let relation = apply(apply(iff.clone(), p_var.clone()), q_var.clone());
        let arrow = |id, domain, result| Expr::Pi(id, Arc::new(domain), Arc::new(result));
        let quantify = |result| arrow(p, prop.clone(), arrow(q, prop.clone(), result));
        let forward = arrow(self.fresh(), p_var.clone(), q_var.clone());
        let backward = arrow(self.fresh(), q_var.clone(), p_var.clone());
        let intro_ty = quantify(arrow(
            self.fresh(),
            forward,
            arrow(self.fresh(), backward, relation.clone()),
        ));
        let mut context = KernelContext::new();
        kernel.check(&iff, &quantify(prop.clone()), &mut context)?;
        kernel.check(&intro, &intro_ty, &mut context)?;
        let equality = apply(apply(apply(eq, prop.clone()), p_var), q_var);
        Ok(quantify(arrow(self.fresh(), relation, equality)))
    }

    fn classical_choice_type(&mut self, level: Level, kernel: &mut Kernel) -> KResult<Expr> {
        let (nonempty, intro) =
            self.checked_singleton_inductive("Nonempty", "Nonempty.intro", vec![level.clone()])?;
        let alpha = self.fresh();
        let alpha_var = Expr::Var(alpha);
        let alpha_sort = Expr::Sort(Sort::Lean(level));
        let prop = Expr::Sort(Sort::Lean(Level::number(0)));
        let nonempty_alpha = apply(nonempty.clone(), alpha_var.clone());
        let pi = |id, domain, result| Expr::Pi(id, Arc::new(domain), Arc::new(result));
        let quantify = |result| pi(alpha, alpha_sort.clone(), result);
        let mut context = KernelContext::new();
        kernel.check(&nonempty, &quantify(prop), &mut context)?;
        let intro_ty = quantify(pi(self.fresh(), alpha_var.clone(), nonempty_alpha.clone()));
        kernel.check(&intro, &intro_ty, &mut context)?;
        Ok(quantify(pi(self.fresh(), nonempty_alpha, alpha_var)))
    }

    fn checked_singleton_inductive(
        &self,
        family: &str,
        constructor: &str,
        levels: Vec<Level>,
    ) -> KResult<(Expr, Expr)> {
        let missing = || format!("requires checked {family} and its sole constructor {constructor}");
        let family_id = self.canonical_name_id(family).ok_or_else(missing)?;
        self.observe_gap_reference(family_id);
        let [constructor_id] = self.inductive_constructors.get(&family_id)
            .ok_or_else(missing)?.as_slice()
        else {
            return Err(missing());
        };
        let constructor_id = *constructor_id;
        if self.canonical_name_id(constructor) != Some(constructor_id) {
            return Err(missing());
        }
        self.observe_gap_reference(constructor_id);
        Ok((
            self.declarations[&family_id].reference(family_id, levels.clone())?,
            self.declarations[&constructor_id].reference(constructor_id, levels)?,
        ))
    }

    pub(super) fn canonical_eq(&self, level: Level) -> KResult<Expr> {
        // Eq with this name always takes the canonical inductive replay path.
        // Requiring the inductive group prevents use of a same-named definition.
        let eq_id = self.canonical_name_id("Eq").ok_or("requires checked Eq")?;
        self.observe_gap_reference(eq_id);
        if !self.inductive_constructors.contains_key(&eq_id) {
            return Err("requires checked Eq".into());
        }
        self.declarations[&eq_id].reference(eq_id, vec![level])
    }
}
