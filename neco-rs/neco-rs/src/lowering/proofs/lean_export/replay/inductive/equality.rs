use super::{
    Declaration, DeclarationKind, Replay, flags_false, global_name, ids, number, singleton,
    universe, wrap,
};
use crate::lowering::proofs::kernel::{Elimination, Expr, KResult, Kernel, KernelContext, Level, Sort, apply};
use neco_rs_json::{JsonEntry, JsonValue};

impl Replay<'_> {
    pub(super) fn check_equality(
        &mut self,
        group: &[JsonEntry],
        family: &[JsonEntry],
        family_name: u32,
    ) -> KResult<()> {
        let ctor = singleton(group, "ctors")?;
        let rec = singleton(group, "recs")?;
        let rule = singleton(rec, "rules")?;
        let ctor_name = self.name_id(ctor, "name")?;
        let rec_name = self.name_id(rec, "name")?;
        if self.display_name(ctor_name) != "Eq.refl" || self.display_name(rec_name) != "Eq.rec" {
            return Err("expected Eq.refl and Eq.rec".into());
        }
        for name in [family_name, ctor_name, rec_name] {
            self.require_fresh_name(name)?;
        }

        let universes = self.parameters(family)?;
        let rec_universes = self.parameters(rec)?;
        let [carrier_level] = universes.as_slice() else {
            return Err("Eq must have one universe parameter".into());
        };
        let [motive_level, rec_carrier_level] = rec_universes.as_slice() else {
            return Err("Eq.rec must have motive and carrier universes".into());
        };
        flags_false(family, &["isRec", "isReflexive", "isUnsafe"])?;
        flags_false(ctor, &["isUnsafe"])?;
        flags_false(rec, &["isUnsafe"])?;
        if rec_carrier_level != carrier_level
            || ids(family, "all")? != [family_name]
            || ids(family, "ctors")? != [ctor_name]
            || number(family, "numParams")? != 2
            || number(family, "numIndices")? != 1
            || number(family, "numNested")? != 0
            || ids(ctor, "levelParams")? != universes
            || number(ctor, "induct")? != family_name
            || number(ctor, "cidx")? != 0
            || number(ctor, "numParams")? != 2
            || number(ctor, "numFields")? != 0
            || ids(rec, "all")? != [family_name]
            || number(rec, "numParams")? != 2
            || number(rec, "numIndices")? != 1
            || number(rec, "numMotives")? != 1
            || number(rec, "numMinors")? != 1
            || super::super::field(rec, "k")? != &JsonValue::Boolean(true)
            || number(rule, "ctor")? != ctor_name
            || number(rule, "nfields")? != 0
        {
            return Err("inconsistent Eq declaration metadata".into());
        }

        let carrier_level = Level::variable(universe(*carrier_level));
        let motive_level = Level::variable(universe(*motive_level));
        let carrier = self.fresh();
        let left = self.fresh();
        let right = self.fresh();
        let motive_right = self.fresh();
        let motive_proof = self.fresh();
        let motive = self.fresh();
        let branch = self.fresh();
        let proof = self.fresh();
        let parameters = [
            (carrier, Expr::Sort(Sort::Lean(carrier_level.clone()))),
            (left, Expr::Var(carrier)),
        ];

        let mut kernel = self.kernel();
        let family_ty = wrap(
            Expr::Pi,
            &parameters,
            wrap(
                Expr::Pi,
                &[(right, Expr::Var(carrier))],
                Expr::Sort(Sort::Lean(Level::number(0))),
            ),
        );
        self.check_equality_type(&mut kernel, family, &universes, &family_ty, "Eq")?;
        let family_decl = Declaration::new(universes.clone(), family_ty, None)?;
        let family_ref = family_decl.reference(family_name, vec![carrier_level.clone()])?;
        self.publish(family_name, family_decl, DeclarationKind::Inductive)?;

        let eq = |endpoint: u64| {
            apply(
                apply(
                    apply(family_ref.clone(), Expr::Var(carrier)),
                    Expr::Var(left),
                ),
                Expr::Var(endpoint),
            )
        };
        let ctor_ty = wrap(Expr::Pi, &parameters, eq(left));
        self.check_equality_type(&mut kernel, ctor, &universes, &ctor_ty, "Eq.refl")?;
        let ctor_decl = Declaration::new(universes, ctor_ty.clone(), None)?;
        let refl = ctor_decl.reference(ctor_name, vec![carrier_level])?;
        let refl = apply(apply(refl, Expr::Var(carrier)), Expr::Var(left));
        self.publish(ctor_name, ctor_decl, DeclarationKind::Constructor)?;

        let motive_ty = wrap(
            Expr::Pi,
            &[
                (motive_right, Expr::Var(carrier)),
                (motive_proof, eq(motive_right)),
            ],
            Expr::Sort(Sort::Lean(motive_level)),
        );
        let motive_at =
            |endpoint, proof| apply(apply(Expr::Var(motive), Expr::Var(endpoint)), proof);
        let branch_ty = motive_at(left, refl);
        let mut prefix = parameters.to_vec();
        prefix.extend([(motive, motive_ty), (branch, branch_ty.clone())]);
        let expected_rule = wrap(Expr::Lambda, &prefix, Expr::Var(branch));
        let rule_ty = wrap(Expr::Pi, &prefix, branch_ty);
        prefix.extend([(right, Expr::Var(carrier)), (proof, eq(right))]);
        let rec_ty = wrap(Expr::Pi, &prefix, motive_at(right, Expr::Var(proof)));
        self.check_equality_type(&mut kernel, rec, &rec_universes, &rec_ty, "Eq.rec")?;

        let claimed = self.term(rule, "rhs", &rec_universes)?;
        let mut context = KernelContext::new();
        kernel
            .check(&claimed, &rule_ty, &mut context)
            .map_err(|error| format!("Eq.rec rule has the wrong type: {error}"))?;
        if !kernel.equal(&claimed, &expected_rule)? {
            return Err("Eq.rec rule disagrees with the derived computation".into());
        }

        let rec_body = wrap(
            Expr::Lambda,
            &prefix,
            Expr::Eliminate(Box::new(Elimination {
                family: Box::new(family_ref),
                parameters: 2,
                equality: false,
                lean_large_elimination: false,
                lean_k: Some(vec![(Expr::Var(left), Expr::Var(right))]),
                constructors: vec![(global_name(ctor_name), ctor_ty)],
                motive: Box::new(Expr::Var(motive)),
                scrutinee: Box::new(Expr::Var(proof)),
                branches: vec![Expr::Var(branch)],
            })),
        );
        let rec_decl = Declaration::new(rec_universes, rec_ty, Some(rec_body))?;
        kernel.check(rec_decl.body.as_ref().unwrap(), &rec_decl.ty, &mut context)?;
        self.publish(rec_name, rec_decl, DeclarationKind::Recursor)
    }

    fn check_equality_type(
        &mut self,
        kernel: &mut Kernel,
        fields: &[JsonEntry],
        universes: &[u32],
        derived: &Expr,
        name: &str,
    ) -> KResult<()> {
        let claimed = self.term(fields, "type", universes)?;
        kernel.sort(&claimed, &mut KernelContext::new())?;
        if !kernel.equal(&claimed, derived)? {
            return Err(format!("{name} type disagrees with the derived type"));
        }
        Ok(())
    }
}
