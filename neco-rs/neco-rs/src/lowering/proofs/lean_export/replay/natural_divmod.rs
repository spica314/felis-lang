use std::sync::Arc;
use super::{Declaration, Replay};
use crate::lowering::proofs::kernel::{
    Expr, KResult, Kernel, KernelContext, Level, NaturalFunction, Sort, apply,
};

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum NativeDivision {
    Quotient,
    CoreRemainder,
    Remainder,
}

fn apps(function: &Expr, args: impl IntoIterator<Item = Expr>) -> Expr {
    args.into_iter().fold(function.clone(), apply)
}

fn pi(id: u64, ty: &Expr, body: &Expr) -> Expr {
    Expr::Pi(id, Arc::new(ty.clone()), Arc::new(body.clone()))
}

fn lambda(id: u64, ty: Expr, body: Expr) -> Expr {
    Expr::Lambda(id, Arc::new(ty), Arc::new(body))
}

fn typed_eq(
    kernel: &mut Kernel,
    context: &mut KernelContext,
    stage: &str,
    result_type: &Expr,
    a: Expr,
    b: Expr,
) -> KResult<()> {
    kernel
        .check(&a, result_type, context)
        .map_err(|error| format!("{stage} left: {error}"))?;
    kernel
        .check(&b, result_type, context)
        .map_err(|error| format!("{stage} right: {error}"))?;
    if !kernel
        .equal_in(&a, &b, context)
        .map_err(|error| format!("{stage}: {error}"))?
    {
        return Err(format!("{stage}: not definitionally equal"));
    }
    Ok(())
}

impl Replay<'_> {
    pub(super) fn certify_native_divmod(
        &mut self,
        name: u32,
        declaration: &Declaration,
        operation: NativeDivision,
        kernel: &mut Kernel,
    ) -> KResult<()> {
        let naturals = self.natural_numbers.clone().ok_or("missing checked Nat")?;
        let nat = &naturals.family;
        let zero = &naturals.zero;
        let successor = &naturals.successor;
        let succ = |n| apply(successor.clone(), n);

        let Some((bool_type, no, yes)) = self.checked_boolean_values()? else {
            return Err("missing checked Bool".into());
        };
        let nat_le = self.checked_named_reference("Nat.le", vec![])?;
        let nat_lt = self.checked_named_reference("Nat.lt", vec![])?;
        let dec_le = self.checked_named_reference("Nat.decLe", vec![])?;
        let dec_lt = self.checked_named_reference("Nat.decLt", vec![])?;
        let decide = self.checked_named_reference("Decidable.decide", vec![])?;
        let decidable = self.checked_named_reference("Decidable", vec![])?;
        let decidable_id = self.canonical_name_id("Decidable")
            .ok_or("missing checked Decidable metadata")?;
        let ctor_ids = self.inductive_constructors.get(&decidable_id)
            .ok_or("missing checked Decidable metadata")?;
        let [ctor_id] = ctor_ids.as_slice() else {
            return Err("Decidable constructor count".into());
        };
        let intro = self.declarations[ctor_id].reference(*ctor_id, vec![])?;
        let projection = self
            .projections
            .get(&decidable_id)
            .cloned()
            .ok_or("missing Decidable field projection")?;
        if projection.parameters != 1
            || projection.fields != 2
            || projection.proof_only
            || !matches!(&intro, Expr::Global(name, ..) if *name == projection.constructor)
        {
            return Err("Decidable constructor/projection shape".into());
        }
        let dite = self.checked_named_reference("dite", vec![Level::number(1)])?;
        let not = self.checked_named_reference("Not", vec![])?;
        let less_than_successor = self.checked_named_reference("Nat.lt_succ_self", vec![])?;
        let rec_fuel = self.checked_named_reference("Nat.div_rec_fuel_lemma", vec![])?;

        fn verified(replay: &Replay<'_>, function: NaturalFunction) -> KResult<Expr> {
            let id = *replay
                .verified_natural_functions
                .get(&function)
                .ok_or("missing certified prerequisite")?;
            replay.declarations[&id].reference(id, vec![])
        }
        let ble = verified(self, NaturalFunction::LessEqual)?;
        let core = if operation == NativeDivision::Remainder {
            Some(verified(self, NaturalFunction::Remainder)?)
        } else {
            None
        };
        let original = declaration.reference(name, vec![])?;
        let mut ctx = KernelContext::new();
        fn local(replay: &mut Replay<'_>, ctx: &mut KernelContext, ty: Expr) -> Expr {
            let id = replay.fresh();
            ctx.insert(id, ty);
            Expr::Var(id)
        }

        let p = local(self, &mut ctx, Expr::Sort(Sort::Lean(Level::number(0))));
        let np = apply(not.clone(), p.clone());
        let hp = local(self, &mut ctx, p.clone());
        let hn = local(self, &mut ctx, np.clone());
        // Distinct IDs for type binders that do not occur in the result.
        let true_ty = pi(self.fresh(), &p, nat);
        let false_ty = pi(self.fresh(), &np, nat);
        let t = local(self, &mut ctx, true_ty);
        let f = local(self, &mut ctx, false_ty);
        let neutral = local(self, &mut ctx, apply(decidable, p.clone()));
        typed_eq(
            kernel,
            &mut ctx,
            "decide checked projection",
            &bool_type,
            apps(&decide, [p.clone(), neutral.clone()]),
            Expr::LeanProject(Box::new(neutral), 0, projection),
        )?;
        for (witness, branch, value) in [(hp, &t, yes), (hn, &f, no)] {
            let choice = apps(&intro, [p.clone(), value.clone(), witness.clone()]);
            typed_eq(
                kernel,
                &mut ctx,
                "decide constructor",
                &bool_type,
                apps(&decide, [p.clone(), choice.clone()]),
                value,
            )?;
            typed_eq(
                kernel,
                &mut ctx,
                "dite constructor",
                nat,
                apps(
                    &dite,
                    [nat.clone(), p.clone(), choice, t.clone(), f.clone()],
                ),
                apply(branch.clone(), witness),
            )?;
        }

        let x = local(self, &mut ctx, nat.clone());
        let y = local(self, &mut ctx, nat.clone());
        let fuel = local(self, &mut ctx, nat.clone());
        let le = |x, y| apps(&nat_le, [x, y]);
        let lt = |x, y| apps(&nat_lt, [x, y]);
        for (relation, evidence, left) in [
            (
                le(x.clone(), y.clone()),
                apps(&dec_le, [x.clone(), y.clone()]),
                x.clone(),
            ),
            (
                lt(x.clone(), y.clone()),
                apps(&dec_lt, [x.clone(), y.clone()]),
                succ(x.clone()),
            ),
        ] {
            typed_eq(
                kernel,
                &mut ctx,
                "open decider",
                &bool_type,
                apps(&decide, [relation, evidence]),
                apps(&ble, [left, y.clone()]),
            )?;
        }

        if let Some(core) = core {
            typed_eq(
                kernel,
                &mut ctx,
                "mod zero input",
                nat,
                apps(&original, [zero.clone(), y.clone()]),
                zero.clone(),
            )?;
            let n = succ(x);
            let condition = le(y.clone(), n.clone());
            let not_condition = apply(not, condition.clone());
            typed_eq(
                kernel,
                &mut ctx,
                "mod successor input",
                nat,
                apps(&original, [n.clone(), y.clone()]),
                apps(
                    &dite,
                    [
                        nat.clone(),
                        condition.clone(),
                        apps(&dec_le, [y.clone(), n.clone()]),
                        lambda(self.fresh(), condition, apps(&core, [n.clone(), y])),
                        lambda(self.fresh(), not_condition, n),
                    ],
                ),
            )?;
            return Ok(());
        }

        let remainder = operation == NativeDivision::CoreRemainder;
        let sub = verified(self, NaturalFunction::Subtract)?;
        let go = self.checked_named_reference(
            if remainder {
                "Nat.modCore.go"
            } else {
                "Nat.div.go"
            },
            vec![],
        )?;
        // A positive divisor decreases x by at least one in each recursive
        // branch. Starting at succ x, predecessor fuel stays greater than the
        // new x, so ground execution never reaches a zero-fuel branch.
        let positive = lt(zero.clone(), y.clone());
        let hy = local(self, &mut ctx, positive.clone());
        let Expr::Var(hy_id) = hy else { unreachable!() };
        let hf_ty = lt(x.clone(), succ(fuel.clone()));
        let hf = local(self, &mut ctx, hf_ty);
        let lex = le(y.clone(), x.clone());
        let hl = local(self, &mut ctx, lex.clone());
        let Expr::Var(hl_id) = hl else { unreachable!() };
        let default = if remainder { x.clone() } else { zero.clone() };
        let pred_bound = apps(
            &rec_fuel,
            [
                x.clone(),
                y.clone(),
                fuel.clone(),
                hy.clone(),
                hl,
                hf.clone(),
            ],
        );
        let recurse = apps(
            &go,
            [
                y.clone(),
                hy.clone(),
                fuel.clone(),
                apps(&sub, [x.clone(), y.clone()]),
                pred_bound,
            ],
        );
        let result = if remainder { recurse } else { succ(recurse) };
        let not_lex = apply(not.clone(), lex.clone());
        let Expr::Var(not_lex_id) = local(self, &mut ctx, not_lex.clone()) else {
            unreachable!()
        };
        typed_eq(
            kernel,
            &mut ctx,
            "successor fuel",
            nat,
            apps(&go, [y.clone(), hy.clone(), succ(fuel), x.clone(), hf]),
            apps(
                &dite,
                [
                    nat.clone(),
                    lex.clone(),
                    apps(&dec_le, [y.clone(), x.clone()]),
                    lambda(hl_id, lex, result),
                    lambda(not_lex_id, not_lex, default.clone()),
                ],
            ),
        )?;

        let initial_bound = apply(less_than_successor, x.clone());
        let initial = apps(
            &go,
            [y.clone(), hy, succ(x.clone()), x.clone(), initial_bound],
        );
        let not_positive = apply(not, positive.clone());
        let Expr::Var(not_positive_id) = local(self, &mut ctx, not_positive.clone()) else {
            unreachable!()
        };
        typed_eq(
            kernel,
            &mut ctx,
            "wrapper",
            nat,
            apps(&original, [x, y.clone()]),
            apps(
                &dite,
                [
                    nat.clone(),
                    positive.clone(),
                    apps(&dec_lt, [zero.clone(), y]),
                    lambda(hy_id, positive, initial),
                    lambda(not_positive_id, not_positive, default),
                ],
            ),
        )?;
        Ok(())
    }
}
