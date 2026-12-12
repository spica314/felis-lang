use super::{Declaration, Replay, natural_divmod::NativeDivision};
use crate::lowering::proofs::kernel::{
    Expr, KResult, Kernel, KernelContext, LeanNumeralType, Level, NaturalFunction,
    NaturalOperation, Sort, apply,
};
use std::sync::{Arc, OnceLock};

impl Replay<'_> {
    pub(super) fn enable_natural_operation(
        &mut self,
        name: u32,
        declaration: &mut Declaration,
        kernel: &mut Kernel,
    ) -> KResult<()> {
        let name_text = self.display_name(name);
        let numeral_carrier = match name_text.as_str() {
            "instOfNatNat" => Some("Nat"),
            "instOfNat" => Some("Int"),
            "Rat.instOfNat" => Some("Rat"),
            _ => None,
        };
        if self.options.checking_steps.is_none()
            && let Some(carrier) = numeral_carrier
        {
            let _ = self.certify_lean_numeral_type(name, declaration, carrier, kernel);
        }
        let function = match name_text.as_str() {
            "Nat.add" => NaturalFunction::Add,
            "Nat.sub" => NaturalFunction::Subtract,
            "Nat.mul" => NaturalFunction::Multiply,
            "Nat.div" => NaturalFunction::Divide,
            "Nat.modCore" | "Nat.mod" => NaturalFunction::Remainder,
            "Nat.pow" => NaturalFunction::Power,
            "Nat.ble" => NaturalFunction::LessEqual,
            "Nat.beq" => NaturalFunction::Equal,
            _ => return Ok(()),
        };
        if !declaration.parameters.is_empty() {
            return Ok(());
        }
        let (Some(naturals), Some(body)) = (self.natural_numbers.clone(), declaration.body.clone())
        else {
            return Ok(());
        };
        let (result_type, booleans) = if matches!(
            function,
            NaturalFunction::LessEqual | NaturalFunction::Equal
        ) {
            let Some((ty, no, yes)) = self.checked_boolean_values()? else {
                return Ok(());
            };
            (ty, Some((no, yes)))
        } else {
            (naturals.family.clone(), None)
        };
        let x = self.fresh();
        let y = self.fresh();
        let expected = Expr::Pi(
            x,
            Arc::new(naturals.family.clone()),
            Arc::new(Expr::Pi(
                y,
                Arc::new(naturals.family.clone()),
                Arc::new(result_type),
            )),
        );
        if !Kernel::new().equal(&declaration.ty, &expected)? {
            return Ok(());
        }

        // Numeric acceleration is optional. An unsuccessful certificate
        // leaves the original checked division implementation available.
        let native = match name_text.as_str() {
            "Nat.div" => Some(NativeDivision::Quotient),
            "Nat.modCore" => Some(NativeDivision::CoreRemainder),
            "Nat.mod" => Some(NativeDivision::Remainder),
            _ => None,
        };
        let function = if let Some(native) = native
            && kernel
                .with_limited_checking(65_536, |kernel| {
                    self.certify_native_divmod(name, declaration, native, kernel)
                })
                .is_err()
        {
            if native != NativeDivision::CoreRemainder {
                return Ok(());
            }
            NaturalFunction::ReduceBody
        } else {
            function
        };

        let original = declaration.reference(name, vec![])?;
        let call = |left, right| apply(apply(original.clone(), left), right);
        let left = Expr::Var(x);
        let right = Expr::Var(y);
        let suc = |term| apply(naturals.successor.clone(), term);
        let zero = &naturals.zero;
        let equations = match function {
            // This mode evaluates the already checked implementation itself.
            NaturalFunction::ReduceBody | NaturalFunction::Divide | NaturalFunction::Remainder => {
                Vec::new()
            }
            NaturalFunction::Add => vec![
                (call(left.clone(), zero.clone()), left.clone()),
                (
                    call(left.clone(), suc(right.clone())),
                    suc(call(left, right)),
                ),
            ],
            NaturalFunction::Subtract => {
                let Some(name) = self.canonical_name_id("Nat.pred") else {
                    return Ok(());
                };
                let Some(predecessor) = self.declarations.get(&name)
                    .filter(|declaration| declaration.parameters.is_empty())
                else {
                    return Ok(());
                };
                let expected = Expr::Pi(
                    x,
                    Arc::new(naturals.family.clone()),
                    Arc::new(naturals.family.clone()),
                );
                let predecessor = predecessor.reference(name, vec![])?;
                let mut kernel = Kernel::new();
                let mut context = KernelContext::from([(x, naturals.family.clone())]);
                if kernel.check(&predecessor, &expected, &mut context).is_err()
                    || !kernel
                        .equal_in(
                            &apply(predecessor.clone(), zero.clone()),
                            zero,
                            &mut context,
                        )
                        .unwrap_or(false)
                    || !kernel
                        .equal_in(
                            &apply(predecessor.clone(), suc(left.clone())),
                            &left,
                            &mut context,
                        )
                        .unwrap_or(false)
                {
                    return Ok(());
                }
                vec![
                    (call(left.clone(), zero.clone()), left.clone()),
                    (
                        call(left.clone(), suc(right.clone())),
                        apply(predecessor, call(left, right)),
                    ),
                ]
            }
            NaturalFunction::Multiply | NaturalFunction::Power => {
                let (operation, base) = if function == NaturalFunction::Multiply {
                    (NaturalFunction::Add, zero.clone())
                } else {
                    (NaturalFunction::Multiply, suc(zero.clone()))
                };
                let Some(&verified) = self.verified_natural_functions.get(&operation) else {
                    return Ok(());
                };
                let prior = self.declarations[&verified].reference(verified, vec![])?;
                let step = apply(
                    apply(prior, call(left.clone(), right.clone())),
                    left.clone(),
                );
                vec![
                    (call(left.clone(), zero.clone()), base),
                    (call(left, suc(right)), step),
                ]
            }
            NaturalFunction::Equal => {
                let (no, yes) = booleans.as_ref().expect("checked Bool values for equality");
                vec![
                    (call(zero.clone(), zero.clone()), yes.clone()),
                    (call(zero.clone(), suc(right.clone())), no.clone()),
                    (call(suc(left.clone()), zero.clone()), no.clone()),
                    (
                        call(suc(left.clone()), suc(right.clone())),
                        call(left, right),
                    ),
                ]
            }
            NaturalFunction::LessEqual => {
                let (no, yes) = booleans
                    .as_ref()
                    .expect("checked Bool values for comparison");
                vec![
                    (call(zero.clone(), right.clone()), yes.clone()),
                    (call(suc(left.clone()), zero.clone()), no.clone()),
                    (
                        call(suc(left.clone()), suc(right.clone())),
                        call(left, right),
                    ),
                ]
            }
        };

        let mut context =
            KernelContext::from([(x, naturals.family.clone()), (y, naturals.family.clone())]);
        // Check ordinary reduction with open variables before publishing the
        // optimized definition. Prior operations must have their own checked
        // equations. A matching name or type alone cannot enable computation.
        if equations.iter().all(|(actual, expected)| {
            Kernel::new()
                .equal_in(actual, expected, &mut context)
                .unwrap_or(false)
        }) {
            let operation = Arc::new(NaturalOperation {
                function,
                naturals,
                ty: declaration.ty.clone(),
                body,
                closed_results: OnceLock::new(),
                booleans,
            });
            if matches!(function, NaturalFunction::Add | NaturalFunction::Subtract | NaturalFunction::Multiply)
                && let Some(projected) = kernel.derive_projected_natural_operation(operation.clone(), x, y)
            {
                Arc::make_mut(&mut self.projected_natural_operations).push(projected);
            }
            declaration.body = Some(Arc::new(Expr::LeanNatOperation(operation)));
            if function != NaturalFunction::ReduceBody {
                self.verified_natural_functions.insert(function, name);
            }
        }
        Ok(())
    }

    fn certify_lean_numeral_type(
        &mut self,
        name: u32,
        declaration: &Declaration,
        carrier: &str,
        kernel: &mut Kernel,
    ) -> KResult<()> {
        let naturals = self.natural_numbers.clone().ok_or("checked Nat not yet available")?;
        let projection = self.checked_named_reference("OfNat.ofNat", vec![Level::number(0)])?;
        let carrier = self.checked_named_reference(carrier, vec![])?;
        let instance = declaration.reference(name, vec![])?;
        let index = self.fresh();
        let mut context = KernelContext::from([(index, naturals.family.clone())]);
        let numeral = apply(
            apply(apply(projection.clone(), carrier.clone()), Expr::Var(index)),
            apply(instance.clone(), Expr::Var(index)),
        );
        // The check establishes the type for every Nat index. Inference can
        // specialize it when both copies of the index are the same literal.
        kernel.with_limited_checking(8192, |kernel| {
            kernel.check(&numeral, &carrier, &mut context)
        })?;
        Arc::make_mut(&mut self.lean_numeral_types).push(LeanNumeralType {
            projection,
            carrier,
            instance,
            naturals,
        });
        Ok(())
    }

    pub(super) fn checked_boolean_values(&self) -> KResult<Option<(Expr, Expr, Expr)>> {
        let Some(boolean) = self.canonical_name_id("Bool") else {
            return Ok(None);
        };
        let Some(constructors) = self.inductive_constructors.get(&boolean) else {
            return Ok(None);
        };
        let [no, yes] = constructors.as_slice() else {
            return Ok(None);
        };
        if self.display_name(*no) != "Bool.false"
            || self.display_name(*yes) != "Bool.true"
            || [boolean, *no, *yes]
                .iter()
                .any(|id| !self.declarations[id].parameters.is_empty())
        {
            return Ok(None);
        }
        let boolean = self.declarations[&boolean].reference(boolean, vec![])?;
        let no = self.declarations[no].reference(*no, vec![])?;
        let yes = self.declarations[yes].reference(*yes, vec![])?;
        let mut kernel = Kernel::new();
        let mut context = KernelContext::new();
        if kernel.sort(&boolean, &mut context)? != Sort::Lean(Level::number(1)) {
            return Ok(None);
        }
        for constructor in [&yes, &no] {
            let ty = kernel.infer(constructor, &mut context)?;
            if !kernel.equal(&ty, &boolean)? {
                return Ok(None);
            }
        }
        Ok(Some((boolean, no, yes)))
    }
}
