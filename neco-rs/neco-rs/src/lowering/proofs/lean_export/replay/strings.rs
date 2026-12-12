use super::Replay;
use crate::lowering::proofs::kernel::{Expr, KResult, Kernel, KernelContext, Level, Sort, apply};
use std::sync::Arc;

impl Replay<'_> {
    pub(super) fn checked_string_type(&mut self) -> KResult<Arc<Expr>> {
        if let Some(ty) = &self.string_type {
            return Ok(ty.clone());
        }
        let ty = self.string_literal_type()?;
        self.string_type = Some(ty.clone());
        Ok(ty)
    }

    fn string_literal_type(&mut self) -> KResult<Arc<Expr>> {
        let string = self.checked_named_reference("String", vec![])?;
        let character = self.checked_named_reference("Char", vec![])?;
        let nat = self
            .natural_numbers
            .as_ref()
            .ok_or("string literal construction requires checked Nat")?
            .family
            .clone();
        let list = |name| {
            self.checked_named_reference(name, vec![Level::number(0)])
                .map(|term| apply(term, character.clone()))
        };
        let list_type = list("List")?;
        let nil = list("List.nil")?;
        let cons = list("List.cons")?;
        let char_of_nat = self.checked_named_reference("Char.ofNat", vec![])?;
        let string_of_list = self.checked_named_reference("String.ofList", vec![])?;

        let mut kernel = Kernel::new();
        let mut context = KernelContext::new();
        for ty in [&string, &character, &list_type] {
            if kernel.sort(ty, &mut context)? != Sort::Lean(Level::number(1)) {
                return Err(
                    "string literal construction requires String, Char and List Char in Type 0"
                        .into(),
                );
            }
        }
        let mut arrow = |domain, result| Expr::Pi(self.fresh(), Arc::new(domain), Arc::new(result));
        let rest = arrow(list_type.clone(), list_type.clone());
        let cons_ty = arrow(character.clone(), rest);
        let char_ty = arrow(nat, character);
        let string_ty = arrow(list_type.clone(), string.clone());
        // These checked dependencies can construct a String from the
        // Unicode scalar values in any literal. Keep the compact literal
        // representation instead of normalizing a list of all its scalars.
        for (term, expected) in [
            (nil, list_type),
            (cons, cons_ty),
            (char_of_nat, char_ty),
            (string_of_list, string_ty),
        ] {
            kernel
                .check(&term, &expected, &mut context)
                .map_err(|error| format!("invalid dependency of Lean string literal: {error}"))?;
        }
        Ok(Arc::new(string))
    }
}
