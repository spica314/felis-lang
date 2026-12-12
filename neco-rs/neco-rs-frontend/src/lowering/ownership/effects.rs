//! Source-backed effect diagnostics; classification remains in the checker.
use super::*;

impl Checker<'_> {
    /// Only associate a direct resolved function call with its declaration.
    /// A nested effect inside an aggregate is not the outer callee's contract.
    pub(super) fn direct_io_function<'t>(&self, term: &'t Term) -> Option<&'t str> {
        let callee = match super::super::ungroup(term) {
            Term::Application { callee, .. } => super::super::ungroup(callee),
            term => term,
        };
        let name = super::super::single_segment_path_name(callee)?;
        self.state
            .statement_functions
            .get(name)
            .is_some_and(|f| f.effect.as_deref() == Some("IO"))
            .then_some(name)
    }

    pub(super) fn effect_error(
        &self,
        code: &'static str,
        message: &str,
        span: Option<neco_rs_parser::Span>,
        callee: Option<&str>,
    ) -> Error {
        let mut diagnostic = self.diagnostic(code, message.into(), span);
        if let Some(label) = &mut diagnostic.primary {
            label.message = match code {
                "EEFFECT001" => "expression requires explicit IO sequencing",
                "ETARGET001" => "call crosses the host/PTX boundary",
                _ => "operation is unavailable in this function's effect context",
            }
            .into();
        }
        if let Some(provenance) = self.state.provenance {
            for (function, message) in [
                (
                    Some(self.function.as_str()),
                    "enclosing function contract declared here",
                ),
                (callee, "called function contract declared here"),
            ] {
                if let Some(identity) = function.and_then(|f| provenance.identities.get(f))
                    && let Some(span) = provenance.function_contract_positions.get(identity)
                {
                    diagnostic.related.push(crate::diagnostic::Label {
                        span: *span,
                        message: message.into(),
                    });
                }
            }
        }
        // The source contract is preserved; do not suggest adding an effect or
        // changing '=' mechanically, since target/ownership rules still apply.
        Error::Diagnostic(Box::new(diagnostic))
    }
}
