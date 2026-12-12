//! Diagnostic metadata at existing function and constructor rejection sites.
use super::*;

impl Checker<'_> {
    pub(super) fn annotation_kind_error(
        &self,
        message: &str,
        term: Option<&Term>,
        name: &str,
        expected: Option<String>,
        actual: Option<String>,
    ) -> Error {
        let mut d = self.diagnostic(
            "ETYPE002",
            format!("ownership: {message}"),
            term.and_then(Term::source_span),
        );
        d.expected = expected;
        d.actual = actual;
        if let Some(label) = &mut d.primary {
            label.message = "type annotation rejected here".into();
        }
        if self.kind_parameters.contains_key(name) {
            if let Some(function) = self.state.statement_functions.get(&self.function)
                && let Some(parameter) = function.parameters.iter().find(|p| p.name == name)
                && let Some(label) = self.diagnostic_label(
                    parameter.ty.source_span().or(parameter.span),
                    "type/kind parameter declared here",
                )
            {
                d.related.push(label);
            }
        } else if let Some((_, types)) = self.state.traits {
            types.annotation_contract(&mut d, name);
        }
        Error::Diagnostic(Box::new(d))
    }
    /// Add only metadata observed by the existing builtin annotation check.
    /// No payload validation or constructor resolution is repeated for display.
    pub(super) fn builtin_annotation_error(
        &self,
        message: &str,
        term: Option<&Term>,
        expected: &str,
        actual: Option<String>,
    ) -> Error {
        self.builtin_type_error(err(message), term, expected, actual)
    }
    pub(super) fn builtin_payload_kind_error(
        &self,
        message: &str,
        term: Option<&Term>,
        argument: &Ty,
    ) -> Error {
        let actual = match argument {
            Ty::Type => Some("Type[1]".into()),
            Ty::Kind(super::super::source_types::FrontendKind::Universe(level)) => {
                level.checked_add(1).map(|level| format!("Type[{level}]"))
            }
            // A constructor or kind arrow is not evaluated again for display.
            _ => None,
        };
        self.builtin_annotation_error(message, term, "Type[0]", actual)
    }
    pub(super) fn builtin_type_error(
        &self,
        error: Error,
        term: Option<&Term>,
        expected: &str,
        actual: Option<String>,
    ) -> Error {
        self.function_type_annotation_error(
            error,
            &self.function,
            term,
            expected,
            actual,
            "builtin type annotation rejected here",
        )
    }
    pub(super) fn function_type_annotation_error(
        &self,
        error: Error,
        function: &str,
        term: Option<&Term>,
        expected: &str,
        actual: Option<String>,
        primary_message: &str,
    ) -> Error {
        let Error::Unsupported(message) = error else {
            return error;
        };
        let mut d = self.diagnostic("ETYPE002", message, None);
        d.primary =
            self.diagnostic_label_in(function, term.and_then(Term::source_span), primary_message);
        d.expected = Some(expected.into());
        d.actual = actual;
        if let Some(provenance) = self.state.provenance
            && let Some(identity) = provenance.identities.get(function)
            && let Some(span) = provenance.function_contract_positions.get(identity)
        {
            d.related.push(crate::diagnostic::Label {
                span: *span,
                message: "enclosing function contract declared here".into(),
            });
        }
        Error::Diagnostic(Box::new(d))
    }
    pub(super) fn argument_kind_error(
        &self,
        message: &str,
        term: &Term,
        expected: &Ty,
        actual: &Ty,
    ) -> Error {
        let mut d = self.diagnostic("ETYPE002", message.into(), term.source_span());
        d.expected = Some(type_display::render(expected));
        d.actual = Some(type_display::render(actual));
        Error::Diagnostic(Box::new(d))
    }
    pub(super) fn type_argument_error(
        &self,
        error: Error,
        argument: &Term,
        expected: &Ty,
        callee: &str,
        parameter: &super::super::declarations::StatementFunctionParameter,
    ) -> Error {
        // Preserve existing structured errors and witnesses. Do not evaluate
        // an argument again to infer an actual type for a legacy failure.
        let mut d = match error {
            Error::Unsupported(message) => {
                let mut d = self.diagnostic("ETYPE002", message, argument.source_span());
                d.expected = Some(type_display::render(expected));
                Box::new(d)
            }
            Error::Diagnostic(d) if d.code == "ETYPE002" => d,
            error => return error,
        };
        if let Some(label) = &mut d.primary {
            label.message = "type/kind argument rejected here".into();
        }
        if let Some(label) = self.diagnostic_label_in(
            callee,
            parameter.ty.source_span().or(parameter.span),
            "type/kind parameter declared here",
        ) {
            d.related.push(label);
        }
        Error::Diagnostic(d)
    }
    pub(super) fn constructor_count_error(
        &self,
        constructor: &super::super::declarations::ConstructorSignature,
        actual: usize,
    ) -> Error {
        let mut d = self.diagnostic(
            "EARG001",
            "ownership: constructor arity".into(),
            self.span.get(),
        );
        d.expected = Some(format!("{} arguments", constructor.parameters.len()));
        d.actual = Some(format!("{actual} arguments"));
        if let Some(label) = &mut d.primary {
            label.message = "constructor call has a different number of arguments".into();
        }
        if let Some((_, types)) = self.state.traits {
            types.constructor_contract(
                &mut d,
                &constructor.type_name,
                constructor.span,
                "called constructor declared here",
            );
        }
        Error::Diagnostic(Box::new(d))
    }
    pub(super) fn constructor_parameter_error(
        &self,
        error: Error,
        constructor: &super::super::declarations::ConstructorSignature,
        parameter: &super::super::declarations::ConstructorParameter,
        argument: &Term,
        expected: &Ty,
    ) -> Error {
        // Keep the first cause and any observed actual kind. Metadata must not
        // evaluate arguments again or replace an ownership/effect diagnostic.
        let mut d = match error {
            Error::Unsupported(message) => {
                let mut d = self.diagnostic("ETYPE002", message, argument.source_span());
                d.expected = Some(type_display::render(expected));
                Box::new(d)
            }
            Error::Diagnostic(d) if matches!(d.code, "ETYPE001" | "ETYPE002") => d,
            error => return error,
        };
        if d.code == "ETYPE002"
            && let Some(label) = &mut d.primary
        {
            label.message = "constructor type/kind argument rejected here".into();
        }
        if let Some((_, types)) = self.state.traits {
            types.constructor_contract(
                &mut d,
                &constructor.type_name,
                parameter.ty.source_span().or(parameter.span),
                "constructor parameter declared here",
            );
        }
        Error::Diagnostic(d)
    }
    pub(super) fn argument_count_error(
        &self,
        callee: &str,
        function: &super::super::declarations::StatementFunction,
        actual: usize,
    ) -> Error {
        let mut d = self.diagnostic(
            "EARG001",
            "function argument count mismatch".into(),
            self.span.get(),
        );
        d.expected = Some(format!("{} arguments", function.parameters.len()));
        d.actual = Some(format!("{actual} arguments"));
        if let Some(label) = &mut d.primary {
            label.message = "call has a different number of arguments".into();
        }
        if let Some(provenance) = self.state.provenance
            && let Some(identity) = provenance.identities.get(callee)
            && let Some(span) = provenance.function_contract_positions.get(identity)
        {
            d.related.push(crate::diagnostic::Label {
                span: *span,
                message: "called function contract declared here".into(),
            });
        }
        Error::Diagnostic(Box::new(d))
    }
}
