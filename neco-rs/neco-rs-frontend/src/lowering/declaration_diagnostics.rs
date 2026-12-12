//! Source snapshots for declaration/type diagnostics; never participates in lookup.
use super::symbol::DeclarationIdentity;
use crate::{
    Error,
    diagnostic::{Diagnostic, Label},
};
use neco_rs_parser::{
    Item, ParsedPackage, Span,
    source_map::{SourceFileId, SourceMap},
};
use std::collections::HashMap;

#[derive(Clone, Debug, Default)]
pub(super) struct Sources {
    map: SourceMap,
    files: HashMap<DeclarationIdentity, SourceFileId>,
    contracts: HashMap<DeclarationIdentity, Span>,
}
impl Sources {
    pub fn collect(packages: &[ParsedPackage]) -> Self {
        let mut result = Self::default();
        for package in packages {
            for file in &package.source_files {
                let Some(source) = &file.source else { continue };
                let relative = file
                    .path
                    .strip_prefix(&package.root_dir)
                    .unwrap_or(&file.path);
                let id = result.map.register(
                    format!("{}/{}", package.manifest.name, relative.display()),
                    source.clone(),
                );
                for item in &file.syntax.items {
                    let (name, contract) = match item {
                        Item::Type(d) => (&d.name.name, d.name.span),
                        Item::Struct(d) => (&d.name.name, d.name.span),
                        Item::TypeAlias(d) => (&d.name.lexeme, Some(d.name.span)),
                        _ => continue,
                    };
                    let identity = DeclarationIdentity {
                        package: package.manifest.name.clone(),
                        module: super::symbol::module_path(package, file),
                        name: name.clone(),
                    };
                    result.files.insert(identity.clone(), id);
                    if let Some(span) = contract {
                        result.contracts.insert(identity, span);
                    }
                }
            }
        }
        result
    }
    pub fn label(
        &self,
        identity: &DeclarationIdentity,
        span: Option<Span>,
        message: &str,
    ) -> Option<Label> {
        let file = *self.files.get(identity)?;
        let span = self.map.parser_span(file, span?).ok()?;
        Some(Label {
            span,
            message: message.into(),
        })
    }
    pub fn contract(&self, identity: &DeclarationIdentity, message: &str) -> Option<Label> {
        self.label(identity, self.contracts.get(identity).copied(), message)
    }
    pub fn append_contract(&self, diagnostic: &mut Diagnostic, identity: &DeclarationIdentity) {
        let Some(label) = self.contract(identity, "nominal type contract declared here") else {
            return;
        };
        self.append_label(diagnostic, label);
    }
    pub fn append_site(
        &self,
        diagnostic: &mut Diagnostic,
        identity: &DeclarationIdentity,
        span: Option<Span>,
        message: &str,
    ) {
        if let Some(label) = self.label(identity, span, message) {
            self.append_label(diagnostic, label);
        }
    }
    fn append_label(&self, diagnostic: &mut Diagnostic, label: Label) {
        let Ok(file) = self.map.file(label.span.file) else {
            return;
        };
        let id = diagnostic
            .sources
            .register(file.logical_name.clone(), file.source.clone());
        diagnostic.related.push(Label {
            span: neco_rs_parser::source_map::SourceSpan {
                file: id,
                ..label.span
            },
            message: label.message,
        });
    }
    pub fn error(
        &self,
        error: Error,
        site: Option<(&DeclarationIdentity, Option<Span>)>,
        expected: Option<String>,
        actual: Option<String>,
        related: Option<&DeclarationIdentity>,
    ) -> Error {
        let Error::Unsupported(message) = error else {
            return error;
        };
        let mut d = Diagnostic::new("ETYPE002", message, self.map.clone());
        if let Some((identity, span)) = site {
            d.primary = self.label(identity, span, "type/kind rejected here");
        }
        d.expected = expected;
        d.actual = actual;
        if let Some(identity) = related
            && let Some(label) = self.contract(identity, "nominal type contract declared here")
        {
            d.related.push(label);
        }
        Error::Diagnostic(Box::new(d))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use neco_rs_parser::{FilePos, source_map::SourceText};
    #[test]
    fn invalid_or_missing_declaration_metadata_does_not_make_a_label() {
        let identity = DeclarationIdentity {
            package: "test".into(),
            module: vec![],
            name: "S".into(),
        };
        let mut sources = Sources::default();
        let id = sources
            .map
            .register("test/main.fe".into(), SourceText::new("#struct S:i32 {}"));
        sources.files.insert(identity.clone(), id);
        let bad = Span {
            start: FilePos { r: 9, c: 0 },
            end: FilePos { r: 9, c: 1 },
        };
        sources.contracts.insert(identity.clone(), bad);
        let Error::Diagnostic(d) = sources.error(
            Error::Unsupported("retained cause".into()),
            Some((&identity, Some(bad))),
            Some("Type[0]".into()),
            None,
            Some(&identity),
        ) else {
            panic!()
        };
        assert!(d.primary.is_none() && d.related.is_empty());
        assert!(d.to_string().contains("position unavailable"));
        assert!(sources.label(&identity, None, "missing").is_none());
    }
}
