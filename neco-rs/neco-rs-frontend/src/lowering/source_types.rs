//! Source type data and concrete nominal interning. No runtime slots or old IR.
use crate::{Error, Result};
use neco_rs_parser::{Span, Term};
use std::collections::{HashMap, HashSet};

pub(super) const KIND_ANNOTATION_SHAPE: &str = "Type[n] or an arrow between kinds";

/// Exact frontend kind. Arrow domains may themselves be kinds; universes are
/// part of equality and never inferred from runtime layout.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum FrontendKind {
    Universe(u64),
    Arrow(Box<Self>, Box<Self>),
}
impl FrontendKind {
    /// The kind of a universe value is its successor, never Type[0].
    pub(super) fn successor(level: u64) -> Result<Self> {
        level
            .checked_add(1)
            .map(Self::Universe)
            .ok_or_else(|| type_error("Type universe successor overflow"))
    }
    pub(super) fn unary() -> Self {
        Self::Arrow(Box::new(Self::Universe(0)), Box::new(Self::Universe(0)))
    }
    pub(super) fn arity(&self) -> usize {
        match self {
            Self::Universe(_) => 0,
            Self::Arrow(_, result) => 1 + result.arity(),
        }
    }
    #[cfg(test)]
    pub(super) fn first_order_zero(&self) -> bool {
        match self {
            Self::Universe(level) => *level == 0,
            Self::Arrow(domain, result) => {
                **domain == Self::Universe(0) && result.first_order_zero()
            }
        }
    }
}
pub(super) fn frontend_kind(term: &Term) -> Result<FrontendKind> {
    frontend_kind_at(term).map_err(|_| invalid_frontend_kind())
}

fn invalid_frontend_kind() -> Error {
    type_error("kind parameter must be Type universe or an arrow between kinds")
}

/// Return the first rejected leaf from the existing domain-before-result walk.
pub(super) fn frontend_kind_at(term: &Term) -> std::result::Result<FrontendKind, &Term> {
    use neco_rs_parser::ArrowParameter;
    let term = super::ungroup(term);
    if let Term::Arrow(arrow) = term {
        let domain = match &arrow.parameter {
            ArrowParameter::Binder(b) => &b.ty,
            ArrowParameter::Domain(t) => t,
        };
        return Ok(FrontendKind::Arrow(
            Box::new(frontend_kind_at(domain)?),
            Box::new(frontend_kind_at(&arrow.result)?),
        ));
    }
    if super::source_syntax::is_type_universe_annotation(term)
        && let Term::Application { arguments, .. } = term
        && let Some(argument @ Term::IntegerLiteral(level)) = arguments.first()
    {
        return level
            .parse::<u64>()
            .map(FrontendKind::Universe)
            .map_err(|_| argument);
    }
    Err(term)
}

/// Resolved constructor declaration identity. Exact declared kinds include
/// higher-order domains; no runtime pointer represents these frontend values.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum TypeConstructor {
    Rc,
    LeakBox,
    // The second field is the registry-derived collection key, never an alias
    // identity. Unique declarations retain their existing simple internal name.
    Nominal(DeclarationIdentity, String),
}
impl TypeConstructor {
    pub(super) fn name(&self) -> &str {
        match self {
            Self::Rc => "Rc",
            Self::LeakBox => "LeakBox",
            Self::Nominal(_, name) => name,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum SourceType {
    Unit,
    Scalar(String),
    Type,
    Kind(FrontendKind),
    Constructor(TypeConstructor),
    Array(Box<SourceType>, Option<i32>),
    Tuple(Vec<SourceType>),
    Named(String, Vec<SourceType>),
    Never,
}
pub(super) fn parse_type(t: &Term, aliases: &HashMap<String, String>) -> Result<SourceType> {
    parse_type_reporting(t, aliases, &|error, _, _, _| error)
}
pub(super) enum TypeParseSite {
    Builtin,
    KindArrow,
}

/// The same parser and rejection order, with metadata at existing type failures.
pub(super) fn parse_type_reporting(
    t: &Term,
    aliases: &HashMap<String, String>,
    report: &impl Fn(Error, &Term, &str, TypeParseSite) -> Error,
) -> Result<SourceType> {
    use SourceType as Ty;
    fn name(t: &Term) -> Result<String> {
        let Term::Path(p) = super::ungroup(t) else {
            return Err(Error::Unsupported("ownership: invalid type".into()));
        };
        Ok(p.segments
            .iter()
            .map(|s| s.lexeme.as_str())
            .collect::<Vec<_>>()
            .join("::"))
    }
    let builtin =
        |error, term: &Term, expected: &str| report(error, term, expected, TypeParseSite::Builtin);
    Ok(match super::ungroup(t) {
        Term::Arrow(_) => Ty::Kind(frontend_kind_at(t).map_err(|site| {
            report(
                invalid_frontend_kind(),
                site,
                KIND_ANNOTATION_SHAPE,
                TypeParseSite::KindArrow,
            )
        })?),
        Term::Unit => Ty::Unit,
        Term::Tuple(ts) => Ty::Tuple(
            ts.iter()
                .map(|t| parse_type_reporting(t, aliases, report))
                .collect::<Result<_>>()?,
        ),
        Term::FieldAccess { .. } => {
            let (root, fields) = dependent_path(t)
                .ok_or_else(|| type_error("dependent type requires a parameter field path"))?;
            Ty::Named(dependent_key(&root, &fields), vec![])
        }
        Term::Path(_) => {
            let n = name(t)?;
            let n = aliases.get(&n).map(String::as_str).unwrap_or(&n);
            match n {
                "i32" | "i64" | "u32" | "u64" | "f32" | "u8" | "bool" | "StaticBytes"
                | "FileDescriptor" | "StandardDescriptor" => Ty::Scalar(n.into()),
                "Type" => Ty::Type,
                "@builtin:bool" => Ty::Scalar("bool".into()),
                "@builtin:never" => Ty::Never,
                _ => Ty::Named(n.into(), vec![]),
            }
        }
        Term::Application { callee, arguments } => {
            let n = name(callee)?;
            // A lexical call head is still a local constructor in a type
            // position (for example F T). Kind checking below remains required;
            // the runtime checker separately rejects noncallable local heads.
            let n = n.strip_prefix("@local:").unwrap_or(&n);
            let n = aliases.get(n).map(String::as_str).unwrap_or(n);
            let a = super::normalize_numeric_literal_arguments(arguments);
            match n {
                "Type" => {
                    let [Term::IntegerLiteral(level)] = a.as_slice() else {
                        return Err(builtin(
                            type_error("Type requires one nonnegative universe level"),
                            t,
                            "one nonnegative universe level",
                        ));
                    };
                    let level = level.parse::<u64>().map_err(|_| {
                        builtin(
                            type_error("invalid Type universe level"),
                            &a[0],
                            "universe level representable as u64",
                        )
                    })?;
                    FrontendKind::successor(level).map_err(|error| {
                        builtin(error, &a[0], "universe level with representable successor")
                    })?;
                    if level == 0 {
                        Ty::Type
                    } else {
                        Ty::Kind(FrontendKind::Universe(level))
                    }
                }
                "Array" | "ArrayVL" => {
                    if a.len() != if n == "Array" { 2 } else { 1 } {
                        return Err(builtin(
                            Error::Unsupported("ownership: array type arity".into()),
                            t,
                            if n == "Array" {
                                "2 arguments (element type, length)"
                            } else {
                                "1 argument (element type)"
                            },
                        ));
                    }
                    let length = if n == "Array" {
                        match super::numeric_literals::literal(&a[1], "i32").map_err(|error| {
                            builtin(error, &a[1], "nonnegative i32 constant length")
                        })? {
                            crate::core_ir::Constant::I32(n) if n >= 0 => Some(n),
                            _ => return Err(builtin(
                                Error::Unsupported(
                                    "ownership: fixed length must be a nonnegative i32 constant"
                                        .into(),
                                ),
                                &a[1],
                                "nonnegative i32 constant length",
                            )),
                        }
                    } else {
                        None
                    };
                    Ty::Array(
                        Box::new(parse_type_reporting(&a[0], aliases, report)?),
                        length,
                    )
                }
                _ => Ty::Named(
                    n.into(),
                    a.iter()
                        .map(|t| parse_type_reporting(t, aliases, report))
                        .collect::<Result<_>>()?,
                ),
            }
        }
        _ => {
            return Err(Error::Unsupported(format!(
                "ownership: unsupported owned type {t:?}"
            )));
        }
    })
}

/// A parameter field type is an abstract checked type variable. The internal
/// name cannot be written as a source identifier or confused with a declaration.
pub(super) fn dependent_key(root: &str, fields: &[String]) -> String {
    format!("$field:{root}.{}", fields.join("."))
}
pub(super) fn dependent_path(term: &Term) -> Option<(String, Vec<String>)> {
    let mut term = super::ungroup(term);
    let mut fields = vec![];
    while let Term::FieldAccess { receiver, field } = term {
        fields.push(field.clone());
        term = super::ungroup(receiver);
    }
    let Term::Path(path) = term else {
        return None;
    };
    if fields.is_empty() || path.segments.len() != 1 {
        return None;
    }
    fields.reverse();
    Some((path.segments[0].lexeme.clone(), fields))
}
pub fn dependent_parameters(
    function: &super::declarations::StatementFunction,
) -> Vec<(String, usize, Vec<String>)> {
    fn visit(term: &Term, out: &mut std::collections::BTreeSet<(String, Vec<String>)>) {
        if let Some(path) = dependent_path(term) {
            out.insert(path);
            return;
        }
        match super::ungroup(term) {
            Term::Tuple(fields) => {
                for field in fields {
                    visit(field, out);
                }
            }
            Term::Application { callee, arguments } => {
                visit(callee, out);
                for arg in arguments {
                    visit(arg, out);
                }
            }
            _ => (),
        }
    }
    let mut paths = Default::default();
    for term in function
        .parameters
        .iter()
        .map(|p| &p.ty)
        .chain(std::iter::once(&function.result_ty))
    {
        visit(term, &mut paths);
    }
    paths
        .into_iter()
        .map(|(root, fields)| {
            (
                dependent_key(&root, &fields),
                function
                    .parameters
                    .iter()
                    .position(|p| p.name == root)
                    .unwrap_or(usize::MAX),
                fields,
            )
        })
        .collect()
}
pub fn frontend_parameter_names(function: &super::declarations::StatementFunction) -> Vec<String> {
    function
        .parameters
        .iter()
        .filter(|p| super::source_syntax::is_frontend_type_parameter(&p.ty))
        .map(|p| p.name.clone())
        .chain(
            dependent_parameters(function)
                .into_iter()
                .map(|(key, _, _)| key),
        )
        .collect()
}

use super::symbol::{DeclarationIdentity, DeclarationRef, SymbolTable};
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct NominalId {
    registry: u64,
    index: usize,
}

/// Concrete source type. Type positions remain frontend-only and cannot be
/// interned as a runtime operand; nominal identity is a declaration ID.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum ConcreteType {
    Type,
    Kind(FrontendKind),
    Constructor(TypeConstructor),
    Never,
    Unit,
    Scalar(String),
    Tuple(Vec<ConcreteType>),
    Array(Box<ConcreteType>, Option<i32>),
    Nominal(NominalId, Vec<ConcreteType>),
    Rc(Box<ConcreteType>),
    LeakBox(Box<ConcreteType>),
    OwnedSlots(Box<ConcreteType>),
    DeviceOwner(Box<ConcreteType>),
    DeviceView(Box<ConcreteType>),
    SharedView(Box<ConcreteType>),
}
#[derive(Clone)]
enum NominalBody {
    Struct(Vec<(String, Term)>),
    Adt(Vec<NominalVariant>),
}
#[derive(Clone)]
struct NominalVariant {
    name: String,
    span: Option<Span>,
    parameters: Vec<Option<String>>,
    fields: Vec<Term>,
}
#[derive(Clone)]
struct NominalDeclaration {
    identity: DeclarationIdentity,
    runtime_name: String,
    parameters: usize,
    constructor_kind: Option<FrontendKind>,
    legacy_rc: bool,
    body: NominalBody,
    pattern_slots: Vec<Vec<Option<usize>>>,
    implicit_pattern_prefixes: Vec<usize>,
}

/// Nominal identities are compilation-local; ambiguous simple names have no global alias.
#[derive(Clone)]
pub struct TypeDeclarations {
    diagnostic_sources: super::declaration_diagnostics::Sources,
    registry: u64,
    declarations: Vec<NominalDeclaration>,
    names: HashMap<String, NominalId>,
    aliases: HashMap<String, String>,
}
impl Default for TypeDeclarations {
    fn default() -> Self {
        static REGISTRY: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);
        Self {
            diagnostic_sources: Default::default(),
            registry: REGISTRY.fetch_add(1, std::sync::atomic::Ordering::Relaxed),
            declarations: vec![],
            names: HashMap::new(),
            aliases: HashMap::new(),
        }
    }
}
fn type_error(message: impl Into<String>) -> Error {
    Error::Unsupported(format!("source type: {}", message.into()))
}
fn kind_display(kind: &FrontendKind) -> String {
    super::ownership::type_display::render_kind(kind)
}
fn type_argument_site<'a>(
    site: Option<(&'a DeclarationIdentity, &'a Term)>,
    index: usize,
) -> Option<(&'a DeclarationIdentity, &'a Term)> {
    let (identity, term) = site?;
    let Term::Application { arguments, .. } = super::ungroup(term) else {
        return None;
    };
    arguments.get(index).map(|term| (identity, term))
}
fn kind_arity(kind: &Term) -> Result<usize> {
    let kind = frontend_kind(kind)?;
    let mut result = &kind;
    while let FrontendKind::Arrow(_, next) = result {
        result = next;
    }
    if *result != FrontendKind::Universe(0) {
        return Err(type_error("nominal kind must end in Type[0]"));
    }
    Ok(kind.arity())
}
impl TypeDeclarations {
    pub(super) fn io_result(&self, value: SourceType) -> Result<SourceType> {
        let declaration = self
            .declarations
            .iter()
            .find(|d| {
                d.identity.package == "std_core"
                    && d.identity.module == ["result"]
                    && d.identity.name == "Result"
            })
            .ok_or_else(|| type_error("IO requires std_core::result::Result"))?;
        Ok(SourceType::Named(
            declaration.runtime_name.clone(),
            vec![value, SourceType::Scalar("i32".into())],
        ))
    }
    pub fn value_kind(&self, value: &ConcreteType) -> Result<FrontendKind> {
        Ok(match value {
            ConcreteType::Type => FrontendKind::Universe(1),
            ConcreteType::Kind(FrontendKind::Universe(level)) => FrontendKind::successor(*level)?,
            ConcreteType::Constructor(identity) => self.constructor_kind(identity)?,
            ConcreteType::Kind(_) => return Err(type_error("kind annotation is not a type value")),
            _ => FrontendKind::Universe(0),
        })
    }
    pub fn collect(symbols: &SymbolTable<'_>) -> Result<Self> {
        // Use the existing declaration validators, including duplicates and kind
        // annotations, rather than broadening accepted source syntax.
        let constructors = super::declarations::collect_constructors(symbols)?;
        let structs = super::declarations::collect_structs(symbols)?;
        let mut aliases = super::declarations::collect_builtin_aliases(symbols)?;
        for (identity, builtin) in symbols.builtin_identities() {
            aliases.insert(
                identity.qualified(),
                if builtin.builtin_name == "never" {
                    "@builtin:never".into()
                } else {
                    builtin.builtin_name.clone()
                },
            );
        }
        let mut result = Self {
            diagnostic_sources: symbols.diagnostic_sources.clone(),
            aliases,
            ..Self::default()
        };
        for (identity, declaration) in symbols.nominal_declarations() {
            let (parameters, legacy_rc, body, pattern_slots, implicit_pattern_prefixes) =
                match declaration {
                    DeclarationRef::Struct(d) => {
                        let signature = &structs[&symbols.nominal_key(&identity)];
                        (
                            kind_arity(&d.ty)?,
                            signature.is_rc,
                            NominalBody::Struct(
                                signature
                                    .fields
                                    .iter()
                                    .map(|f| (f.name.clone(), f.ty.clone()))
                                    .collect(),
                            ),
                            vec![],
                            vec![],
                        )
                    }
                    DeclarationRef::Type(d) => {
                        let mut variants = Vec::new();
                        let mut pattern_slots = Vec::new();
                        let mut implicit_pattern_prefixes = Vec::new();
                        for c in &d.constructors {
                            let signature = &constructors[&super::declarations::constructor_key(
                                &symbols.nominal_key(&identity),
                                &c.name.name,
                            )];
                            let mut parameters = Vec::new();
                            let mut fields = Vec::new();
                            let mut slots = Vec::new();
                            for p in &signature.parameters {
                                if super::source_syntax::is_frontend_type_parameter(&p.ty) {
                                    parameters.push(p.name.clone());
                                    slots.push(None);
                                } else {
                                    slots.push(Some(fields.len()));
                                    fields.push(p.ty.clone());
                                }
                            }
                            // Only leading, named Type[0] parameters repeated unchanged
                            // in the family result can be inferred from a scrutinee.
                            // Runtime payloads and nonuniform/existential binders stay explicit.
                            let prefix = signature
                                .parameters
                                .iter()
                                .take_while(|p| {
                                    p.name.is_some()
                                        && matches!(
                                            frontend_kind(&p.ty),
                                            Ok(FrontendKind::Universe(0))
                                        )
                                })
                                .count();
                            let mut result = super::ungroup(&c.ty);
                            while let Term::Arrow(a) = result {
                                result = super::ungroup(&a.result);
                            }
                            let uniform = match result {
                            Term::Application { arguments, .. } => {
                                prefix == kind_arity(&d.ty)? && arguments.len() == prefix
                                    && arguments.iter().zip(&signature.parameters).all(|(arg, p)| {
                                        matches!(super::ungroup(arg), Term::Path(path)
                                            if path.token_keyword_package.is_none()
                                                && path.segments.len() == 1
                                                && Some(&path.segments[0].lexeme) == p.name.as_ref())
                                    })
                            }
                            _ => false,
                        };
                            implicit_pattern_prefixes.push(if uniform { prefix } else { 0 });
                            variants.push(NominalVariant {
                                name: c.name.name.clone(),
                                span: signature.span,
                                parameters,
                                fields,
                            });
                            pattern_slots.push(slots);
                        }
                        (
                            kind_arity(&d.ty)?,
                            d.modifier.as_deref() == Some("rc"),
                            NominalBody::Adt(variants),
                            pattern_slots,
                            implicit_pattern_prefixes,
                        )
                    }
                    _ => unreachable!("nominal iterator"),
                };
            let id = NominalId {
                registry: result.registry,
                index: result.declarations.len(),
            };
            if result
                .names
                .insert(symbols.nominal_key(&identity), id)
                .is_some()
            {
                return Err(type_error(format!(
                    "duplicate nominal declaration `{}`",
                    identity.name
                )));
            }
            result.names.insert(identity.qualified(), id);
            result.declarations.push(NominalDeclaration {
                constructor_kind: match declaration {
                    DeclarationRef::Struct(d) => frontend_kind(&d.ty).ok(),
                    DeclarationRef::Type(d) => frontend_kind(&d.ty).ok(),
                    _ => None,
                },
                runtime_name: symbols.nominal_key(&identity),
                identity,
                parameters,
                legacy_rc,
                body,
                pattern_slots,
                implicit_pattern_prefixes,
            });
        }
        Ok(result)
    }

    pub fn nominal_identity(&self, identity: &DeclarationIdentity) -> Result<NominalId> {
        let id = *self
            .names
            .get(&identity.qualified())
            .ok_or_else(|| type_error("unknown nominal identity"))?;
        if self.identity(id)? != identity {
            return Err(type_error("foreign nominal declaration"));
        }
        Ok(id)
    }
    pub fn identity(&self, id: NominalId) -> Result<&DeclarationIdentity> {
        if id.registry != self.registry {
            return Err(type_error("foreign nominal ID"));
        }
        Ok(&self
            .declarations
            .get(id.index)
            .ok_or_else(|| type_error("unknown nominal ID"))?
            .identity)
    }
    pub fn struct_field_index(&self, id: NominalId, name: &str) -> Result<usize> {
        self.identity(id)?;
        let NominalBody::Struct(fields) = &self.declarations[id.index].body else {
            return Err(type_error("field requires a struct"));
        };
        fields
            .iter()
            .position(|(n, _)| n == name)
            .ok_or_else(|| type_error("unknown struct field"))
    }
    /// Source fields retain metadata even though the runtime nominal layout
    /// erases those fields. Field indices are always source indices here.
    pub fn struct_fields(&self, id: NominalId) -> Result<Vec<(String, SourceType)>> {
        let identity = self.identity(id)?;
        let NominalBody::Struct(fields) = &self.declarations[id.index].body else {
            return Err(type_error("field requires a struct"));
        };
        fields
            .iter()
            .map(|(n, t)| Ok((n.clone(), self.parse_member_type(t, identity, None)?)))
            .collect()
    }
    pub fn contains_metadata(&self, ty: &ConcreteType) -> Result<bool> {
        fn visit(
            d: &TypeDeclarations,
            ty: &ConcreteType,
            seen: &mut std::collections::HashSet<ConcreteType>,
        ) -> Result<bool> {
            if !seen.insert(ty.clone()) {
                return Ok(false);
            }
            match ty {
                ConcreteType::Type | ConcreteType::Kind(_) => return Ok(true),
                ConcreteType::OwnedSlots(payload)
                | ConcreteType::Rc(payload)
                | ConcreteType::Array(payload, _) => {
                    return visit(d, payload, seen);
                }
                ConcreteType::Tuple(fields) => {
                    for field in fields {
                        if visit(d, field, seen)? {
                            return Ok(true);
                        }
                    }
                }
                ConcreteType::Nominal(id, arguments) => {
                    let identity = d.identity(*id)?;
                    match &d.declarations[id.index].body {
                        NominalBody::Struct(_) => {
                            for (_, field) in d.struct_fields(*id)? {
                                if visit(d, &d.resolve(&field)?, seen)? {
                                    return Ok(true);
                                }
                            }
                        }
                        NominalBody::Adt(variants) => {
                            for variant in variants {
                                let substitutions = variant
                                    .parameters
                                    .iter()
                                    .filter_map(Clone::clone)
                                    .zip(arguments.iter().cloned())
                                    .collect();
                                for field in &variant.fields {
                                    let ty = d.resolve_with(
                                        &d.parse_member_type(field, identity, variant.span)?,
                                        &substitutions,
                                    )?;
                                    if visit(d, &ty, seen)? {
                                        return Ok(true);
                                    }
                                }
                            }
                        }
                    }
                }
                _ => (),
            }
            Ok(false)
        }
        visit(self, ty, &mut std::collections::HashSet::new())
    }
    #[cfg(test)]
    pub fn variant_index(&self, id: NominalId, name: &str) -> Result<usize> {
        self.identity(id)?;
        let NominalBody::Adt(variants) = &self.declarations[id.index].body else {
            return Err(type_error("variant requires an ADT"));
        };
        variants
            .iter()
            .position(|variant| variant.name == name)
            .ok_or_else(|| type_error("unknown ADT variant"))
    }
    pub fn variant_fields(
        &self,
        id: NominalId,
        arguments: &[ConcreteType],
        variant: usize,
    ) -> Result<Vec<ConcreteType>> {
        let identity = self.identity(id)?;
        let NominalBody::Adt(variants) = &self.declarations[id.index].body else {
            return Err(type_error("variant requires an ADT"));
        };
        let variant = variants
            .get(variant)
            .ok_or_else(|| type_error("unknown constructor variant"))?;
        if variant.parameters.len() != arguments.len() {
            return Err(type_error("variant type argument arity"));
        }
        let substitutions = variant
            .parameters
            .iter()
            .filter_map(Clone::clone)
            .zip(arguments.iter().cloned())
            .collect();
        variant
            .fields
            .iter()
            .map(|t| {
                self.resolve_with(
                    &self.parse_member_type(t, identity, variant.span)?,
                    &substitutions,
                )
            })
            .collect()
    }
    /// Source pattern positions include compile-time Type binders. Only Some
    /// indices correspond to runtime fields in the core variant tuple.
    pub fn pattern_slots(&self, id: NominalId, variant: usize) -> Result<&[Option<usize>]> {
        self.identity(id)?;
        self.declarations[id.index]
            .pattern_slots
            .get(variant)
            .map(Vec::as_slice)
            .ok_or_else(|| type_error("unknown constructor variant"))
    }
    /// Canonical runtime pattern, retaining a slot for each erased uniform
    /// parameter. No runtime field or value is inferred or introduced.
    pub fn normalize_pattern(
        &self,
        pattern: &neco_rs_parser::Pattern,
    ) -> Result<neco_rs_parser::Pattern> {
        use neco_rs_parser::Pattern as P;
        Ok(match pattern {
            P::Constructor { path, subpatterns } => {
                let key = path
                    .segments
                    .iter()
                    .map(|s| s.lexeme.as_str())
                    .collect::<Vec<_>>()
                    .join("::");
                let (identity, variant) = self.constructor_identity(&key)?;
                let id = self
                    .names
                    .get(&identity.qualified())
                    .ok_or_else(|| type_error("unknown pattern identity"))?;
                let declaration = &self.declarations[id.index];
                let arity = declaration.pattern_slots[variant].len();
                let prefix = declaration.implicit_pattern_prefixes[variant];
                let mut fields = Vec::new();
                if prefix > 0 && subpatterns.len() == arity - prefix {
                    fields.resize(prefix, P::Wildcard);
                } else if subpatterns.len() != arity {
                    return Err(type_error("constructor pattern arity"));
                }
                fields.extend(
                    subpatterns
                        .iter()
                        .map(|p| self.normalize_pattern(p))
                        .collect::<Result<Vec<_>>>()?,
                );
                P::Constructor {
                    path: path.clone(),
                    subpatterns: fields,
                }
            }
            P::Tuple(fields) => P::Tuple(
                fields
                    .iter()
                    .map(|p| self.normalize_pattern(p))
                    .collect::<Result<_>>()?,
            ),
            P::Struct { path, fields } => P::Struct {
                path: path.clone(),
                fields: fields
                    .iter()
                    .map(|(n, p)| Ok((n.clone(), self.normalize_pattern(p)?)))
                    .collect::<Result<_>>()?,
            },
            _ => pattern.clone(),
        })
    }
    pub fn resolve_pattern(
        &self,
        pattern: &neco_rs_parser::Pattern,
    ) -> Result<super::checked_source::ResolvedPattern> {
        use super::checked_source::ResolvedPattern as P;
        let pattern = self.normalize_pattern(pattern)?;
        Ok(match &pattern {
            neco_rs_parser::Pattern::Tuple(fields) => P::Product {
                fields: fields
                    .iter()
                    .map(|p| self.resolve_pattern(p))
                    .collect::<Result<_>>()?,
                names: vec![],
            },
            neco_rs_parser::Pattern::Struct { path, fields } => {
                let key = path
                    .segments
                    .iter()
                    .map(|s| s.lexeme.as_str())
                    .collect::<Vec<_>>()
                    .join("::");
                let id = self
                    .names
                    .get(&key)
                    .ok_or_else(|| type_error("unknown struct pattern"))?;
                let NominalBody::Struct(signature) = &self.declarations[id.index].body else {
                    return Err(type_error("struct pattern requires struct"));
                };
                P::Product {
                    fields: signature
                        .iter()
                        .map(|(name, _)| {
                            self.resolve_pattern(
                                &fields
                                    .iter()
                                    .find(|(n, _)| n == name)
                                    .ok_or_else(|| type_error("missing struct pattern field"))?
                                    .1,
                            )
                        })
                        .collect::<Result<_>>()?,
                    names: signature.iter().map(|(n, _)| n.clone()).collect(),
                }
            }
            neco_rs_parser::Pattern::Wildcard => P::Wildcard,
            neco_rs_parser::Pattern::Bind(name) => P::Binding(name.clone()),
            neco_rs_parser::Pattern::Constructor { path, subpatterns } => {
                let key = path
                    .segments
                    .iter()
                    .map(|s| s.lexeme.as_str())
                    .collect::<Vec<_>>()
                    .join("::");
                let (declaration, variant) = self.constructor_identity(&key)?;
                P::Constructor {
                    declaration,
                    variant,
                    fields: subpatterns
                        .iter()
                        .map(|p| self.resolve_pattern(p))
                        .collect::<Result<_>>()?,
                }
            }
        })
    }
    pub fn constructor_identity(&self, key: &str) -> Result<(DeclarationIdentity, usize)> {
        let (name, variant) = key
            .rsplit_once("::")
            .ok_or_else(|| type_error("invalid constructor key"))?;
        let id = self
            .names
            .get(name)
            .ok_or_else(|| type_error("unknown constructor type"))?;
        let declaration = &self.declarations[id.index];
        let NominalBody::Adt(variants) = &declaration.body else {
            return Err(type_error("constructor requires an ADT"));
        };
        let index = variants
            .iter()
            .position(|v| v.name == variant)
            .ok_or_else(|| type_error("unknown constructor variant"))?;
        Ok((declaration.identity.clone(), index))
    }
    fn apply_constructor(
        &self,
        constructor: &ConcreteType,
        args: &[ConcreteType],
    ) -> Result<ConcreteType> {
        self.apply_constructor_at(constructor, args, None)
    }
    fn argument_error(
        &self,
        message: &str,
        site: Option<(&DeclarationIdentity, &Term)>,
        expected: Option<String>,
        actual: Option<String>,
        related: Option<&DeclarationIdentity>,
    ) -> Error {
        let error = type_error(message);
        match site {
            Some((identity, term)) => self.diagnostic_sources.error(
                error,
                Some((identity, term.source_span())),
                expected,
                actual,
                related,
            ),
            None => error,
        }
    }
    fn apply_constructor_at(
        &self,
        constructor: &ConcreteType,
        args: &[ConcreteType],
        site: Option<(&DeclarationIdentity, &Term)>,
    ) -> Result<ConcreteType> {
        match (constructor, args) {
            (ConcreteType::Constructor(TypeConstructor::Rc), [payload]) => {
                if self.value_kind(payload)? != FrontendKind::Universe(0) {
                    return Err(type_error("Rc payload kind mismatch"));
                }
                Ok(ConcreteType::Rc(Box::new(payload.clone())))
            }
            (ConcreteType::Constructor(TypeConstructor::LeakBox), [payload]) => {
                if self.value_kind(payload)? != FrontendKind::Universe(0) {
                    return Err(type_error("LeakBox payload kind mismatch"));
                }
                Ok(ConcreteType::LeakBox(Box::new(payload.clone())))
            }
            (ConcreteType::Constructor(TypeConstructor::Nominal(identity, _)), arguments) => {
                let id = self.nominal_identity(identity)?;
                let declaration = &self.declarations[id.index];
                let mut kind = declaration
                    .constructor_kind
                    .as_ref()
                    .ok_or_else(|| type_error("unsupported nominal constructor kind"))?;
                for (index, argument) in arguments.iter().enumerate() {
                    let argument_site = type_argument_site(site, index);
                    let FrontendKind::Arrow(domain, result) = kind else {
                        return Err(self.argument_error(
                            "nominal constructor kind/arity mismatch",
                            site,
                            Some(format!("{} type arguments", declaration.parameters)),
                            Some(format!("{} type arguments", arguments.len())),
                            Some(&declaration.identity),
                        ));
                    };
                    let actual = match argument {
                        ConcreteType::Constructor(id) => self.constructor_kind(id)?,
                        ConcreteType::Type => FrontendKind::Universe(1),
                        ConcreteType::Kind(FrontendKind::Universe(level)) => {
                            FrontendKind::successor(*level)?
                        }
                        ConcreteType::Kind(_) => {
                            return Err(self.argument_error(
                                "kind annotation is not a type argument",
                                argument_site,
                                Some(kind_display(domain)),
                                None,
                                Some(&declaration.identity),
                            ));
                        }
                        _ => FrontendKind::Universe(0),
                    };
                    if actual != **domain {
                        return Err(self.argument_error(
                            "nominal constructor argument kind mismatch",
                            argument_site,
                            Some(kind_display(domain)),
                            Some(kind_display(&actual)),
                            Some(&declaration.identity),
                        ));
                    }
                    kind = result;
                }
                if *kind != FrontendKind::Universe(0) {
                    return Err(self.argument_error(
                        "nominal constructor result kind mismatch",
                        site,
                        Some("Type[0]".into()),
                        Some(kind_display(kind)),
                        Some(&declaration.identity),
                    ));
                }
                Ok(ConcreteType::Nominal(id, arguments.to_vec()))
            }
            _ => Err(type_error(
                "type constructor application kind/arity mismatch",
            )),
        }
    }
    /// Resolve kind operands only in domains that declare a constructor kind.
    /// A bare Rc in an ordinary payload position remains an invalid type.
    pub(super) fn normalize_kinds(
        &self,
        source: &SourceType,
        bound: &std::collections::HashSet<String>,
    ) -> SourceType {
        self.normalize_kinds_with(source, bound, &HashMap::new())
    }
    pub(super) fn normalize_kinds_with(
        &self,
        source: &SourceType,
        bound: &std::collections::HashSet<String>,
        kinds: &HashMap<String, FrontendKind>,
    ) -> SourceType {
        match source {
            SourceType::Named(name, arguments) => {
                let mut kind = kinds.get(name).or_else(|| {
                    self.names
                        .get(name)
                        .filter(|_| !bound.contains(name))
                        .and_then(|id| self.declarations[id.index].constructor_kind.as_ref())
                });
                SourceType::Named(
                    name.clone(),
                    arguments
                        .iter()
                        .map(|argument| {
                            let domain = match kind {
                                Some(FrontendKind::Arrow(domain, result)) => {
                                    kind = Some(result);
                                    Some(domain.as_ref())
                                }
                                _ => None,
                            };
                            if matches!(domain, Some(FrontendKind::Arrow(_, _)))
                                && let SourceType::Named(name, args) = argument
                                && args.is_empty()
                                && !bound.contains(name)
                            {
                                let constructor = match name.as_str() {
                                    "Rc" => Some(TypeConstructor::Rc),
                                    "LeakBox" => Some(TypeConstructor::LeakBox),
                                    _ => self.type_constructor(name),
                                };
                                if let Some(constructor) = constructor {
                                    return SourceType::Constructor(constructor);
                                }
                            }
                            self.normalize_kinds_with(argument, bound, kinds)
                        })
                        .collect(),
                )
            }
            SourceType::Tuple(fields) => SourceType::Tuple(
                fields
                    .iter()
                    .map(|f| self.normalize_kinds_with(f, bound, kinds))
                    .collect(),
            ),
            SourceType::Array(element, length) => SourceType::Array(
                Box::new(self.normalize_kinds_with(element, bound, kinds)),
                *length,
            ),
            other => other.clone(),
        }
    }
    pub fn resolve(&self, source: &SourceType) -> Result<ConcreteType> {
        self.resolve_with(source, &HashMap::new())
    }
    /// Aliases denote complete closed types, not the partially applied nominal
    /// forms accepted temporarily while checking generic declarations.
    pub(super) fn validate_closed_alias(
        &self,
        ty: &ConcreteType,
        term: &Term,
        identity: &DeclarationIdentity,
    ) -> Result<()> {
        self.validate_closed_alias_at(ty, Some((identity, term)))
    }
    fn validate_closed_alias_at(
        &self,
        ty: &ConcreteType,
        site: Option<(&DeclarationIdentity, &Term)>,
    ) -> Result<()> {
        match ty {
            ConcreteType::Nominal(id, args) => {
                self.identity(*id)?;
                if args.len() != self.declarations[id.index].parameters {
                    let d = &self.declarations[id.index];
                    return Err(self.argument_error(
                        "type argument count in closed alias",
                        site,
                        Some(format!("{} type arguments", d.parameters)),
                        Some(format!("{} type arguments", args.len())),
                        Some(&d.identity),
                    ));
                }
                for (index, arg) in args.iter().enumerate() {
                    // Higher-kind arguments have already been checked against
                    // the nominal constructor domain by resolve_term.
                    if !matches!(arg, ConcreteType::Constructor(_)) {
                        self.validate_closed_alias_at(arg, type_argument_site(site, index))?;
                    }
                }
            }
            ConcreteType::Tuple(ts) => {
                for (index, t) in ts.iter().enumerate() {
                    let child = site.and_then(|(id, term)| match super::ungroup(term) {
                        Term::Tuple(fields) => fields.get(index).map(|t| (id, t)),
                        _ => None,
                    });
                    self.validate_closed_alias_at(t, child)?;
                }
            }
            ConcreteType::Array(t, _)
            | ConcreteType::Rc(t)
            | ConcreteType::LeakBox(t)
            | ConcreteType::OwnedSlots(t)
            | ConcreteType::DeviceOwner(t)
            | ConcreteType::SharedView(t)
            | ConcreteType::DeviceView(t) => {
                self.validate_closed_alias_at(t, type_argument_site(site, 0))?
            }
            ConcreteType::Constructor(_) | ConcreteType::Kind(FrontendKind::Arrow(_, _)) => {
                return Err(self.argument_error(
                    "alias requires a complete type, not a type constructor",
                    site,
                    Some("complete type".into()),
                    None,
                    None,
                ));
            }
            ConcreteType::Type
            | ConcreteType::Kind(FrontendKind::Universe(_))
            | ConcreteType::Never
            | ConcreteType::Unit
            | ConcreteType::Scalar(_) => (),
        }
        Ok(())
    }
    pub fn resolve_term(&self, term: &Term) -> Result<ConcreteType> {
        self.resolve(&parse_type(term, &self.aliases)?)
    }
    fn parse_member_type(
        &self,
        term: &Term,
        identity: &DeclarationIdentity,
        constructor: Option<Span>,
    ) -> Result<SourceType> {
        parse_type_reporting(term, &self.aliases, &|error, site, expected, _| {
            self.member_type_error(error, identity, constructor, site, expected)
        })
    }

    /// The checker supplies its original alias table and normalized declaration
    /// key. Resolve the key only when the existing member type parse fails.
    pub(super) fn parse_checked_member_type(
        &self,
        term: &Term,
        aliases: &HashMap<String, String>,
        nominal: &str,
        constructor: Option<Span>,
    ) -> Result<SourceType> {
        parse_type_reporting(term, aliases, &|error, site, expected, _| {
            let Some(id) = self.names.get(nominal) else {
                return error;
            };
            self.member_type_error(
                error,
                &self.declarations[id.index].identity,
                constructor,
                site,
                expected,
            )
        })
    }

    fn member_type_error(
        &self,
        error: Error,
        identity: &DeclarationIdentity,
        constructor: Option<Span>,
        site: &Term,
        expected: &str,
    ) -> Error {
        let sources = &self.diagnostic_sources;
        let contract = constructor
            .and_then(|span| sources.label(identity, Some(span), "constructor declared here"));
        let error = sources.error(
            error,
            Some((identity, site.source_span())),
            Some(expected.into()),
            None,
            contract.is_none().then_some(identity),
        );
        match (error, contract) {
            (Error::Diagnostic(mut diagnostic), Some(label)) => {
                diagnostic.related.push(label);
                Error::Diagnostic(diagnostic)
            }
            (error, _) => error,
        }
    }

    fn resolve_with(
        &self,
        source: &SourceType,
        substitutions: &HashMap<String, ConcreteType>,
    ) -> Result<ConcreteType> {
        self.resolve_with_at(source, substitutions, None)
    }
    /// Same resolver and evaluation order, with source metadata for a closed
    /// alias target. A missing child span stays unavailable.
    pub(super) fn resolve_alias_target(
        &self,
        term: &Term,
        identity: &DeclarationIdentity,
    ) -> Result<ConcreteType> {
        self.resolve_with_at(
            &parse_type_reporting(term, &self.aliases, &|error, site, expected, kind| {
                if matches!(kind, TypeParseSite::KindArrow) {
                    return error;
                }
                self.diagnostic_sources.error(
                    error,
                    Some((identity, site.source_span())),
                    Some(expected.into()),
                    None,
                    None,
                )
            })?,
            &HashMap::new(),
            Some((identity, term)),
        )
    }
    fn resolve_with_at(
        &self,
        source: &SourceType,
        substitutions: &HashMap<String, ConcreteType>,
        site: Option<(&DeclarationIdentity, &Term)>,
    ) -> Result<ConcreteType> {
        Ok(match source {
            SourceType::Kind(arity) => ConcreteType::Kind(arity.clone()),
            SourceType::Constructor(identity) => {
                self.validate_constructor(identity)?;
                ConcreteType::Constructor(identity.clone())
            }
            SourceType::Unit => ConcreteType::Unit,
            SourceType::Scalar(n) => ConcreteType::Scalar(n.clone()),
            SourceType::Tuple(ts) => ConcreteType::Tuple(
                ts.iter()
                    .enumerate()
                    .map(|(index, t)| {
                        let child = site.and_then(|(id, term)| match super::ungroup(term) {
                            Term::Tuple(fields) => fields.get(index).map(|t| (id, t)),
                            _ => None,
                        });
                        self.resolve_with_at(t, substitutions, child)
                    })
                    .collect::<Result<_>>()?,
            ),
            SourceType::Array(e, length) => ConcreteType::Array(
                Box::new(self.resolve_with_at(e, substitutions, type_argument_site(site, 0))?),
                *length,
            ),
            SourceType::Named(n, args) => {
                if args.is_empty()
                    && let Some(t) = substitutions.get(n)
                {
                    return Ok(t.clone());
                }
                let substitution_kind = substitutions.get(n).and_then(|ty| match ty {
                    ConcreteType::Constructor(id) => self.constructor_kind(id).ok(),
                    _ => None,
                });
                let mut kind = substitution_kind.as_ref().or_else(|| {
                    self.names
                        .get(n)
                        .and_then(|id| self.declarations[id.index].constructor_kind.as_ref())
                });
                let args = args
                    .iter()
                    .enumerate()
                    .map(|(index, argument)| {
                        let domain = match kind {
                            Some(FrontendKind::Arrow(domain, result)) => {
                                kind = Some(result);
                                Some(domain.as_ref())
                            }
                            _ => None,
                        };
                        if matches!(domain, Some(FrontendKind::Arrow(_, _)))
                            && let SourceType::Named(name, parameters) = argument
                            && parameters.is_empty()
                            && !substitutions.contains_key(name)
                        {
                            let constructor = match name.as_str() {
                                "Rc" => Some(TypeConstructor::Rc),
                                "LeakBox" => Some(TypeConstructor::LeakBox),
                                _ => self.type_constructor(name),
                            };
                            if let Some(constructor) = constructor {
                                return Ok(ConcreteType::Constructor(constructor));
                            }
                        }
                        self.resolve_with_at(
                            argument,
                            substitutions,
                            type_argument_site(site, index),
                        )
                    })
                    .collect::<Result<Vec<_>>>()?;
                if let Some(constructor) = substitutions.get(n) {
                    return self.apply_constructor_at(constructor, &args, site);
                }
                if matches!(
                    n.as_str(),
                    "Rc" | "LeakBox" | "ArrayVLPTX" | "DeviceView" | "SharedView" | "OwnedSlots"
                ) {
                    let [payload] = args.as_slice() else {
                        return Err(self.argument_error(
                            "handle requires one payload",
                            site,
                            Some("1 type arguments".into()),
                            Some(format!("{} type arguments", args.len())),
                            None,
                        ));
                    };
                    let actual = self.value_kind(payload)?;
                    if actual != FrontendKind::Universe(0) {
                        return Err(self.argument_error(
                            "handle payload requires Type[0] kind",
                            type_argument_site(site, 0),
                            Some("Type[0]".into()),
                            Some(kind_display(&actual)),
                            None,
                        ));
                    }
                    if n == "OwnedSlots" {
                        ConcreteType::OwnedSlots(Box::new(payload.clone()))
                    } else if n == "Rc" {
                        ConcreteType::Rc(Box::new(payload.clone()))
                    } else if n == "SharedView" {
                        ConcreteType::SharedView(Box::new(payload.clone()))
                    } else if n == "DeviceView" {
                        ConcreteType::DeviceView(Box::new(payload.clone()))
                    } else if n == "ArrayVLPTX" {
                        ConcreteType::DeviceOwner(Box::new(payload.clone()))
                    } else {
                        ConcreteType::LeakBox(Box::new(payload.clone()))
                    }
                } else {
                    let id = self.names.get(n).copied().ok_or_else(|| {
                        type_error(format!("unknown or unspecialized type `{n}`"))
                    })?;
                    let d = &self.declarations[id.index];
                    if args.len() != d.parameters
                        && !(args.is_empty() && matches!(d.body, NominalBody::Struct(_)))
                    {
                        return Err(self.argument_error(
                            &format!("type argument count for `{}`", d.identity.qualified()),
                            site,
                            Some(format!("{} type arguments", d.parameters)),
                            Some(format!("{} type arguments", args.len())),
                            Some(&d.identity),
                        ));
                    }
                    if !args.is_empty() {
                        self.apply_constructor_at(
                            &ConcreteType::Constructor(TypeConstructor::Nominal(
                                d.identity.clone(),
                                d.runtime_name.clone(),
                            )),
                            &args,
                            site,
                        )?
                    } else {
                        ConcreteType::Nominal(id, args)
                    }
                }
            }
            SourceType::Type => ConcreteType::Type,
            SourceType::Never => ConcreteType::Never,
        })
    }
}

/// Embedding over symbolic substitutions, rather than coincidentally equal
/// concrete leaves. Constant resets can enlarge an actual type once and still
/// close a finite graph; only retained parameter provenance proves growth.
pub fn symbolic_has_parameter(ty: &SourceType) -> bool {
    match ty {
        SourceType::Named(name, args) => {
            name.starts_with("@parameter.")
                || name.starts_with("@function.parameter.")
                || args.iter().any(symbolic_has_parameter)
        }
        SourceType::Tuple(xs) => xs.iter().any(symbolic_has_parameter),
        SourceType::Array(x, _) => symbolic_has_parameter(x),
        _ => false,
    }
}
pub fn symbolic_embeds(old: &SourceType, new: &SourceType) -> bool {
    use SourceType as T;
    if old == new {
        return true;
    }
    let children: &[SourceType] = match new {
        T::Tuple(xs) | T::Named(_, xs) => xs,
        T::Array(x, _) => std::slice::from_ref(x),
        _ => &[],
    };
    if children.iter().any(|child| symbolic_embeds(old, child)) {
        return true;
    }
    match (old, new) {
        (T::Tuple(xs), T::Tuple(ys)) => {
            xs.len() == ys.len() && xs.iter().zip(ys).all(|(x, y)| symbolic_embeds(x, y))
        }
        (T::Named(a, xs), T::Named(b, ys)) => {
            a == b && xs.len() == ys.len() && xs.iter().zip(ys).all(|(x, y)| symbolic_embeds(x, y))
        }
        (T::Array(x, n), T::Array(y, m)) => n == m && symbolic_embeds(x, y),
        _ => false,
    }
}
impl TypeDeclarations {
    pub(super) fn constructor_kind(&self, constructor: &TypeConstructor) -> Result<FrontendKind> {
        match constructor {
            TypeConstructor::Rc | TypeConstructor::LeakBox => Ok(FrontendKind::unary()),
            TypeConstructor::Nominal(identity, _) => {
                let id = self.nominal_identity(identity)?;
                self.declarations[id.index]
                    .constructor_kind
                    .clone()
                    .filter(|kind| kind.arity() > 0)
                    .ok_or_else(|| type_error("unsupported nominal constructor kind"))
            }
        }
    }
    fn validate_constructor(&self, constructor: &TypeConstructor) -> Result<()> {
        if let TypeConstructor::Nominal(identity, _) = constructor {
            let id = self.nominal_identity(identity)?;
            if !self.declarations[id.index]
                .constructor_kind
                .as_ref()
                .is_some_and(|kind| kind.arity() > 0)
            {
                return Err(type_error(
                    "nominal constructor requires a supported declared arrow kind",
                ));
            }
        }
        Ok(())
    }
    pub fn symbolic_type(
        &self,
        source: &SourceType,
        substitutions: &HashMap<String, SourceType>,
    ) -> Result<SourceType> {
        Ok(match source {
            SourceType::Named(name, args) => {
                if args.is_empty()
                    && let Some(value) = substitutions.get(name)
                {
                    return Ok(value.clone());
                }
                let name = match self.names.get(name) {
                    Some(id) => self.identity(*id)?.qualified(),
                    None => name.clone(),
                };
                SourceType::Named(
                    name,
                    args.iter()
                        .map(|t| self.symbolic_type(t, substitutions))
                        .collect::<Result<_>>()?,
                )
            }
            SourceType::Tuple(xs) => SourceType::Tuple(
                xs.iter()
                    .map(|t| self.symbolic_type(t, substitutions))
                    .collect::<Result<_>>()?,
            ),
            SourceType::Array(x, n) => {
                SourceType::Array(Box::new(self.symbolic_type(x, substitutions)?), *n)
            }
            other => other.clone(),
        })
    }
    pub fn symbolic_checked(
        &self,
        source: &ResolvedSourceType,
        substitutions: &HashMap<String, SourceType>,
    ) -> Result<SourceType> {
        use ResolvedSourceType as R;
        Ok(match source {
            R::Parameter(name, args) if args.is_empty() => substitutions
                .get(name)
                .cloned()
                .ok_or_else(|| type_error("missing symbolic parameter"))?,
            R::Parameter(name, args) => {
                let constructor = substitutions
                    .get(name)
                    .ok_or_else(|| type_error("missing symbolic constructor parameter"))?;
                let arguments = args
                    .iter()
                    .map(|t| self.symbolic_checked(t, substitutions))
                    .collect::<Result<Vec<_>>>()?;
                match constructor {
                    SourceType::Constructor(identity) => {
                        SourceType::Named(identity.name().into(), arguments)
                    }
                    SourceType::Named(name, empty) if empty.is_empty() => {
                        SourceType::Named(name.clone(), arguments)
                    }
                    _ => return Err(type_error("symbolic constructor kind/arity mismatch")),
                }
            }
            R::Nominal(id, args) => SourceType::Named(
                self.identity(*id)?.qualified(),
                args.iter()
                    .map(|t| self.symbolic_checked(t, substitutions))
                    .collect::<Result<_>>()?,
            ),
            R::Tuple(xs) => SourceType::Tuple(
                xs.iter()
                    .map(|t| self.symbolic_checked(t, substitutions))
                    .collect::<Result<_>>()?,
            ),
            R::Array(x, n) => {
                SourceType::Array(Box::new(self.symbolic_checked(x, substitutions)?), *n)
            }
            R::OwnedSlots(x) | R::Rc(x) | R::LeakBox(x) | R::DeviceOwner(x) => SourceType::Named(
                match source {
                    R::OwnedSlots(_) => "OwnedSlots",
                    R::Rc(_) => "Rc",
                    R::LeakBox(_) => "LeakBox",
                    _ => "ArrayVLPTX",
                }
                .into(),
                vec![self.symbolic_checked(x, substitutions)?],
            ),
            R::Kind(arity) => SourceType::Kind(arity.clone()),
            R::Constructor(identity) => SourceType::Constructor(identity.clone()),
            R::Type => SourceType::Type,
            R::Never => SourceType::Never,
            R::Unit => SourceType::Unit,
            R::Scalar(name) => SourceType::Scalar(name.clone()),
            _ => return Err(type_error("non-runtime symbolic argument")),
        })
    }
}

mod core_types;
pub use core_types::ConcreteTypes;

#[cfg(test)]
mod tests;

/// Frontend specialization key and runtime signature, before SSA generation.
/// Type parameters are removed only from the runtime parameter list.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SourceSignature {
    pub identity: DeclarationIdentity,
    pub arguments: Vec<ConcreteType>,
    pub parameters: Vec<ConcreteType>,
    /// None is a compile-time result, never a runtime Unit/TypeId.
    pub result: Option<ConcreteType>,
    pub target: crate::core_ir::Target,
    pub io: bool,
}
impl TypeDeclarations {
    pub(super) fn constructor_evidence(&self) -> std::collections::BTreeMap<String, ConcreteType> {
        let mut values = std::collections::BTreeMap::new();
        for name in self
            .names
            .keys()
            .chain(self.aliases.keys())
            .map(String::as_str)
            .chain(["Rc", "LeakBox"])
        {
            let resolved = self.aliases.get(name).map(String::as_str).unwrap_or(name);
            let identity = self.type_constructor(name).or_else(|| {
                if self.names.contains_key(name) {
                    return None;
                }
                match resolved {
                    "Rc" => Some(TypeConstructor::Rc),
                    "LeakBox" => Some(TypeConstructor::LeakBox),
                    _ => None,
                }
            });
            if let Some(identity) = identity {
                values.insert(name.to_owned(), ConcreteType::Constructor(identity));
            }
        }
        values
    }
    pub(super) fn constructor_contract(
        &self,
        diagnostic: &mut crate::diagnostic::Diagnostic,
        name: &str,
        span: Option<neco_rs_parser::Span>,
        message: &str,
    ) {
        if let Some(id) = self.names.get(name) {
            self.diagnostic_sources.append_site(
                diagnostic,
                &self.declarations[id.index].identity,
                span,
                message,
            );
        }
    }
    pub(super) fn annotation_contract(
        &self,
        diagnostic: &mut crate::diagnostic::Diagnostic,
        name: &str,
    ) {
        if let Some(id) = self.names.get(name) {
            self.diagnostic_sources
                .append_contract(diagnostic, &self.declarations[id.index].identity);
        }
    }
    pub(super) fn type_constructor(&self, name: &str) -> Option<TypeConstructor> {
        let id = self.names.get(name)?;
        let declaration = &self.declarations[id.index];
        (declaration
            .constructor_kind
            .as_ref()
            .is_some_and(|kind| kind.arity() > 0))
        .then(|| {
            TypeConstructor::Nominal(
                declaration.identity.clone(),
                declaration.runtime_name.clone(),
            )
        })
    }
    pub fn specialize_signature(
        &self,
        identity: &DeclarationIdentity,
        function: &super::declarations::StatementFunction,
        arguments: &[ConcreteType],
    ) -> Result<SourceSignature> {
        let mut arguments_iter = arguments.iter();
        let mut substitutions = HashMap::new();
        let mut parameters = vec![];
        for p in &function.parameters {
            let source = parse_type(&p.ty, &self.aliases)?;
            if matches!(source, SourceType::Type | SourceType::Kind(_)) {
                let argument = arguments_iter
                    .next()
                    .ok_or_else(|| type_error("missing function type argument"))?;
                self.to_source(argument)?; // reject foreign declaration IDs
                let expected = match &source {
                    SourceType::Type => FrontendKind::Universe(0),
                    SourceType::Kind(kind) => kind.clone(),
                    _ => unreachable!(),
                };
                if self.value_kind(argument)? != expected {
                    return Err(type_error("function type argument kind mismatch"));
                }
                substitutions.insert(p.name.clone(), argument.clone());
            }
        }
        for (key, _, _) in dependent_parameters(function) {
            let argument = arguments_iter
                .next()
                .ok_or_else(|| type_error("missing dependent field type argument"))?;
            self.to_source(argument)?;
            if matches!(argument, ConcreteType::Constructor(_)) {
                return Err(type_error("dependent field requires Type kind"));
            }
            substitutions.insert(key, argument.clone());
        }
        for p in &function.parameters {
            if !super::source_syntax::is_frontend_type_parameter(&p.ty) {
                parameters
                    .push(self.resolve_with(&parse_type(&p.ty, &self.aliases)?, &substitutions)?);
            }
        }
        if arguments_iter.next().is_some() {
            return Err(type_error("extra function type argument"));
        }
        Ok(SourceSignature {
            identity: identity.clone(),
            arguments: arguments.to_vec(),
            parameters,
            result: match parse_type(&function.result_ty, &self.aliases)? {
                SourceType::Type | SourceType::Kind(_) => None,
                result => Some(self.resolve_with(&result, &substitutions)?),
            },
            target: if function.effect.as_deref() == Some("PTX") {
                crate::core_ir::Target::Ptx
            } else {
                crate::core_ir::Target::Cpu
            },
            io: function.effect.as_deref() == Some("IO"),
        })
    }
    pub fn to_source(&self, concrete: &ConcreteType) -> Result<SourceType> {
        Ok(match concrete {
            ConcreteType::Constructor(identity) => {
                self.validate_constructor(identity)?;
                SourceType::Constructor(identity.clone())
            }
            ConcreteType::Type => SourceType::Type,
            ConcreteType::Kind(arity) => SourceType::Kind(arity.clone()),
            ConcreteType::Never => SourceType::Never,
            ConcreteType::Unit => SourceType::Unit,
            ConcreteType::Scalar(n) => SourceType::Scalar(n.clone()),
            ConcreteType::Tuple(ts) => SourceType::Tuple(
                ts.iter()
                    .map(|t| self.to_source(t))
                    .collect::<Result<_>>()?,
            ),
            ConcreteType::Array(e, n) => SourceType::Array(Box::new(self.to_source(e)?), *n),
            ConcreteType::Rc(payload) => {
                SourceType::Named("Rc".into(), vec![self.to_source(payload)?])
            }
            ConcreteType::OwnedSlots(element) => {
                SourceType::Named("OwnedSlots".into(), vec![self.to_source(element)?])
            }
            ConcreteType::SharedView(element) => {
                SourceType::Named("SharedView".into(), vec![self.to_source(element)?])
            }
            ConcreteType::DeviceView(element) => {
                SourceType::Named("DeviceView".into(), vec![self.to_source(element)?])
            }
            ConcreteType::DeviceOwner(element) => {
                SourceType::Named("ArrayVLPTX".into(), vec![self.to_source(element)?])
            }
            ConcreteType::LeakBox(payload) => {
                SourceType::Named("LeakBox".into(), vec![self.to_source(payload)?])
            }
            ConcreteType::Nominal(id, args) => {
                if id.registry != self.registry {
                    return Err(type_error("foreign nominal ID"));
                }
                let declaration = self
                    .declarations
                    .get(id.index)
                    .ok_or_else(|| type_error("unknown nominal ID"))?;
                if args.len() != declaration.parameters
                    && !(args.is_empty() && matches!(declaration.body, NominalBody::Struct(_)))
                {
                    return Err(type_error("concrete type argument count"));
                }
                SourceType::Named(
                    declaration.runtime_name.clone(),
                    args.iter()
                        .map(|t| self.to_source(t))
                        .collect::<Result<_>>()?,
                )
            }
        })
    }
}

/// Checked source type identity before monomorphization. Named declarations are
/// resolved once; parameters and non-values are explicit rather than fake IDs.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ResolvedSourceType {
    Kind(FrontendKind),
    Constructor(TypeConstructor),
    Unit,
    Scalar(String),
    Type,
    Never,
    Tuple(Vec<ResolvedSourceType>),
    Array(Box<ResolvedSourceType>, Option<i32>),
    Nominal(NominalId, Vec<ResolvedSourceType>),
    Parameter(String, Vec<ResolvedSourceType>),
    Rc(Box<ResolvedSourceType>),
    LeakBox(Box<ResolvedSourceType>),
    OwnedSlots(Box<ResolvedSourceType>),
    DeviceOwner(Box<ResolvedSourceType>),
    DeviceView(Box<ResolvedSourceType>),
    SharedView(Box<ResolvedSourceType>),
}
impl TypeDeclarations {
    /// Structural immutable Rc payloads; obligations authorize abstract leaves,
    /// never mutable storage. Revisited nominal nodes are recursive declarations,
    /// not runtime heap cycles. Concrete layout validation still runs at lowering.
    pub fn is_rc_payload(
        &self,
        ty: &ResolvedSourceType,
        obligations: &[ResolvedSourceType],
    ) -> bool {
        fn source(d: &TypeDeclarations, t: &ResolvedSourceType) -> Option<SourceType> {
            use ResolvedSourceType as R;
            Some(match t {
                R::Unit => SourceType::Unit,
                R::Type => SourceType::Type,
                R::Scalar(n) => SourceType::Scalar(n.clone()),
                R::Parameter(n, xs) => SourceType::Named(
                    format!("@rc-parameter:{n}"),
                    xs.iter().map(|x| source(d, x)).collect::<Option<_>>()?,
                ),
                R::Nominal(id, xs) => SourceType::Named(
                    {
                        d.identity(*id).ok()?;
                        d.declarations.get(id.index)?.runtime_name.clone()
                    },
                    xs.iter().map(|x| source(d, x)).collect::<Option<_>>()?,
                ),
                R::Tuple(xs) => {
                    SourceType::Tuple(xs.iter().map(|x| source(d, x)).collect::<Option<_>>()?)
                }
                R::Rc(x) => SourceType::Named("Rc".into(), vec![source(d, x)?]),
                R::Array(x, n) => SourceType::Array(Box::new(source(d, x)?), *n),
                R::LeakBox(x) => SourceType::Named("LeakBox".into(), vec![source(d, x)?]),
                R::OwnedSlots(x) => SourceType::Named("OwnedSlots".into(), vec![source(d, x)?]),
                R::DeviceOwner(x) => SourceType::Named("ArrayVLPTX".into(), vec![source(d, x)?]),
                R::SharedView(x) => SourceType::Named("SharedView".into(), vec![source(d, x)?]),
                R::DeviceView(x) => SourceType::Named("DeviceView".into(), vec![source(d, x)?]),
                R::Kind(kind) => SourceType::Kind(kind.clone()),
                R::Constructor(c) => SourceType::Constructor(c.clone()),
                R::Never => SourceType::Never,
            })
        }
        fn visit(
            d: &TypeDeclarations,
            t: &SourceType,
            obligations: &[SourceType],
            seen: &mut HashSet<SourceType>,
        ) -> bool {
            if obligations.contains(t) {
                return true;
            }
            match t {
                SourceType::Scalar(n) if n == "FileDescriptor" => false,
                SourceType::Unit | SourceType::Type | SourceType::Scalar(_) => true,
                SourceType::Tuple(xs) => xs.iter().all(|x| visit(d, x, obligations, seen)),
                SourceType::Named(n, xs) if n == "Rc" && xs.len() == 1 => {
                    seen.contains(&xs[0]) || visit(d, &xs[0], obligations, seen)
                }
                SourceType::Named(n, args) => {
                    let Some(id) = d.names.get(n) else {
                        return false;
                    };
                    let declaration = &d.declarations[id.index];
                    if declaration.legacy_rc {
                        return false;
                    }
                    if seen.contains(t) {
                        return !matches!(declaration.body, NominalBody::Struct(_));
                    }
                    // Match the existing concrete payload validator's expansion bound.
                    if seen.len() >= 128 {
                        return false;
                    }
                    seen.insert(t.clone());
                    let result = match &declaration.body {
                        NominalBody::Struct(fields) => fields.iter().all(|(_, f)| {
                            parse_type(f, &d.aliases).is_ok_and(|f| visit(d, &f, obligations, seen))
                        }),
                        NominalBody::Adt(variants) => variants.iter().all(|variant| {
                            let names = &variant.parameters;
                            if names.len() != args.len() {
                                return false;
                            }
                            let bindings = names
                                .iter()
                                .filter_map(Clone::clone)
                                .zip(args.iter().cloned())
                                .collect();
                            variant.fields.iter().all(|f| {
                                parse_type(f, &d.aliases).is_ok_and(|f| {
                                    visit(
                                        d,
                                        &super::ownership::substitute(&f, &bindings),
                                        obligations,
                                        seen,
                                    )
                                })
                            })
                        }),
                    };
                    seen.remove(t);
                    result
                }
                _ => false,
            }
        }
        let Some(ty) = source(self, ty) else {
            return false;
        };
        let obligations = obligations
            .iter()
            .filter_map(|x| source(self, x))
            .collect::<Vec<_>>();
        visit(self, &ty, &obligations, &mut HashSet::new())
    }
    /// Structural Copy classification shared by contracts and ownership checking.
    /// Unknown parameters need an explicit Copy obligation; ownership-bearing
    /// handles never become Copy through an implementation declaration.
    pub fn is_copy(
        &self,
        ty: &ResolvedSourceType,
        parameters: &std::collections::HashSet<String>,
    ) -> bool {
        self.is_copy_with_obligations(ty, parameters, &[])
    }
    pub fn is_copy_with_obligations(
        &self,
        ty: &ResolvedSourceType,
        parameters: &std::collections::HashSet<String>,
        obligations: &[ResolvedSourceType],
    ) -> bool {
        fn substitute(
            t: ResolvedSourceType,
            bindings: &HashMap<String, ResolvedSourceType>,
        ) -> ResolvedSourceType {
            use ResolvedSourceType as R;
            match t {
                R::Parameter(n, xs) if xs.is_empty() => {
                    bindings.get(&n).cloned().unwrap_or(R::Parameter(n, xs))
                }
                R::Tuple(xs) => R::Tuple(xs.into_iter().map(|x| substitute(x, bindings)).collect()),
                R::Nominal(id, xs) => R::Nominal(
                    id,
                    xs.into_iter().map(|x| substitute(x, bindings)).collect(),
                ),
                R::Array(x, n) => R::Array(Box::new(substitute(*x, bindings)), n),
                other => other,
            }
        }
        fn visit(
            d: &TypeDeclarations,
            t: &ResolvedSourceType,
            parameters: &std::collections::HashSet<String>,
            seen: &mut Vec<ResolvedSourceType>,
            obligations: &[ResolvedSourceType],
        ) -> bool {
            use ResolvedSourceType as R;
            if obligations.contains(t) {
                return true;
            }
            match t {
                R::Scalar(n) if n == "FileDescriptor" => false,
                R::Unit
                | R::Scalar(_)
                | R::Type
                | R::Kind(_)
                | R::Constructor(_)
                | R::Never
                | R::LeakBox(_) => true,
                R::Parameter(n, xs) => xs.is_empty() && parameters.contains(n),
                R::Tuple(xs) => xs
                    .iter()
                    .all(|x| visit(d, x, parameters, seen, obligations)),
                R::Nominal(id, args) => {
                    if d.identity(*id).is_err() || seen.contains(t) || seen.len() >= 128 {
                        return false;
                    }
                    let declaration = &d.declarations[id.index];
                    if declaration.legacy_rc {
                        return false;
                    }
                    seen.push(t.clone());
                    let result = match &declaration.body {
                        NominalBody::Struct(fields) => fields.iter().all(|(_, f)| {
                            parse_type(f, &d.aliases)
                                .and_then(|f| d.resolve_checked(&f, parameters))
                                .is_ok_and(|f| visit(d, &f, parameters, seen, obligations))
                        }),
                        NominalBody::Adt(variants) => variants.iter().all(|variant| {
                            let names: Vec<_> =
                                variant.parameters.iter().filter_map(Clone::clone).collect();
                            let bindings =
                                names.iter().cloned().zip(args.iter().cloned()).collect();
                            let mut bound = parameters.clone();
                            bound.extend(names);
                            variant.fields.iter().all(|f| {
                                parse_type(f, &d.aliases)
                                    .and_then(|f| d.resolve_checked(&f, &bound))
                                    .is_ok_and(|f| {
                                        visit(
                                            d,
                                            &substitute(f, &bindings),
                                            parameters,
                                            seen,
                                            obligations,
                                        )
                                    })
                            })
                        }),
                    };
                    seen.pop();
                    result
                }
                R::Array(..)
                | R::OwnedSlots(_)
                | R::Rc(_)
                | R::DeviceOwner(_)
                | R::SharedView(_)
                | R::DeviceView(_) => false,
            }
        }
        visit(self, ty, parameters, &mut vec![], obligations)
    }
    pub fn resolve_checked(
        &self,
        source: &SourceType,
        parameters: &std::collections::HashSet<String>,
    ) -> Result<ResolvedSourceType> {
        use ResolvedSourceType as R;
        let source = self.normalize_kinds(source, parameters);
        Ok(match &source {
            SourceType::Kind(arity) => R::Kind(arity.clone()),
            SourceType::Constructor(identity) => {
                self.validate_constructor(identity)?;
                R::Constructor(identity.clone())
            }
            SourceType::Unit => R::Unit,
            SourceType::Type => R::Type,
            SourceType::Never => R::Never,
            SourceType::Scalar(n) => R::Scalar(n.clone()),
            SourceType::Tuple(ts) => R::Tuple(
                ts.iter()
                    .map(|t| self.resolve_checked(t, parameters))
                    .collect::<Result<_>>()?,
            ),
            SourceType::Array(e, n) => R::Array(Box::new(self.resolve_checked(e, parameters)?), *n),
            SourceType::Named(n, ts) => {
                let args = ts
                    .iter()
                    .map(|t| self.resolve_checked(t, parameters))
                    .collect::<Result<Vec<_>>>()?;
                if parameters.contains(n) {
                    R::Parameter(n.clone(), args)
                } else if matches!(
                    n.as_str(),
                    "Rc" | "LeakBox" | "ArrayVLPTX" | "DeviceView" | "SharedView" | "OwnedSlots"
                ) {
                    let [payload] = args.as_slice() else {
                        return Err(type_error("checked handle arity"));
                    };
                    match n.as_str() {
                        "OwnedSlots" => R::OwnedSlots(Box::new(payload.clone())),
                        "Rc" => R::Rc(Box::new(payload.clone())),
                        "LeakBox" => R::LeakBox(Box::new(payload.clone())),
                        "ArrayVLPTX" => R::DeviceOwner(Box::new(payload.clone())),
                        "SharedView" => R::SharedView(Box::new(payload.clone())),
                        _ => R::DeviceView(Box::new(payload.clone())),
                    }
                } else {
                    let id = self
                        .names
                        .get(n)
                        .copied()
                        .ok_or_else(|| type_error(format!("unresolved checked type `{n}`")))?;
                    // Keep source checker acceptance for declarations that will
                    // only later be instantiated. Concrete resolve checks arity.
                    R::Nominal(id, args)
                }
            }
        })
    }
    pub fn concretize_checked(
        &self,
        source: &ResolvedSourceType,
        parameters: &HashMap<String, ConcreteType>,
    ) -> Result<ConcreteType> {
        use ResolvedSourceType as R;
        Ok(match source {
            R::Kind(arity) => ConcreteType::Kind(arity.clone()),
            R::Constructor(identity) => ConcreteType::Constructor(identity.clone()),
            R::Unit => ConcreteType::Unit,
            R::Scalar(n) => ConcreteType::Scalar(n.clone()),
            R::Tuple(ts) => ConcreteType::Tuple(
                ts.iter()
                    .map(|t| self.concretize_checked(t, parameters))
                    .collect::<Result<_>>()?,
            ),
            R::Array(e, n) => {
                ConcreteType::Array(Box::new(self.concretize_checked(e, parameters)?), *n)
            }
            R::Nominal(id, args) => {
                let t = ConcreteType::Nominal(
                    *id,
                    args.iter()
                        .map(|t| self.concretize_checked(t, parameters))
                        .collect::<Result<_>>()?,
                );
                self.to_source(&t)?;
                t
            }
            R::Parameter(n, args) => {
                let t = parameters
                    .get(n)
                    .cloned()
                    .ok_or_else(|| type_error(format!("unspecialized parameter `{n}`")))?;
                self.to_source(&t)?;
                if args.is_empty() {
                    t
                } else {
                    let args = args
                        .iter()
                        .map(|arg| self.concretize_checked(arg, parameters))
                        .collect::<Result<Vec<_>>>()?;
                    self.apply_constructor(&t, &args)?
                }
            }
            R::Rc(t) => ConcreteType::Rc(Box::new(self.concretize_checked(t, parameters)?)),
            R::LeakBox(t) => {
                ConcreteType::LeakBox(Box::new(self.concretize_checked(t, parameters)?))
            }
            R::Type => ConcreteType::Type,
            R::Never => ConcreteType::Never,
            R::OwnedSlots(element) => {
                ConcreteType::OwnedSlots(Box::new(self.concretize_checked(element, parameters)?))
            }
            R::DeviceOwner(element) => {
                ConcreteType::DeviceOwner(Box::new(self.concretize_checked(element, parameters)?))
            }
            R::SharedView(element) => {
                ConcreteType::SharedView(Box::new(self.concretize_checked(element, parameters)?))
            }
            R::DeviceView(element) => {
                ConcreteType::DeviceView(Box::new(self.concretize_checked(element, parameters)?))
            }
        })
    }
}
