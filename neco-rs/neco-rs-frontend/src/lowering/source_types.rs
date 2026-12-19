//! Source type data and concrete nominal interning. No runtime slots or old IR.
use crate::{Error, Result};
use neco_rs_parser::{Span, Term};
use std::collections::{HashMap, HashSet};

pub(super) const KIND_ANNOTATION_SHAPE: &str = "Type[n] or an arrow between kinds";
mod registry;
mod syntax;
pub use syntax::{
    FrontendKind, SourceType, TypeConstructor, dependent_parameters, frontend_parameter_names,
};
pub(in crate::lowering) use syntax::{
    TypeParseSite, dependent_path, frontend_kind, frontend_kind_at, parse_type,
    parse_type_reporting,
};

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
}

mod core_types;
mod resolution;
mod symbolic;
pub use core_types::ConcreteTypes;
pub use symbolic::{symbolic_embeds, symbolic_has_parameter};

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
