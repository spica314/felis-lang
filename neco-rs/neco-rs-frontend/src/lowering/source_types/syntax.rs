use crate::{Error, Result};
use neco_rs_parser::Term;
use std::collections::HashMap;

use super::super::symbol::DeclarationIdentity;
use super::super::ungroup;
use super::super::{
    declarations, normalize_numeric_literal_arguments, numeric_literals, source_syntax,
};
use super::{KIND_ANNOTATION_SHAPE, type_error};

/// Exact frontend kind. Arrow domains may themselves be kinds; universes are
/// part of equality and never inferred from runtime layout.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum FrontendKind {
    Universe(u64),
    Arrow(Box<Self>, Box<Self>),
}
impl FrontendKind {
    /// The kind of a universe value is its successor, never Type[0].
    pub(in crate::lowering) fn successor(level: u64) -> Result<Self> {
        level
            .checked_add(1)
            .map(Self::Universe)
            .ok_or_else(|| type_error("Type universe successor overflow"))
    }
    pub(in crate::lowering) fn unary() -> Self {
        Self::Arrow(Box::new(Self::Universe(0)), Box::new(Self::Universe(0)))
    }
    pub(in crate::lowering) fn arity(&self) -> usize {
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

pub(in crate::lowering) fn frontend_kind(term: &Term) -> Result<FrontendKind> {
    frontend_kind_at(term).map_err(|_| invalid_frontend_kind())
}

fn invalid_frontend_kind() -> Error {
    type_error("kind parameter must be Type universe or an arrow between kinds")
}

/// Return the first rejected leaf from the existing domain-before-result walk.
pub(in crate::lowering) fn frontend_kind_at(
    term: &Term,
) -> std::result::Result<FrontendKind, &Term> {
    use neco_rs_parser::ArrowParameter;
    let term = ungroup(term);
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
    if source_syntax::is_type_universe_annotation(term)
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
    pub(in crate::lowering) fn name(&self) -> &str {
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

pub(in crate::lowering) fn parse_type(
    term: &Term,
    aliases: &HashMap<String, String>,
) -> Result<SourceType> {
    parse_type_reporting(term, aliases, &|error, _, _, _| error)
}

pub(in crate::lowering) enum TypeParseSite {
    Builtin,
    KindArrow,
}

/// The same parser and rejection order, with metadata at existing type failures.
pub(in crate::lowering) fn parse_type_reporting(
    term: &Term,
    aliases: &HashMap<String, String>,
    report: &impl Fn(Error, &Term, &str, TypeParseSite) -> Error,
) -> Result<SourceType> {
    use SourceType as Ty;
    fn name(term: &Term) -> Result<String> {
        let Term::Path(path) = ungroup(term) else {
            return Err(Error::Unsupported("ownership: invalid type".into()));
        };
        Ok(path
            .segments
            .iter()
            .map(|segment| segment.lexeme.as_str())
            .collect::<Vec<_>>()
            .join("::"))
    }
    let builtin =
        |error, term: &Term, expected: &str| report(error, term, expected, TypeParseSite::Builtin);
    Ok(match ungroup(term) {
        Term::Arrow(_) => Ty::Kind(frontend_kind_at(term).map_err(|site| {
            report(
                invalid_frontend_kind(),
                site,
                KIND_ANNOTATION_SHAPE,
                TypeParseSite::KindArrow,
            )
        })?),
        Term::Unit => Ty::Unit,
        Term::Tuple(types) => Ty::Tuple(
            types
                .iter()
                .map(|ty| parse_type_reporting(ty, aliases, report))
                .collect::<Result<_>>()?,
        ),
        Term::FieldAccess { .. } => {
            let (root, fields) = dependent_path(term)
                .ok_or_else(|| type_error("dependent type requires a parameter field path"))?;
            Ty::Named(dependent_key(&root, &fields), vec![])
        }
        Term::Path(_) => {
            let name = name(term)?;
            let name = aliases.get(&name).map(String::as_str).unwrap_or(&name);
            match name {
                "i32" | "i64" | "u32" | "u64" | "f32" | "u8" | "bool" | "StaticBytes"
                | "FileDescriptor" | "StandardDescriptor" => Ty::Scalar(name.into()),
                "Type" => Ty::Type,
                "@builtin:bool" => Ty::Scalar("bool".into()),
                "@builtin:never" => Ty::Never,
                _ => Ty::Named(name.into(), vec![]),
            }
        }
        Term::Application { callee, arguments } => {
            let name = name(callee)?;
            // A lexical call head is still a local constructor in a type
            // position (for example F T). Kind checking below remains required;
            // the runtime checker separately rejects noncallable local heads.
            let name = name.strip_prefix("@local:").unwrap_or(&name);
            let name = aliases.get(name).map(String::as_str).unwrap_or(name);
            let arguments = normalize_numeric_literal_arguments(arguments);
            match name {
                "Type" => {
                    let [Term::IntegerLiteral(level)] = arguments.as_slice() else {
                        return Err(builtin(
                            type_error("Type requires one nonnegative universe level"),
                            term,
                            "one nonnegative universe level",
                        ));
                    };
                    let level = level.parse::<u64>().map_err(|_| {
                        builtin(
                            type_error("invalid Type universe level"),
                            &arguments[0],
                            "universe level representable as u64",
                        )
                    })?;
                    FrontendKind::successor(level).map_err(|error| {
                        builtin(
                            error,
                            &arguments[0],
                            "universe level with representable successor",
                        )
                    })?;
                    if level == 0 {
                        Ty::Type
                    } else {
                        Ty::Kind(FrontendKind::Universe(level))
                    }
                }
                "Array" | "ArrayVL" => {
                    if arguments.len() != if name == "Array" { 2 } else { 1 } {
                        return Err(builtin(
                            Error::Unsupported("ownership: array type arity".into()),
                            term,
                            if name == "Array" {
                                "2 arguments (element type, length)"
                            } else {
                                "1 argument (element type)"
                            },
                        ));
                    }
                    let length = if name == "Array" {
                        match numeric_literals::literal(&arguments[1], "i32").map_err(|error| {
                            builtin(error, &arguments[1], "nonnegative i32 constant length")
                        })? {
                            crate::core_ir::Constant::I32(length) if length >= 0 => Some(length),
                            _ => {
                                return Err(builtin(
                                    Error::Unsupported(
                                        "ownership: fixed length must be a nonnegative i32 constant"
                                            .into(),
                                    ),
                                    &arguments[1],
                                    "nonnegative i32 constant length",
                                ));
                            }
                        }
                    } else {
                        None
                    };
                    Ty::Array(
                        Box::new(parse_type_reporting(&arguments[0], aliases, report)?),
                        length,
                    )
                }
                _ => Ty::Named(
                    name.into(),
                    arguments
                        .iter()
                        .map(|ty| parse_type_reporting(ty, aliases, report))
                        .collect::<Result<_>>()?,
                ),
            }
        }
        _ => {
            return Err(Error::Unsupported(format!(
                "ownership: unsupported owned type {term:?}"
            )));
        }
    })
}

/// A parameter field type is an abstract checked type variable. The internal
/// name cannot be written as a source identifier or confused with a declaration.
pub(in crate::lowering) fn dependent_key(root: &str, fields: &[String]) -> String {
    format!("$field:{root}.{}", fields.join("."))
}

pub(in crate::lowering) fn dependent_path(term: &Term) -> Option<(String, Vec<String>)> {
    let mut term = ungroup(term);
    let mut fields = vec![];
    while let Term::FieldAccess { receiver, field } = term {
        fields.push(field.clone());
        term = ungroup(receiver);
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
    function: &declarations::StatementFunction,
) -> Vec<(String, usize, Vec<String>)> {
    fn visit(term: &Term, out: &mut std::collections::BTreeSet<(String, Vec<String>)>) {
        if let Some(path) = dependent_path(term) {
            out.insert(path);
            return;
        }
        match ungroup(term) {
            Term::Tuple(fields) => {
                for field in fields {
                    visit(field, out);
                }
            }
            Term::Application { callee, arguments } => {
                visit(callee, out);
                for argument in arguments {
                    visit(argument, out);
                }
            }
            _ => (),
        }
    }
    let mut paths = Default::default();
    for term in function
        .parameters
        .iter()
        .map(|parameter| &parameter.ty)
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
                    .position(|parameter| parameter.name == root)
                    .unwrap_or(usize::MAX),
                fields,
            )
        })
        .collect()
}

pub fn frontend_parameter_names(function: &declarations::StatementFunction) -> Vec<String> {
    function
        .parameters
        .iter()
        .filter(|parameter| source_syntax::is_frontend_type_parameter(&parameter.ty))
        .map(|parameter| parameter.name.clone())
        .chain(
            dependent_parameters(function)
                .into_iter()
                .map(|(key, _, _)| key),
        )
        .collect()
}
