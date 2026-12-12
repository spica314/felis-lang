//! Finite whole-value normal-return evidence shared by frontend and SSA.
//! Bottom is an unresolved recursive edge; Opaque is an unsupported normal edge.
use std::collections::BTreeSet;

/// Empty storage has no initialized normal read. Unknown storage has normal
/// values without proof and must never become empty again after a write.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum StorageEvidence<T> {
    Empty,
    Known(T),
    Unknown,
}
impl<T: Clone> StorageEvidence<T> {
    pub fn merge(&self, other: &Self, join: impl FnOnce(&T, &T) -> Option<T>) -> Self {
        match (self, other) {
            (Self::Unknown, _) | (_, Self::Unknown) => Self::Unknown,
            (Self::Empty, value) | (value, Self::Empty) => value.clone(),
            (Self::Known(left), Self::Known(right)) => {
                join(left, right).map(Self::Known).unwrap_or(Self::Unknown)
            }
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Origin {
    Bottom,
    Parameters(BTreeSet<usize>),
    Projected(BTreeSet<(usize, Vec<Field>)>),
    Captured(BTreeSet<String>),
    CaptureProjected(BTreeSet<(String, Vec<Field>)>),
    Fixed(super::source_types::ConcreteType),
    Struct(BTreeMap<String, Origin>),
    Tuple(Vec<Origin>),
    Rc(Box<Origin>),
    Opaque,
}
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Field {
    Name(String),
    Index(usize),
    RcPayload,
}
impl Origin {
    pub fn parameter(index: usize) -> Self {
        Self::Parameters(BTreeSet::from([index]))
    }
    pub fn merge(self, other: Self) -> Self {
        match (self, other) {
            (Self::Opaque, _) | (_, Self::Opaque) => Self::Opaque,
            (Self::Bottom, other) | (other, Self::Bottom) => other,
            (Self::Parameters(mut left), Self::Parameters(right)) => {
                left.extend(right);
                Self::Parameters(left)
            }
            (Self::Projected(mut left), Self::Projected(right)) => {
                left.extend(right);
                Self::Projected(left)
            }
            (Self::Captured(mut left), Self::Captured(right)) => {
                left.extend(right);
                Self::Captured(left)
            }
            (Self::CaptureProjected(mut left), Self::CaptureProjected(right)) => {
                left.extend(right);
                Self::CaptureProjected(left)
            }
            (Self::Fixed(left), Self::Fixed(right)) if left == right => Self::Fixed(left),
            (Self::Struct(left), Self::Struct(mut right)) if left.keys().eq(right.keys()) => {
                Self::Struct(
                    left.into_iter()
                        .map(|(n, l)| {
                            let r = right.remove(&n).unwrap();
                            (n, l.merge(r))
                        })
                        .collect(),
                )
            }
            (Self::Tuple(left), Self::Tuple(right)) if left.len() == right.len() => Self::Tuple(
                left.into_iter()
                    .zip(right)
                    .map(|(l, r)| l.merge(r))
                    .collect(),
            ),
            (Self::Rc(left), Self::Rc(right)) => Self::Rc(Box::new(left.merge(*right))),
            _ => Self::Opaque,
        }
    }
    pub fn substitute(&self, mut argument: impl FnMut(usize) -> Self) -> Self {
        self.substitute_with(&mut argument)
    }
    fn substitute_with(&self, argument: &mut dyn FnMut(usize) -> Self) -> Self {
        match self {
            Self::Parameters(indices) => indices
                .iter()
                .fold(Self::Bottom, |result, index| result.merge(argument(*index))),
            Self::Projected(places) => places.iter().fold(Self::Bottom, |result, (index, path)| {
                let mut value = argument(*index);
                for field in path {
                    value = value.project(field);
                }
                result.merge(value)
            }),
            Self::Struct(fields) => Self::Struct(
                fields
                    .iter()
                    .map(|(n, v)| (n.clone(), v.substitute_with(argument)))
                    .collect(),
            ),
            Self::Tuple(fields) => {
                Self::Tuple(fields.iter().map(|v| v.substitute_with(argument)).collect())
            }
            Self::Rc(payload) => Self::Rc(Box::new(payload.substitute_with(argument))),
            other => other.clone(),
        }
    }
    pub fn project(self, field: &Field) -> Self {
        match (self, field) {
            (Self::Struct(mut fields), Field::Name(n)) => fields.remove(n).unwrap_or(Self::Opaque),
            (Self::Tuple(fields), Field::Index(i)) => {
                fields.get(*i).cloned().unwrap_or(Self::Opaque)
            }
            (Self::Rc(payload), Field::RcPayload) => *payload,
            (Self::Bottom, _) => Self::Bottom,
            _ => Self::Opaque,
        }
    }
    pub fn bind_captures(&self, value: &mut dyn FnMut(&str) -> Self) -> Self {
        match self {
            Self::Captured(names) => names
                .iter()
                .fold(Self::Bottom, |result, n| result.merge(value(n))),
            Self::CaptureProjected(places) => {
                places.iter().fold(Self::Bottom, |result, (name, path)| {
                    let mut origin = value(name);
                    for field in path {
                        origin = origin.project(field);
                    }
                    result.merge(origin)
                })
            }
            Self::Struct(fields) => Self::Struct(
                fields
                    .iter()
                    .map(|(n, v)| (n.clone(), v.bind_captures(value)))
                    .collect(),
            ),
            Self::Tuple(fields) => {
                Self::Tuple(fields.iter().map(|v| v.bind_captures(value)).collect())
            }
            Self::Rc(payload) => Self::Rc(Box::new(payload.bind_captures(value))),
            _ => self.clone(),
        }
    }
    pub fn captured_schema(&self, name: &str) -> Self {
        match self {
            Self::Parameters(_) => Self::Captured(BTreeSet::from([name.to_owned()])),
            Self::Projected(places) => Self::CaptureProjected(
                places
                    .iter()
                    .map(|(_, path)| (name.to_owned(), path.clone()))
                    .collect(),
            ),
            Self::Struct(fields) => Self::Struct(
                fields
                    .iter()
                    .map(|(n, v)| (n.clone(), v.captured_schema(name)))
                    .collect(),
            ),
            Self::Tuple(fields) => {
                Self::Tuple(fields.iter().map(|v| v.captured_schema(name)).collect())
            }
            Self::Rc(payload) => Self::Rc(Box::new(payload.captured_schema(name))),
            _ => self.clone(),
        }
    }
    /// Result nodes are bounded by the declared finite field schema, including
    /// before malformed declarations are rejected. An ungrounded recursive
    /// reconstruction cannot create ever-deeper symbolic aggregate nodes.
    pub fn constrain(self, schema: &Self) -> Self {
        match (self, schema) {
            (Self::Bottom, _) => Self::Bottom,
            (Self::Struct(mut fields), Self::Struct(shape)) if fields.keys().eq(shape.keys()) => {
                Self::Struct(
                    shape
                        .iter()
                        .map(|(n, s)| (n.clone(), fields.remove(n).unwrap().constrain(s)))
                        .collect(),
                )
            }
            (Self::Tuple(fields), Self::Tuple(shape)) if fields.len() == shape.len() => {
                Self::Tuple(
                    fields
                        .into_iter()
                        .zip(shape)
                        .map(|(v, s)| v.constrain(s))
                        .collect(),
                )
            }
            (Self::Rc(payload), Self::Rc(shape)) => Self::Rc(Box::new(payload.constrain(shape))),
            (
                value @ (Self::Parameters(_)
                | Self::Projected(_)
                | Self::Captured(_)
                | Self::CaptureProjected(_)),
                Self::Rc(_),
            ) => value,
            (_, Self::Opaque) => Self::Opaque,
            (
                value @ (Self::Parameters(_)
                | Self::Projected(_)
                | Self::Captured(_)
                | Self::CaptureProjected(_)
                | Self::Fixed(_)),
                Self::Parameters(_) | Self::Projected(_),
            ) => value,
            _ => Self::Opaque,
        }
    }
}

use neco_rs_parser::{BindingPattern, Block, ElseBranch, Statement, Term};
use std::collections::{BTreeMap, HashMap};
/// Expand only finite declared tuple/struct fields. Recursive nominal payloads
/// remain whole-value boundaries; projection never grows a symbolic path.
fn source_parameter(
    term: &Term,
    index: usize,
    structs: &HashMap<String, super::declarations::StructSignature>,
) -> Origin {
    fn visit(
        ty: &super::source_types::SourceType,
        index: usize,
        path: Vec<Field>,
        structs: &HashMap<String, super::declarations::StructSignature>,
        active: &mut BTreeSet<String>,
    ) -> Origin {
        use super::source_types::SourceType as T;
        match ty {
            T::Named(n, _) if structs.contains_key(n) && active.insert(n.clone()) => {
                let fields = structs[n]
                    .fields
                    .iter()
                    .map(|f| {
                        let mut next = path.clone();
                        next.push(Field::Name(f.name.clone()));
                        let origin = super::source_types::parse_type(&f.ty, &HashMap::new())
                            .map(|t| visit(&t, index, next, structs, active))
                            .unwrap_or(Origin::Opaque);
                        (f.name.clone(), origin)
                    })
                    .collect();
                active.remove(n);
                Origin::Struct(fields)
            }
            T::Named(n, args) if n == "Rc" && args.len() == 1 => {
                let mut next = path;
                next.push(Field::RcPayload);
                Origin::Rc(Box::new(visit(&args[0], index, next, structs, active)))
            }
            T::Tuple(fields) => Origin::Tuple(
                fields
                    .iter()
                    .enumerate()
                    .map(|(i, t)| {
                        let mut next = path.clone();
                        next.push(Field::Index(i));
                        visit(t, index, next, structs, active)
                    })
                    .collect(),
            ),
            T::Scalar(_) | T::Unit if !path.is_empty() => Origin::Opaque,
            _ if path.is_empty() => Origin::parameter(index),
            _ => Origin::Projected(BTreeSet::from([(index, path)])),
        }
    }
    super::source_types::parse_type(term, &HashMap::new())
        .map(|ty| visit(&ty, index, vec![], structs, &mut BTreeSet::new()))
        .unwrap_or(Origin::parameter(index))
}
/// Conservative finite summaries over normalized declaration names. Every
/// unsupported normal result poisons the proof rather than acting as Bottom.
pub(super) fn solve_source(
    functions: &HashMap<String, super::declarations::StatementFunction>,
    structs: &HashMap<String, super::declarations::StructSignature>,
    fixed: &BTreeMap<String, super::source_types::ConcreteType>,
    aliases: &HashMap<String, String>,
) -> HashMap<String, Origin> {
    fn path_name(t: &Term) -> Option<String> {
        let Term::Path(p) = super::ungroup(t) else {
            return None;
        };
        super::simple_path_segments(p).map(|p| p.join("::"))
    }
    fn term(
        t: &Term,
        env: &BTreeMap<String, Origin>,
        summaries: &HashMap<String, Origin>,
        returns: &mut Origin,
    ) -> Origin {
        match super::ungroup(t) {
            Term::Path(_) => path_name(t)
                .map(|n| {
                    env.get(&n).cloned().unwrap_or_else(|| {
                        if summaries.contains_key(&n) {
                            Origin::Captured(BTreeSet::from([n]))
                        } else {
                            Origin::Opaque
                        }
                    })
                })
                .unwrap_or(Origin::Opaque),
            Term::Block(b) => block(b, env, summaries, returns),
            Term::If(b) => branch(b, env, summaries, returns),
            Term::StructLiteral { fields, .. } => Origin::Struct(
                fields
                    .iter()
                    .map(|f| (f.name.clone(), term(&f.value, env, summaries, returns)))
                    .collect(),
            ),
            Term::Tuple(fields) => Origin::Tuple(
                fields
                    .iter()
                    .map(|f| term(f, env, summaries, returns))
                    .collect(),
            ),
            Term::FieldAccess { receiver, field } => {
                term(receiver, env, summaries, returns).project(&Field::Name(field.clone()))
            }
            Term::Application { callee, arguments } => {
                let arguments = super::normalize_numeric_literal_arguments(arguments);
                path_name(callee)
                    .and_then(|n| summaries.get(&n))
                    .unwrap_or(&Origin::Opaque)
                    .substitute(|i| {
                        arguments
                            .get(i)
                            .map(|a| term(a, env, summaries, returns))
                            .unwrap_or(Origin::Opaque)
                    })
            }
            Term::Match(m) => {
                let origin = term(&m.scrutinee, env, summaries, returns);
                m.arms.iter().fold(Origin::Bottom, |result, arm| {
                    let mut scoped = env.clone();
                    match &arm.pattern {
                        neco_rs_parser::Pattern::Bind(name) => {
                            scoped.insert(name.clone(), origin.clone());
                        }
                        neco_rs_parser::Pattern::Wildcard => (),
                        _ => return Origin::Opaque,
                    }
                    result.merge(term(&arm.result, &scoped, summaries, returns))
                })
            }
            _ => Origin::Opaque,
        }
    }
    fn branch(
        b: &neco_rs_parser::IfStatement,
        env: &BTreeMap<String, Origin>,
        summaries: &HashMap<String, Origin>,
        returns: &mut Origin,
    ) -> Origin {
        let yes = block(&b.then_block, env, summaries, returns);
        let no = match &b.else_branch {
            Some(ElseBranch::Block(b)) => block(b, env, summaries, returns),
            Some(ElseBranch::If(b)) => branch(b, env, summaries, returns),
            None => Origin::Opaque,
        };
        yes.merge(no)
    }
    fn block(
        b: &Block,
        env: &BTreeMap<String, Origin>,
        summaries: &HashMap<String, Origin>,
        returns: &mut Origin,
    ) -> Origin {
        let mut env = env.clone();
        let has_return = b.contains_return();
        for statement in &b.statements {
            if let Statement::Return(value) = statement {
                let value = term(value, &env, summaries, returns);
                *returns = returns.clone().merge(value);
                return Origin::Bottom;
            }
            if has_return
                && let Statement::If(branch_) = statement
                && branch(branch_, &env, summaries, returns) == Origin::Bottom
            {
                return Origin::Bottom;
            }
            if has_return
                && let Statement::Expression(value) = statement
                && term(value, &env, summaries, returns) == Origin::Bottom
            {
                return Origin::Bottom;
            }
            if let Statement::Let(binding) = statement {
                let origin = term(&binding.value, &env, summaries, returns);
                fn bind(p: &BindingPattern, origin: Origin, env: &mut BTreeMap<String, Origin>) {
                    match p {
                        BindingPattern::Name(n) => {
                            env.insert(n.clone(), origin);
                        }
                        BindingPattern::Wildcard => (),
                        BindingPattern::Tuple(fields) => {
                            for (i, f) in fields.iter().enumerate() {
                                bind(f, origin.clone().project(&Field::Index(i)), env);
                            }
                        }
                        BindingPattern::Struct { fields, .. } => {
                            for (n, f) in fields {
                                bind(f, origin.clone().project(&Field::Name(n.clone())), env);
                            }
                        }
                    }
                }
                bind(&binding.binder, origin, &mut env);
            }
        }
        b.tail
            .as_deref()
            .map(|t| term(t, &env, summaries, returns))
            .unwrap_or(Origin::Opaque)
    }
    let mut summaries: HashMap<_, _> = functions
        .keys()
        .map(|n| (n.clone(), Origin::Bottom))
        .collect();
    for name in aliases.keys().map(String::as_str).chain([
        "rc_new",
        "rc_read",
        "rc_read_shared",
        "rc_share",
    ]) {
        if functions.contains_key(name) {
            continue;
        }
        let builtin = aliases.get(name).map(String::as_str).unwrap_or(name);
        let index = usize::from(!builtin.starts_with("rc_read:"));
        let input = Origin::parameter(index);
        let origin = match builtin {
            "rc_new" => Origin::Rc(Box::new(input)),
            "rc_share" => Origin::Tuple(vec![input.clone(), input]),
            _ if matches!(builtin, "rc_read" | "rc_read_shared")
                || builtin.starts_with("rc_read:") =>
            {
                Origin::Tuple(vec![
                    input,
                    Origin::Projected(BTreeSet::from([(index, vec![Field::RcPayload])])),
                ])
            }
            _ => continue,
        };
        summaries.insert(name.to_owned(), origin);
    }
    loop {
        let mut changed = false;
        for (name, function) in functions {
            let mut env: BTreeMap<_, _> = functions
                .iter()
                .filter(|(_, f)| f.parameters.is_empty())
                .map(|(name, f)| {
                    (
                        name.clone(),
                        source_parameter(&f.result_ty, 0, structs).captured_schema(name),
                    )
                })
                .collect();
            for (name, value) in fixed {
                if !functions.contains_key(name) {
                    env.insert(name.clone(), Origin::Fixed(value.clone()));
                }
            }
            env.extend(
                function
                    .parameters
                    .iter()
                    .enumerate()
                    .map(|(i, p)| (p.name.clone(), source_parameter(&p.ty, i, structs))),
            );
            let mut returned = Origin::Bottom;
            let normal = block(&function.body, &env, &summaries, &mut returned);
            let result =
                summaries[name]
                    .clone()
                    .merge(normal.merge(returned).constrain(&source_parameter(
                        &function.result_ty,
                        0,
                        structs,
                    )));
            if result != summaries[name] {
                summaries.insert(name.clone(), result);
                changed = true;
            }
        }
        if !changed {
            return summaries;
        }
    }
}

/// Immutable whole-return evidence, built after source name normalization.
/// Source indices include frontend parameters; checked children omit them.
#[derive(Default)]
pub(super) struct ReturnGraph {
    pub(super) source: HashMap<String, Origin>,
    pub(super) checked: HashMap<super::symbol::DeclarationIdentity, Origin>,
}
impl ReturnGraph {
    /// Read a declaration's normal-result proof in a type position. This is
    /// substitution of a proved parameter projection, never execution of the
    /// function body or evaluation of scalar arguments. Names have already been
    /// resolved by the source declaration collector.
    pub(super) fn annotation(
        &self,
        term: &Term,
        functions: &HashMap<String, super::declarations::StatementFunction>,
        scope: &HashMap<String, super::source_types::SourceType>,
        aliases: &HashMap<String, String>,
        copy: &dyn Fn(&super::source_types::SourceType) -> bool,
    ) -> Term {
        let recur = |t: &Term| self.annotation(t, functions, scope, aliases, copy);
        match super::ungroup(term) {
            Term::Application { callee, arguments } => {
                if let Term::Path(path) = super::ungroup(callee)
                    && let Some(parts) = super::simple_path_segments(path)
                {
                    let name = parts.join("::");
                    if let Some(function) = functions.get(&name)
                        && function.effect.is_none()
                        && function.parameters.len() == arguments.len()
                        && super::source_types::parse_type(&function.result_ty, aliases).ok()
                            == Some(super::source_types::SourceType::Type)
                        && arguments.iter().zip(&function.parameters).all(
                            |(argument, parameter)| {
                                let Term::Path(argument) = super::ungroup(argument) else {
                                    return false;
                                };
                                argument.segments.len() == 1
                                    && scope.get(&argument.segments[0].lexeme).is_some_and(
                                        |actual| {
                                            copy(actual)
                                                && super::source_types::parse_type(
                                                    &parameter.ty,
                                                    aliases,
                                                )
                                                .ok()
                                                .as_ref()
                                                    == Some(actual)
                                        },
                                    )
                            },
                        )
                        && let Some(origin) = self.source.get(&name)
                    {
                        let place = match origin {
                            Origin::Projected(places) if places.len() == 1 => {
                                places.iter().next().cloned()
                            }
                            Origin::Parameters(indices) if indices.len() == 1 => {
                                Some((*indices.iter().next().unwrap(), vec![]))
                            }
                            _ => None,
                        };
                        if let Some((index, fields)) = place
                            && let Some(argument) = arguments.get(index)
                            && matches!(
                                super::ungroup(argument),
                                Term::Path(_) | Term::FieldAccess { .. }
                            )
                        {
                            let mut value = argument.clone();
                            for field in fields {
                                let Field::Name(field) = field else {
                                    return term.clone();
                                };
                                value = Term::FieldAccess {
                                    receiver: Box::new(value),
                                    field,
                                };
                            }
                            return value;
                        }
                    }
                }
                Term::Application {
                    callee: callee.clone(),
                    arguments: arguments.iter().map(recur).collect(),
                }
            }
            Term::Tuple(fields) => Term::Tuple(fields.iter().map(recur).collect()),
            _ => term.clone(),
        }
    }
    pub(super) fn new(
        functions: &HashMap<String, super::declarations::StatementFunction>,
        identities: &HashMap<String, super::symbol::DeclarationIdentity>,
        structs: &HashMap<String, super::declarations::StructSignature>,
        fixed: &BTreeMap<String, super::source_types::ConcreteType>,
        aliases: &HashMap<String, String>,
    ) -> Self {
        let mut source = solve_source(functions, structs, fixed, aliases);
        source.retain(|name, _| functions.contains_key(name));
        let checked = source
            .iter()
            .filter_map(|(name, origin)| {
                let positions: Vec<_> = functions[name]
                    .parameters
                    .iter()
                    .enumerate()
                    .filter(|(_, p)| !super::source_syntax::is_frontend_type_parameter(&p.ty))
                    .map(|(i, _)| i)
                    .collect();
                let mapped = origin.substitute(|i| {
                    positions
                        .iter()
                        .position(|source| *source == i)
                        .map(|i| {
                            source_parameter(
                                &functions[name].parameters[positions[i]].ty,
                                i,
                                structs,
                            )
                        })
                        .unwrap_or(Origin::Opaque)
                });
                identities.get(name).map(|id| (id.clone(), mapped))
            })
            .collect();
        Self { source, checked }
    }
}
