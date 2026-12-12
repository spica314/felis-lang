//! Pre-evaluation ownership checking, across every function of an owned unit.
use super::checked_source::{CheckedBody, CheckedNodeKind, SourceCall};
use super::source_types::{SourceType as Ty, TypeConstructor};
use super::{
    scalar::{ScalarPrimitive, ScalarType, scalar_primitive},
    source_context::SourceContext,
};
use crate::{Error, Result};
use neco_rs_parser::{BindingPattern, Block, ElseBranch, Pattern, Statement, Term};
use std::collections::{BTreeMap, HashMap, HashSet};
mod arguments;
mod calls;
mod effects;
mod expressions;
mod frontend_values;
mod patterns;
pub(super) mod type_display;
mod types;
mod witness;
use super::frontend_value::FrontendValue;
use std::cell::{Cell, RefCell};
use witness::{EventKind, Trace};
#[derive(Clone)]
struct Binding {
    id: usize,
    trace: usize,
    ty: Ty,
    definition: String,
    moved: Option<String>,
    frontend: FrontendValue,
}
type Env = BTreeMap<String, Binding>;
struct Loop {
    span: Option<neco_rs_parser::Span>,
    outer: Env,
    parameters: Vec<Ty>,
    breaks: Vec<Ty>,
}
struct Checker<'a> {
    trace: RefCell<Trace>,
    next_binding: Cell<usize>,
    span: Cell<Option<neco_rs_parser::Span>>,
    frame: Cell<Option<usize>>,
    bind_kind: Cell<EventKind>,
    binding_parent: Cell<Option<usize>>,
    state: &'a SourceContext<'a>,
    function: String,
    position: usize,
    location: Option<(usize, usize)>,
    loops: Vec<Loop>,
    return_type: Option<Ty>,
    has_return: bool,
    return_operand: bool,
    io: bool,
    ptx: bool,
    scalar_parameters: HashSet<String>,
    array_copy_parameters: std::cell::RefCell<HashSet<String>>,
    kind_parameters: HashMap<String, super::source_types::FrontendKind>,
    guarding: bool,
    scan_guard_calls: bool,
    checked: Option<CheckedBody>,
}
fn err(m: impl Into<String>) -> Error {
    Error::Unsupported(format!("ownership: {}", m.into()))
}
fn name(t: &Term) -> Option<String> {
    let Term::Path(p) = super::ungroup(t) else {
        return None;
    };
    Some(
        p.segments
            .iter()
            .map(|s| s.lexeme.as_str())
            .collect::<Vec<_>>()
            .join("::"),
    )
}
fn scalar(n: &str) -> Ty {
    Ty::Scalar(n.into())
}
fn scalar_ty(t: ScalarType) -> Ty {
    scalar(match t {
        ScalarType::I32 => "i32",
        ScalarType::I64 => "i64",
        ScalarType::U32 => "u32",
        ScalarType::U64 => "u64",
        ScalarType::F32 => "f32",
        ScalarType::U8 => "u8",
    })
}
impl Checker<'_> {
    fn diagnostic(
        &self,
        code: &'static str,
        message: String,
        span: Option<neco_rs_parser::Span>,
    ) -> crate::diagnostic::Diagnostic {
        let mut diagnostic = crate::diagnostic::Diagnostic::new(
            code,
            message,
            self.state
                .provenance
                .map(|p| p.map.clone())
                .unwrap_or_default(),
        );
        diagnostic.primary = self.diagnostic_label(span, "here");
        diagnostic
    }
    fn diagnostic_label(
        &self,
        span: Option<neco_rs_parser::Span>,
        message: &str,
    ) -> Option<crate::diagnostic::Label> {
        self.diagnostic_label_in(&self.function, span, message)
    }
    fn diagnostic_label_in(
        &self,
        function: &str,
        span: Option<neco_rs_parser::Span>,
        message: &str,
    ) -> Option<crate::diagnostic::Label> {
        let provenance = self.state.provenance?;
        let identity = provenance.identities.get(function)?;
        let file = provenance.files.get(identity)?;
        Some(crate::diagnostic::Label {
            span: provenance.map.parser_span(*file, span?).ok()?,
            message: message.into(),
        })
    }
    fn with_expected_label(
        &self,
        mut error: Error,
        function: &str,
        span: Option<neco_rs_parser::Span>,
    ) -> Error {
        if let Error::Diagnostic(diagnostic) = &mut error
            && let Some(label) =
                self.diagnostic_label_in(function, span, "expected type declared here")
        {
            diagnostic.related.push(label);
        }
        error
    }
    fn expect_at(
        &self,
        actual: &Ty,
        expected: &Ty,
        span: Option<neco_rs_parser::Span>,
    ) -> Result<()> {
        let saved = self.span.replace(span);
        let result = self.expect(actual, expected);
        self.span.set(saved);
        result
    }
    fn member(&self, ty: &str, member: &str) -> Result<()> {
        if let Some(members) = self.state.members {
            members.check(&self.function, ty, member)?;
        }
        Ok(())
    }
    fn site(&self) -> String {
        match self.location {
            Some((r, c)) => format!("{}:{r}:{c}", self.function),
            None => format!("{} parameter/declaration {}", self.function, self.position),
        }
    }
    fn numeric(&self, t: &Term, n: &str) -> Result<Ty> {
        super::numeric_literals::literal(t, n)?;
        Ok(scalar(n))
    }
    fn nonnegative(&self, t: &Term) -> Result<()> {
        if matches!(super::numeric_literals::literal(t, "i32"), Ok(crate::core_ir::Constant::I32(n)) if n < 0)
        {
            Err(err("negative static length"))
        } else {
            Ok(())
        }
    }
    fn length(&self, t: &Term) -> Result<i32> {
        match super::numeric_literals::literal(t, "i32")? {
            crate::core_ir::Constant::I32(n) if n >= 0 => Ok(n),
            _ => Err(err("fixed length must be a nonnegative i32 constant")),
        }
    }
    fn io_result(&self, value: Ty) -> Result<Ty> {
        self.state
            .traits
            .ok_or_else(|| err("IO requires nominal Result registry"))?
            .1
            .io_result(value)
    }
    fn linear(&self, t: &Ty) -> bool {
        if let Some((traits, types)) = self.state.traits {
            let mut parameters: HashSet<_> = self.kind_parameters.keys().cloned().collect();
            parameters.extend(self.scalar_parameters.iter().cloned());
            if let Ok(t) = types.resolve_checked(t, &parameters) {
                let copy = traits.copy_parameters(&self.function);
                return !types.is_copy_with_obligations(
                    &t,
                    &copy,
                    &traits.copy_obligations(&self.function, types),
                );
            }
        }
        // Minimal contexts used by isolated tests have no nominal registry.
        let types = super::source_types::TypeDeclarations::default();
        types
            .resolve_checked(t, &self.scalar_parameters)
            .map_or(true, |t| !types.is_copy(&t, &self.scalar_parameters))
    }
    fn expect(&self, a: &Ty, b: &Ty) -> Result<()> {
        let normalized = self.state.traits.map(|(_, types)| {
            let bound = self.kind_parameters.keys().cloned().collect();
            (
                types.normalize_kinds_with(a, &bound, &self.kind_parameters),
                types.normalize_kinds_with(b, &bound, &self.kind_parameters),
            )
        });
        let (a, b) = normalized.as_ref().map(|(a, b)| (a, b)).unwrap_or((a, b));
        if a == b || *a == Ty::Never {
            Ok(())
        } else {
            let expected = type_display::render(b);
            let actual = type_display::render(a);
            let mut diagnostic = self.diagnostic(
                "ETYPE001",
                format!("type mismatch: expected {expected}, got {actual}"),
                self.span.get(),
            );
            diagnostic.expected = Some(expected);
            diagnostic.actual = Some(actual);
            Err(Error::Diagnostic(Box::new(diagnostic)))
        }
    }
    fn array_generic_names(&self, t: &Ty) -> Vec<String> {
        if self.linear(t) {
            return vec![];
        }
        match t {
            Ty::Named(n, args) if args.is_empty() && self.scalar_parameters.contains(n) => {
                vec![n.clone()]
            }
            Ty::Named(_, args) | Ty::Tuple(args) => args
                .iter()
                .flat_map(|t| self.array_generic_names(t))
                .collect(),
            _ => vec![],
        }
    }
    fn require_array_copy(&self, t: &Ty) {
        self.array_copy_parameters
            .borrow_mut()
            .extend(self.array_generic_names(t));
    }
    fn discard(&self, t: &Ty, span: Option<neco_rs_parser::Span>) -> Result<()> {
        self.require_array_copy(t);
        if self.linear(t) {
            Err(Error::Diagnostic(Box::new(self.diagnostic(
                "EOWN005",
                format!(
                    "ownership: unconsumed owned value {} discarded",
                    type_display::render(t)
                ),
                span,
            ))))
        } else {
            Ok(())
        }
    }
    fn consume(&self, n: &str, env: &mut Env) -> Result<Ty> {
        let b = env
            .get_mut(n)
            .ok_or_else(|| err(format!("unknown value `{n}`")))?;
        if self.linear(&b.ty) {
            if let Some(m) = &b.moved {
                return Err(self.explain(
                    "EOWN001",
                    format!(
                        "`{n}` defined at {}, first moved at {m}, reused at {}",
                        b.definition,
                        self.site()
                    ),
                    n,
                    b,
                    "reuse",
                    self.span.get(),
                ));
            }
            if self.loops.iter().any(|l| {
                l.outer
                    .get(n)
                    .is_some_and(|old| old.moved.is_none() && old.id == b.id)
            }) {
                let header = self
                    .loops
                    .iter()
                    .find(|l| l.outer.get(n).is_some_and(|old| old.id == b.id))
                    .and_then(|l| l.span);
                return Err(self.loop_capture(
                    format!("loop captures linear `{n}`; use a state parameter"),
                    n,
                    b,
                    header,
                ));
            }
            b.moved = Some(self.site());
            b.trace = self.trace.borrow_mut().event(
                b.id,
                EventKind::Move,
                self.span.get(),
                Some(b.trace),
                self.frame.get(),
            );
        }
        if !self.array_generic_names(&b.ty).is_empty() {
            if b.moved.is_some()
                || self.loops.iter().any(|l| {
                    l.outer
                        .get(n)
                        .is_some_and(|old| old.moved.is_none() && old.id == b.id)
                })
            {
                self.require_array_copy(&b.ty);
            }
            b.moved = Some(self.site());
        }
        Ok(b.ty.clone())
    }
    fn bind(&self, p: &BindingPattern, t: Ty, env: &mut Env) -> Result<()> {
        match (p, t) {
            // BindingPattern has no per-subpattern source span. In particular,
            // a tuple wildcard must not be labeled as another sibling binder.
            (BindingPattern::Wildcard, t) => self.discard(&t, None),
            (BindingPattern::Struct { name, fields }, Ty::Named(n, args))
                if *name == n && args.is_empty() =>
            {
                let signature = self
                    .state
                    .structs
                    .get(&n)
                    .ok_or_else(|| err("unknown struct pattern"))?;
                if fields.len() != signature.fields.len() {
                    return Err(err("struct pattern must decompose every field"));
                }
                let mut names = HashSet::new();
                let mut patterns = Vec::new();
                let mut types = Vec::new();
                for (name, pattern) in fields {
                    self.member(&n, name)?;
                    if !names.insert(name) {
                        return Err(err("duplicate struct pattern field"));
                    }
                    let field = signature
                        .fields
                        .iter()
                        .find(|f| f.name == *name)
                        .ok_or_else(|| err("unknown struct pattern field"))?;
                    patterns.push(pattern.clone());
                    types.push(self.ty(&field.ty)?);
                }
                self.bind(&BindingPattern::Tuple(patterns), Ty::Tuple(types), env)
            }

            (BindingPattern::Name(n), t) => {
                if let Some(old) = env.get(n)
                    && old.moved.is_none()
                {
                    self.require_array_copy(&old.ty);
                }
                if let Some(b) = env.get(n)
                    && b.moved.is_none()
                    && self.linear(&b.ty)
                {
                    return Err(self.explain(
                        "EOWN002",
                        format!("shadowing unconsumed `{n}`"),
                        n,
                        b,
                        "rebind while live",
                        self.span.get(),
                    ));
                }
                let id = self.next_binding.get();
                self.next_binding.set(id + 1);
                let previous = env.get(n).map(|b| b.trace);
                let parent = self.binding_parent.get().or(previous);
                let kind = if self.bind_kind.get() == EventKind::StateTransfer {
                    EventKind::StateTransfer
                } else if previous.is_some() {
                    EventKind::Rebind
                } else {
                    self.bind_kind.get()
                };
                let trace = self.trace.borrow_mut().event(
                    id,
                    kind,
                    self.span.get(),
                    parent,
                    self.frame.get(),
                );
                env.insert(
                    n.clone(),
                    Binding {
                        id,
                        trace,
                        ty: t,
                        definition: self.site(),
                        moved: None,
                        frontend: FrontendValue::Unknown,
                    },
                );
                Ok(())
            }
            (BindingPattern::Tuple(ps), Ty::Tuple(ts)) if ps.len() == ts.len() => {
                let mut seen = HashSet::new();
                fn names(p: &BindingPattern, s: &mut HashSet<String>) -> Result<()> {
                    match p {
                        BindingPattern::Name(n) if !s.insert(n.clone()) => {
                            Err(err("duplicate tuple binding"))
                        }
                        BindingPattern::Struct { fields, .. } => {
                            for (_, p) in fields {
                                names(p, s)?
                            }
                            Ok(())
                        }
                        BindingPattern::Tuple(ps) => {
                            for p in ps {
                                names(p, s)?
                            }
                            Ok(())
                        }
                        _ => Ok(()),
                    }
                }
                names(p, &mut seen)?;
                for (p, t) in ps.iter().zip(ts) {
                    self.bind(p, t, env)?
                }
                Ok(())
            }
            _ => Err(err("tuple binding shape mismatch")),
        }
    }
    fn no_live(&self, env: &Env, except: &Env) -> Result<()> {
        for (n, b) in env {
            if b.moved.is_none() && !except.get(n).is_some_and(|old| old.id == b.id) {
                self.require_array_copy(&b.ty);
            }
            if b.moved.is_none()
                && self.linear(&b.ty)
                && !except.get(n).is_some_and(|old| old.id == b.id)
            {
                return Err(self.explain(
                    "EOWN002",
                    format!("`{n}` is unconsumed at exit"),
                    n,
                    b,
                    "exit: live owner must be consumed or transferred",
                    self.span.get(),
                ));
            }
        }
        Ok(())
    }
    fn merge(&self, env: &mut Env, a: &Env, b: &Env) -> Result<()> {
        for (n, v) in env {
            if !self.array_generic_names(&v.ty).is_empty() {
                if a[n].moved.is_some() != b[n].moved.is_some() {
                    self.require_array_copy(&v.ty);
                }
                v.moved = a[n].moved.clone().or_else(|| b[n].moved.clone());
            }
            if self.linear(&v.ty) {
                if a[n].moved.is_some() != b[n].moved.is_some() {
                    return Err(self.branch_mismatch(n, v, &a[n], &b[n]));
                }
                v.moved = a[n].moved.clone();
                v.trace = a[n].trace;
            }
        }
        Ok(())
    }
}
pub fn substitute(t: &Ty, s: &HashMap<String, Ty>) -> Ty {
    match t {
        Ty::Named(n, a) if a.is_empty() => s.get(n).cloned().unwrap_or_else(|| t.clone()),
        Ty::Named(n, a) => {
            let arguments = a.iter().map(|t| substitute(t, s)).collect::<Vec<_>>();
            match s.get(n) {
                Some(Ty::Constructor(identity)) => Ty::Named(identity.name().into(), arguments),
                Some(Ty::Named(constructor, empty)) if empty.is_empty() => {
                    Ty::Named(constructor.clone(), arguments)
                }
                _ => Ty::Named(n.clone(), arguments),
            }
        }
        Ty::Tuple(ts) => Ty::Tuple(ts.iter().map(|t| substitute(t, s)).collect()),
        Ty::Array(e, n) => Ty::Array(Box::new(substitute(e, s)), *n),
        _ => t.clone(),
    }
}
pub(super) type ArrayOperationRequirements =
    std::collections::BTreeMap<String, std::collections::BTreeMap<String, u8>>;
// Operation requirements form a finite bitset per declaration type parameter.
const COPY_ELEMENT: u8 = 1;
const RC_ELEMENT: u8 = 2;
#[cfg(test)]
pub(super) fn check(state: &SourceContext<'_>) -> Result<()> {
    check_with_array_constraints(state).map(|_| ())
}
pub(super) fn check_with_array_constraints(
    state: &SourceContext<'_>,
) -> Result<ArrayOperationRequirements> {
    fn contains_view(t: &Term, state: &SourceContext<'_>) -> bool {
        match super::ungroup(t) {
            Term::Path(_) => name(t).is_some_and(|n| {
                matches!(state.resolve_builtin_alias(&n), "DeviceView" | "SharedView")
            }),
            Term::Application { callee, arguments } => {
                contains_view(callee, state) || arguments.iter().any(|t| contains_view(t, state))
            }
            Term::Tuple(ts) => ts.iter().any(|t| contains_view(t, state)),
            _ => false,
        }
    }
    if state
        .structs
        .values()
        .any(|s| s.fields.iter().any(|f| contains_view(&f.ty, state)))
        || state.constructors.values().any(|c| {
            matches!(
                c.type_name.as_str(),
                "DeviceView" | "SharedView" | "ArrayVLPTX"
            ) || c.parameters.iter().any(|p| contains_view(&p.ty, state))
        })
    {
        return Err(err(
            "DeviceView cannot be constructed or stored in user aggregates",
        ));
    }

    let mut fs = state.statement_functions.iter().collect::<Vec<_>>();
    fs.sort_by_key(|(n, _)| *n);
    let mut bodies = std::collections::BTreeMap::new();
    for (n, f) in fs {
        if state
            .traits
            .is_some_and(|(traits, _)| traits.abstract_methods.contains_key(n))
        {
            continue;
        }
        let body = check_function(state, n, f, true, true)
            .map_err(|error| super::models::locate_member_error(error, state, n, &f.body))?;
        bodies.insert(n.clone(), body.unwrap());
    }
    array_operation_constraints(state, &bodies)
}

/// Infer operation-specific element requirements from checked types and resolved
/// calls, including unused functions and unselected branches. Propagation is a
/// finite monotone fixed point over declaration parameters, not body expansion.
fn array_operation_constraints(
    state: &SourceContext<'_>,
    bodies: &std::collections::BTreeMap<String, CheckedBody>,
) -> Result<ArrayOperationRequirements> {
    use std::collections::BTreeMap;
    let mut parameters = BTreeMap::new();
    for (name, f) in state.statement_functions {
        let names = f
            .parameters
            .iter()
            .filter_map(|p| {
                matches!(
                    super::source_types::parse_type(&p.ty, state.builtin_aliases).ok(),
                    Some(Ty::Type | Ty::Kind(_))
                )
                .then_some(p.name.clone())
            })
            .collect::<Vec<_>>();
        parameters.insert(name.clone(), names);
    }
    let mut requirements: BTreeMap<String, BTreeMap<String, u8>> = bodies
        .keys()
        .map(|n| (n.clone(), BTreeMap::new()))
        .collect();
    fn apply(
        t: &Ty,
        flags: u8,
        parameters: &[String],
        requirements: &mut BTreeMap<String, u8>,
    ) -> Result<()> {
        if let Ty::Named(n, args) = t
            && args.is_empty()
            && parameters.contains(n)
        {
            *requirements.entry(n.clone()).or_default() |= flags;
            return Ok(());
        }
        let rc = matches!(t,Ty::Named(n,args) if n=="Rc" && args.len()==1);
        if flags & COPY_ELEMENT != 0 && rc {
            return Err(err(
                "Rc arrays require array_share_get/array_share_clone (including generic wrappers)",
            ));
        }
        if flags & RC_ELEMENT != 0 && !rc {
            return Err(err(
                "array sharing requires Rc elements (including generic wrappers)",
            ));
        }
        Ok(())
    }
    for (name, body) in bodies {
        for parameter in &body.array_copy_parameters {
            *requirements
                .get_mut(name)
                .unwrap()
                .entry(parameter.clone())
                .or_default() |= COPY_ELEMENT;
        }
        for node in &body.nodes {
            let flags = match &node.call {
                Some(SourceCall::Builtin(n))
                    if matches!(n.as_str(), "array_get" | "array_clone") =>
                {
                    COPY_ELEMENT
                }
                Some(SourceCall::Builtin(n))
                    if matches!(n.as_str(), "array_share_get" | "array_share_clone") =>
                {
                    RC_ELEMENT
                }
                _ => continue,
            };
            let owner = node.children.first().and_then(|id| body.nodes.get(id.0));
            if let Some(super::checked_source::CheckedNode {
                ty: Ty::Array(element, _),
                ..
            }) = owner
            {
                apply(
                    element,
                    flags,
                    &parameters[name],
                    requirements.get_mut(name).unwrap(),
                )?;
            }
        }
    }
    loop {
        let before = requirements.clone();
        for (name, body) in bodies {
            for node in &body.nodes {
                let Some(SourceCall::Function(callee)) = &node.call else {
                    continue;
                };
                let Some(callee_requirements) = before.get(callee) else {
                    continue;
                };
                for (parameter, argument) in parameters[callee].iter().zip(&node.type_arguments) {
                    if let Some(flags) = callee_requirements.get(parameter) {
                        apply(
                            argument,
                            *flags,
                            &parameters[name],
                            requirements.get_mut(name).unwrap(),
                        )?;
                    }
                }
            }
        }
        if requirements == before {
            break;
        }
    }
    Ok(requirements)
}

fn check_function(
    state: &SourceContext<'_>,
    n: &str,
    f: &super::declarations::StatementFunction,
    recording: bool,
    scan_guard_calls: bool,
) -> Result<Option<CheckedBody>> {
    let mut c = Checker {
        trace: RefCell::new(Trace::default()),
        next_binding: Cell::new(0),
        span: Cell::new(None),
        frame: Cell::new(None),
        bind_kind: Cell::new(EventKind::Definition),
        binding_parent: Cell::new(None),
        state,
        function: n.into(),
        position: 0,
        location: None,
        loops: vec![],
        return_type: None,
        has_return: false,
        return_operand: false,
        io: f.effect.as_deref() == Some("IO"),
        ptx: f.effect.as_deref() == Some("PTX"),
        scalar_parameters: HashSet::new(),
        array_copy_parameters: Default::default(),
        kind_parameters: HashMap::new(),
        guarding: false,
        scan_guard_calls,
        checked: recording.then(CheckedBody::default),
    };
    for p in &f.parameters {
        match c.parse_annotation(&p.ty)? {
            Ty::Type => {
                c.kind_parameters.insert(
                    p.name.clone(),
                    super::source_types::FrontendKind::Universe(0),
                );
            }
            Ty::Kind(arity) => {
                c.kind_parameters.insert(p.name.clone(), arity);
            }
            _ => (),
        }
    }
    c.scalar_parameters = c.signature_constraints(n, f)?;
    let dependencies = c.dependent_signature(n, f)?;
    for (key, _, _) in &dependencies {
        c.kind_parameters
            .insert(key.clone(), super::source_types::FrontendKind::Universe(0));
    }
    let mut parameters = f
        .parameters
        .iter()
        .filter(|p| {
            c.ty(&p.ty)
                .is_ok_and(|t| matches!(t, Ty::Type | Ty::Kind(_)))
        })
        .map(|p| p.name.clone())
        .collect::<HashSet<_>>();
    parameters.extend(dependencies.iter().map(|(key, _, _)| key.clone()));
    for t in f
        .parameters
        .iter()
        .map(|p| &p.ty)
        .chain(std::iter::once(&f.result_ty))
    {
        let ty = c.annotation_ty(t)?;
        if c.ptx && ty == Ty::Never {
            return Err(err(
                "explicit never function parameters/results are not supported in PTX",
            ));
        }
        c.valid_type_at(&ty, &parameters, Some(t))?;
    }
    let mut env = Env::new();
    let mut input_index = 0;
    for p in &f.parameters {
        let ty = c.ty(&p.ty)?;
        c.span.set(p.span);
        c.bind_kind.set(EventKind::Parameter);
        c.bind(&BindingPattern::Name(p.name.clone()), ty.clone(), &mut env)?;
        c.bind_kind.set(EventKind::Definition);
        if matches!(ty, Ty::Type | Ty::Kind(_)) {
            c.bind_frontend_value(
                &BindingPattern::Name(p.name.clone()),
                FrontendValue::Type(Ty::Named(p.name.clone(), vec![])),
                &mut env,
            );
        } else {
            if let Some(value) = state
                .frontend_snapshot
                .and_then(|s| s.get(&format!("$input:{input_index}")))
            {
                let value = c.constrain_frontend(value.clone(), &ty, &mut HashSet::new());
                c.bind_frontend_value(&BindingPattern::Name(p.name.clone()), value, &mut env);
            }
            input_index += 1;
        }
    }
    for (key, index, fields) in &dependencies {
        Checker::set_frontend_projection(
            &mut env.get_mut(&f.parameters[*index].name).unwrap().frontend,
            fields,
            Ty::Named(key.clone(), vec![]),
        );
    }
    c.return_type = Some(c.ty(&f.result_ty)?);
    c.has_return = f.body.contains_return();
    let t = c.block(&f.body, &mut env)?;
    c.expect_at(
        &t,
        &c.ty(&f.result_ty)?,
        f.body.tail.as_deref().and_then(Term::source_span),
    )
    .map_err(|e| c.with_expected_label(e, n, f.result_ty.source_span()))?;
    if t != Ty::Never {
        c.span.set(f.body.span.map(|s| neco_rs_parser::Span {
            start: s.end,
            end: s.end,
        }));
        c.no_live(&env, &Env::new())?
    }
    if let Some(body) = &mut c.checked {
        body.array_copy_parameters = c.array_copy_parameters.into_inner();
    }
    Ok(c.checked)
}
pub(super) fn checked_body(state: &SourceContext<'_>, name: &str) -> Result<CheckedBody> {
    let function = state
        .statement_functions
        .get(name)
        .ok_or_else(|| err("unknown checked function"))?;
    Ok(check_function(state, name, function, true, true)?.unwrap())
}

/// Validate concrete type arguments using the same contracts as source calls.
/// No runtime value, operation, heap layout or descriptor is constructed.
pub(super) fn check_specialization(
    state: &SourceContext<'_>,
    name: &str,
    arguments: &[Ty],
    array_operations: &ArrayOperationRequirements,
) -> Result<()> {
    let function = state
        .statement_functions
        .get(name)
        .ok_or_else(|| err("unknown specialized function"))?;
    let mut c = Checker {
        trace: RefCell::new(Trace::default()),
        next_binding: Cell::new(0),
        span: Cell::new(None),
        frame: Cell::new(None),
        bind_kind: Cell::new(EventKind::Definition),
        binding_parent: Cell::new(None),
        state,
        function: name.into(),
        position: 0,
        location: None,
        loops: vec![],
        return_type: None,
        has_return: false,
        return_operand: false,
        io: function.effect.as_deref() == Some("IO"),
        ptx: function.effect.as_deref() == Some("PTX"),
        scalar_parameters: HashSet::new(),
        array_copy_parameters: Default::default(),
        kind_parameters: HashMap::new(),
        guarding: false,
        scan_guard_calls: true,
        checked: None,
    };
    for p in &function.parameters {
        match super::source_types::parse_type(&p.ty, state.builtin_aliases)? {
            Ty::Type => {
                c.kind_parameters.insert(
                    p.name.clone(),
                    super::source_types::FrontendKind::Universe(0),
                );
            }
            Ty::Kind(arity) => {
                c.kind_parameters.insert(p.name.clone(), arity);
            }
            _ => (),
        }
    }
    let mut arguments = arguments.iter();
    let mut substitutions = HashMap::new();
    for parameter in &function.parameters {
        if matches!(c.ty(&parameter.ty)?, Ty::Type | Ty::Kind(_)) {
            let argument = arguments
                .next()
                .ok_or_else(|| err("missing function type argument"))?;
            match (c.ty(&parameter.ty)?, argument) {
                (Ty::Kind(super::source_types::FrontendKind::Universe(expected)), value) => {
                    let actual = match value {
                        Ty::Type => 1,
                        Ty::Kind(super::source_types::FrontendKind::Universe(level)) => level
                            .checked_add(1)
                            .ok_or_else(|| err("Type universe successor overflow"))?,
                        _ => return Err(err("type argument universe mismatch")),
                    };
                    if expected != actual {
                        return Err(err("type argument universe mismatch"));
                    }
                }
                (Ty::Kind(kind), Ty::Constructor(identity))
                    if kind == c.constructor_kind(identity)? => {}
                (Ty::Kind(_), _) | (Ty::Type, Ty::Constructor(_)) => {
                    return Err(err("type constructor argument kind mismatch"));
                }
                _ => c.valid_type(argument, &HashSet::new())?,
            }
            substitutions.insert(parameter.name.clone(), argument.clone());
        }
    }
    for (key, _, _) in c.dependent_signature(name, function)? {
        let argument = arguments
            .next()
            .ok_or_else(|| err("missing dependent field type argument"))?;
        c.valid_type(argument, &HashSet::new())?;
        substitutions.insert(key, argument.clone());
    }
    if arguments.next().is_some() {
        return Err(err("extra function type argument"));
    }
    for parameter in c.signature_constraints(name, function)? {
        let ty = substitutions
            .get(&parameter)
            .ok_or_else(|| err("missing scalar element type argument"))?;
        if !matches!(ty, Ty::Scalar(n) if matches!(n.as_str(), "i32" | "i64" | "u32" | "u64" | "f32" | "u8"))
            && !matches!(ty, Ty::Named(n, args) if matches!(n.as_str(), "LeakBox" | "Rc") && args.len() == 1 && !c.ptx)
        {
            return Err(err("unsupported array element type argument"));
        }
    }
    if let Some(requirements) = array_operations.get(name) {
        for (parameter, flags) in requirements {
            let ty = substitutions
                .get(parameter)
                .ok_or_else(|| err("missing array operation type argument"))?;
            let rc = matches!(ty,Ty::Named(n,args) if n=="Rc" && args.len()==1);
            if flags & COPY_ELEMENT != 0 && rc {
                return Err(err(
                    "Rc arrays require array_share_get/array_share_clone (including generic wrappers)",
                ));
            }
            if flags & RC_ELEMENT != 0 && !rc {
                return Err(err(
                    "array sharing requires Rc elements (including generic wrappers)",
                ));
            }
        }
    }
    for ty in function
        .parameters
        .iter()
        .map(|p| &p.ty)
        .chain(std::iter::once(&function.result_ty))
    {
        c.valid_type(&substitute(&c.ty(ty)?, &substitutions), &HashSet::new())?;
    }
    Ok(())
}

/// Proof for the original ordered initializer, before local capture shadows.
/// Only frontend data is inspected; no statement, scalar or allocation is run.
pub(super) fn initializer_frontend(state: &SourceContext<'_>, name: &str) -> FrontendValue {
    Checker {
        trace: RefCell::new(Trace::default()),
        next_binding: Cell::new(0),
        span: Cell::new(None),
        frame: Cell::new(None),
        bind_kind: Cell::new(EventKind::Definition),
        binding_parent: Cell::new(None),
        state,
        function: name.to_owned(),
        position: 0,
        location: None,
        loops: vec![],
        return_type: None,
        has_return: false,
        return_operand: false,
        io: false,
        ptx: false,
        scalar_parameters: HashSet::new(),
        array_copy_parameters: Default::default(),
        kind_parameters: HashMap::new(),
        guarding: false,
        scan_guard_calls: true,
        checked: None,
    }
    .initializer_frontend(name)
}
