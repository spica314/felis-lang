//! Checked source to typed SSA. This frontend has no CPU slots or old IR values.
use super::ValidatedSource;
use super::checked_source::{
    CheckedFunction, CheckedNodeId as N, CheckedNodeKind, ResolvedCall, ResolvedPattern,
};
use super::source_types::{ConcreteType, ConcreteTypes, ResolvedSourceType, SourceSignature};
use super::symbol::DeclarationIdentity;
use crate::{Error, Result, core_ir as c};
use neco_rs_parser::{BindingPattern, Statement, Term};
use std::collections::{BTreeMap, BTreeSet, HashMap};

mod builtins;
mod calls;
mod loop_equations;
mod metadata_flow;
mod metadata_returns;
mod nodes;
mod patterns;
mod process_flow;
mod projected_metadata;
mod regular_returns;
mod shape_flow;
mod shape_graph;
mod shapes;
mod specialization;
mod storage_writers;
use super::return_provenance::StorageEvidence;
use patterns::product_pattern_slots;
use shapes::{SourceShape, join_metadata_shapes};

fn error(message: impl Into<String>) -> Error {
    Error::Unsupported(format!("source SSA: {}", message.into()))
}

// Source checking retains tuple field types even when an operand transfers
// control unconditionally. Such a product is never materialized: node_inner
// evaluates its prefix and stops at the transferring field. Do not invent a
// runtime layout for Never, including inside nested tuples. This is deliberately
// about products, not type arguments of containers that may have empty values.
fn nonreturning_product(ty: &ResolvedSourceType) -> bool {
    match ty {
        ResolvedSourceType::Never => true,
        ResolvedSourceType::Tuple(fields) => fields.iter().any(nonreturning_product),
        _ => false,
    }
}
fn concrete_nonreturning_product(ty: &ConcreteType) -> bool {
    match ty {
        ConcreteType::Never => true,
        ConcreteType::Tuple(fields) => fields.iter().any(concrete_nonreturning_product),
        _ => false,
    }
}
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum Purpose {
    Value,
    Statement,
    Entry,
}
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct Key {
    purpose: Purpose,
    declaration: DeclarationIdentity,
    arguments: Vec<ConcreteType>,
    context: BTreeMap<String, super::frontend_value::FrontendValue>,
    bindings: BTreeMap<String, String>,
}
#[derive(Default)]
struct ProcessFunctions {
    equations: process_flow::Equations,
    functions: HashMap<(Key, Vec<c::TypeId>), c::FunctionId>,
    pending: Vec<(Key, c::FunctionId)>,
    callbacks: HashMap<c::TypeId, c::PayloadFunctions>,
}
struct Prepared {
    source_context: usize,
    source_file: Option<c::SourceFileId>,
    storage_writers: Vec<bool>,
    capture_shapes: BTreeMap<String, SourceShape>,
    input_shapes: Vec<Option<SourceShape>>,
    key: Key,
    signature: SourceSignature,
    checked: CheckedFunction,
    types: Vec<Option<c::TypeId>>,
    nonreturning_nodes: std::collections::HashSet<N>,
    metadata_nodes: std::collections::HashSet<N>,
    calls: HashMap<N, Key>,
    callbacks: HashMap<N, c::PayloadFunctions>,
    captures: BTreeSet<String>,
    parameter_names: Vec<String>,
    type_parameter_names: Vec<String>,
    frontend_argument_positions: Vec<usize>,
    strict_result: bool,
    frontend_only: bool,
    runtime_metadata_parameters: bool,
    symbolic_never_inputs: bool,
    metadata_result_parameters: Option<super::return_provenance::Origin>,
    metadata_result_shape: Option<SourceShape>,
    dependent_inputs: Vec<DependentInput>,
}
#[derive(Clone)]
struct DependentInput {
    parameter: usize,
    fields: Vec<String>,
    expected: ConcreteType,
}
pub(crate) struct SsaPlan<'a, 'source> {
    source: &'a ValidatedSource<'source>,
    phase: crate::CompilationPhases,
    pub(crate) target: c::Target,
    root: Key,
    module: c::Module,
    prepared: Vec<Prepared>,
    functions: HashMap<Key, c::FunctionId>,
    nominals: HashMap<c::TypeId, super::source_types::NominalId>,
    process_imports: BTreeSet<String>,
    literal_captures: BTreeSet<String>,
    capture_map: HashMap<Key, Vec<String>>,
    metadata_results: HashMap<Key, ConcreteType>,
    metadata_imports: HashMap<String, ConcreteType>,
    import_types: HashMap<String, ConcreteType>,
    import_initializers: Vec<Key>,
}

pub(crate) struct SourceKernel {
    pub(crate) identity: DeclarationIdentity,
    pub binding: String,
    pub bytes: Vec<u8>,
    pub mma_block_x: Option<i32>,
}
pub(crate) struct SourceModule {
    pub kernels: Vec<SourceKernel>,
    pub module: c::Module,
    pub entry: c::FunctionId,
    pub data: c::StaticData,
}

impl SourceKernel {
    pub(crate) fn function_name(&self) -> &str {
        &self.identity.name
    }
}

// Logical frontend value handles survive CFG edges. Every live linear
// temporary, including an earlier argument/tuple element, is transferred.
// Only the mapping to SSA ValueIds changes on entering another block.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct RuntimeValueId(usize);

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
enum V {
    Runtime(RuntimeValueId),
    Metadata(usize),
    Evidence(usize),
    Deferred(usize),
    Aggregate(usize),
    Variant(usize),
}
impl V {
    fn runtime(self) -> Result<RuntimeValueId> {
        match self {
            V::Runtime(id) => Ok(id),
            _ => Err(error(
                "frontend value must be materialized before runtime use",
            )),
        }
    }
}
type Env = HashMap<String, V>;
struct GuardProjection {
    ty: c::TypeId,
    path: Vec<c::VariantProjection>,
    shape: Option<SourceShape>,
}
#[derive(Clone)]
struct State {
    values: Vec<c::Value>,
    live: BTreeSet<V>,
}
struct Join {
    shape: SourceShape,
    block: c::BlockId,
    carried: Vec<V>,
    result: V,
}
struct Loop {
    header: c::BlockId,
    carried: Vec<V>,
    join: Option<Join>,
    shapes: Vec<SourceShape>,
}
struct Emitter<'a> {
    active_origin: c::SourceOrigin,
    active_checked_node: Option<(usize, N)>,
    module: &'a mut c::Module,
    data: &'a mut c::StaticData,
    static_bindings: &'a HashMap<String, c::DataId>,
    kernel_data: &'a HashMap<DeclarationIdentity, (c::DataId, c::DataId, Option<i32>)>,
    function: c::FunctionId,
    prepared: &'a Prepared,
    functions: &'a HashMap<Key, c::FunctionId>,
    prepared_functions: &'a HashMap<Key, &'a Prepared>,
    process_functions: &'a mut ProcessFunctions,
    process_imports: &'a BTreeSet<String>,
    literal_captures: &'a BTreeSet<String>,
    captures: &'a HashMap<Key, Vec<String>>,
    declarations: &'a super::source_types::TypeDeclarations,
    nominals: &'a HashMap<c::TypeId, super::source_types::NominalId>,
    current: Option<c::BlockId>,
    next_value: usize,
    state: State,
    loops: Vec<Loop>,
    returns: Vec<Option<Join>>,
    metadata: Vec<ConcreteType>,
    evidence: Vec<super::return_provenance::Origin>,
    aggregates: Vec<(c::TypeId, Vec<V>)>,
    variants: Vec<(c::TypeId, usize, Vec<V>)>,
    runtime_shapes: HashMap<V, SourceShape>,
    storage_aliases: HashMap<V, usize>,
    storage_evidence: Vec<StorageEvidence<Box<SourceShape>>>,
    storage_roots: Vec<Option<BTreeSet<usize>>>,
    deferred: Vec<(&'a Prepared, N, Env)>,
    inline_stack: Vec<Key>,
    metadata_results: &'a HashMap<Key, ConcreteType>,
}
// Shared immutable declaration, capture, and storage evidence for one compilation.
struct EmissionContext<'a> {
    functions: &'a HashMap<Key, c::FunctionId>,
    prepared_functions: &'a HashMap<Key, &'a Prepared>,
    process_imports: &'a BTreeSet<String>,
    literal_captures: &'a BTreeSet<String>,
    captures: &'a HashMap<Key, Vec<String>>,
    metadata_results: &'a HashMap<Key, ConcreteType>,
    declarations: &'a super::source_types::TypeDeclarations,
    nominals: &'a HashMap<c::TypeId, super::source_types::NominalId>,
    static_bindings: &'a HashMap<String, c::DataId>,
    kernel_data: &'a HashMap<DeclarationIdentity, (c::DataId, c::DataId, Option<i32>)>,
}
impl<'a> Emitter<'a> {
    fn new(
        module: &'a mut c::Module,
        function: c::FunctionId,
        prepared: &'a Prepared,
        process_functions: &'a mut ProcessFunctions,
        data: &'a mut c::StaticData,
        context: EmissionContext<'a>,
    ) -> Self {
        let EmissionContext {
            functions,
            prepared_functions,
            process_imports,
            literal_captures,
            captures,
            metadata_results,
            declarations,
            nominals,
            static_bindings,
            kernel_data,
        } = context;
        Self {
            active_origin: c::SourceOrigin::generated("source function entry"),
            active_checked_node: None,
            module,
            data,
            static_bindings,
            kernel_data,
            function,
            prepared,
            functions,
            prepared_functions,
            process_functions,
            process_imports,
            literal_captures,
            captures,
            metadata_results,
            declarations,
            nominals,
            current: None,
            next_value: 0,
            state: State {
                values: vec![],
                live: BTreeSet::new(),
            },
            loops: vec![],
            returns: vec![],
            metadata: vec![],
            evidence: vec![],
            aggregates: vec![],
            variants: vec![],
            runtime_shapes: HashMap::new(),
            storage_aliases: HashMap::new(),
            storage_evidence: vec![],
            storage_roots: vec![],
            deferred: vec![],
            inline_stack: vec![prepared.key.clone()],
        }
    }
    fn deferred_scalar(&self, id: N) -> bool {
        if self.prepared.checked.contains_return(id) {
            return false;
        }
        if !matches!(self.prepared.checked.node_type(id), ResolvedSourceType::Scalar(n)
            if matches!(n.as_str(),"i32" | "i64" | "u32" | "u64" | "f32" | "u8"|"bool"))
        {
            return false;
        }
        let node = &self.prepared.checked.nodes()[id.0];
        match &node.kind {
            CheckedNodeKind::Expression(_)
                if node.path().is_some() && self.prepared.checked.call(id).is_none() =>
            {
                true
            }
            CheckedNodeKind::Expression(_) if node.constant.is_some() => true,
            CheckedNodeKind::Expression(_) => {
                matches!(self.prepared.checked.call(id),
                Some(ResolvedCall::Builtin(name)) if super::scalar::scalar_primitive(name).is_some()
                    || matches!(name.as_str(),"bool_and"|"bool_or"|"bool_not"))
                    && node
                        .children
                        .iter()
                        .all(|child| self.deferred_scalar(*child))
            }
            _ => false,
        }
    }
    fn struct_field_value(
        &mut self,
        receiver: V,
        nominal: super::source_types::NominalId,
        index: usize,
    ) -> Result<V> {
        let fields = self.declarations.struct_fields(nominal)?;
        let index = if matches!(receiver, V::Runtime(_)) {
            if matches!(
                fields[index].1,
                super::source_types::SourceType::Type | super::source_types::SourceType::Kind(_)
            ) {
                return Err(error(
                    "erased runtime parameter metadata requires frontend value provenance",
                ));
            }
            fields[..index]
                .iter()
                .filter(|(_, ty)| {
                    !matches!(
                        ty,
                        super::source_types::SourceType::Type
                            | super::source_types::SourceType::Kind(_)
                    )
                })
                .count()
        } else {
            index
        };
        self.unpack(receiver)?
            .get(index)
            .copied()
            .ok_or_else(|| error("metadata aggregate layout unavailable"))
    }
    /// Scalar expression bindings in the existing source frontend are deferred
    /// until read. Keep checked nodes and their lexical Copy snapshots here;
    /// materialization emits ordinary SSA, never a backend expression tree.
    fn binding_value(&mut self, id: N, env: &mut Env) -> Result<Option<V>> {
        if id == self.prepared.checked.root() && self.prepared.checked.contains_return(id) {
            return self.node(id, env);
        }
        if let Some(key) = self.inline_key(id) {
            return self.inline_source_call(key, id, env, false);
        }
        if let CheckedNodeKind::Expression(Term::FieldAccess { field, .. }) =
            &self.prepared.checked.nodes()[id.0].kind
        {
            let field = field.clone();
            let child = self.prepared.checked.nodes()[id.0].children[0];
            let Some(receiver) = self.binding_value(child, env)? else {
                return Ok(None);
            };
            let nominal = self
                .nominals
                .get(&self.source_value_type(receiver))
                .copied()
                .ok_or_else(|| error("struct identity missing"))?;
            let index = self.declarations.struct_field_index(nominal, &field)?;
            return self.struct_field_value(receiver, nominal, index).map(Some);
        }
        if self.deferred_scalar(id) {
            let value = V::Deferred(self.deferred.len());
            self.deferred.push((self.prepared, id, env.clone()));
            return Ok(Some(value));
        }
        let node = &self.prepared.checked.nodes()[id.0];
        let block = match &node.kind {
            CheckedNodeKind::Expression(Term::Block(_)) => Some(node.children[0]),
            CheckedNodeKind::Block(_) => Some(id),
            _ => None,
        };
        if let Some(block) = block {
            let node = &self.prepared.checked.nodes()[block.0];
            let CheckedNodeKind::Block(body) = &node.kind else {
                unreachable!()
            };
            let children = node.children.clone();
            let statements = body.statements.len();
            let tail = body.tail.is_some();
            let mut scoped = env.clone();
            for (i, child) in children.iter().take(statements).enumerate() {
                self.node(*child, &mut scoped)?;
                if self.current.is_none() {
                    if i + 1 < statements
                        && let Some(diagnostic) = self.dead_statement_diagnostic(*child)
                    {
                        return Err(diagnostic);
                    }
                    return Ok(None);
                }
            }
            return if tail {
                self.binding_value(*children.last().unwrap(), &mut scoped)
            } else {
                self.unit().map(Some)
            };
        }
        self.node(id, env)
    }
    fn inline_key(&self, id: N) -> Option<Key> {
        let key = self.prepared.calls.get(&id)?;
        let target = self.prepared_functions.get(key)?;
        // Runtime never functions keep their terminal modular ABI. Expand only
        // bodies whose metadata handles cannot cross that ABI; the stack guard
        // preserves an explicit diagnostic for recursive frontend-only graphs.
        (target.signature.target == c::Target::Cpu
            && (target.signature.result != Some(ConcreteType::Never) || target.frontend_only)
            && !self.inline_stack.contains(key))
        .then(|| key.clone())
    }
    /// Before an ordered import exists, a bool path has its builtin literal
    /// meaning. Once bound, calls carry that lexical snapshot like other Copy
    /// captures. Other missing captures remain errors.
    fn capture_lookup(&mut self, name: &str, env: &Env) -> Result<V> {
        if let Some(value) = env.get(name).copied() {
            return self.capture_value(value);
        }
        match name {
            "true" if self.literal_captures.contains(name) => {
                self.constant(c::Constant::Bool(true))
            }
            "false" if self.literal_captures.contains(name) => {
                self.constant(c::Constant::Bool(false))
            }
            _ => Err(error(format!("missing initialized capture `{name}`"))),
        }
    }
    /// Captured metadata can have a new ordered binding instance. A checked
    /// field Type argument must still describe that actual lexical snapshot.
    /// Inspect frontend handles only; never execute its receiver or scalar code.
    fn validate_frontend_arguments(&self, id: N, env: &Env) -> Result<()> {
        let expected = self.prepared.checked.type_arguments(id);
        if expected.is_empty() {
            return Ok(());
        }
        let CheckedNodeKind::Expression(term) = &self.prepared.checked.nodes()[id.0].kind else {
            return Ok(());
        };
        let Term::Application { arguments, .. } = super::ungroup(term) else {
            return Ok(());
        };
        let arguments = super::normalize_numeric_literal_arguments(arguments);
        let positions: Vec<_> = if let Some(key) = self.prepared.calls.get(&id) {
            self.prepared_functions[key]
                .frontend_argument_positions
                .clone()
        } else if let Some(ResolvedCall::Constructor {
            declaration,
            variant,
        }) = self.prepared.checked.call(id)
        {
            let nominal = self.declarations.nominal_identity(declaration)?;
            self.declarations
                .pattern_slots(nominal, *variant)?
                .iter()
                .enumerate()
                .filter(|(_, slot)| slot.is_none())
                .map(|(i, _)| i)
                .collect()
        } else {
            (0..expected.len()).collect()
        };
        fn value(t: &Term, env: &Env, emitter: &Emitter<'_>) -> Option<V> {
            match super::ungroup(t) {
                Term::Path(path) if path.segments.len() == 1 => {
                    env.get(&path.segments[0].lexeme).copied()
                }
                Term::FieldAccess { receiver, field } => {
                    let V::Aggregate(index) = value(receiver, env, emitter)? else {
                        return None;
                    };
                    let (ty, fields) = &emitter.aggregates[index];
                    let nominal = emitter.nominals.get(ty)?;
                    let index = emitter
                        .declarations
                        .struct_field_index(*nominal, field)
                        .ok()?;
                    fields.get(index).copied()
                }
                _ => None,
            }
        }
        let substitutions = self
            .prepared
            .type_parameter_names
            .iter()
            .cloned()
            .zip(self.prepared.key.arguments.iter().cloned())
            .collect();
        for (expected, position) in expected.iter().zip(positions) {
            let Some(term) = arguments.get(position) else {
                return Err(error("frontend argument position missing"));
            };
            // Builtins also record inferred payload/element types. A source
            // runtime operand is not an explicit frontend argument to validate.
            if matches!(self.prepared.checked.call(id), Some(ResolvedCall::Builtin(_)))
                && self.prepared.checked.nodes()[id.0].children.iter().any(|child| {
                    matches!(&self.prepared.checked.nodes()[child.0].kind,
                        CheckedNodeKind::Expression(runtime) if super::ungroup(runtime) == super::ungroup(term))
                })
            { continue; }
            let actual = value(term, env, self);
            if matches!(actual, Some(V::Evidence(_))) {
                return Err(error(
                    "symbolic Type argument requires concrete frontend value provenance",
                ));
            }
            if let Some(V::Metadata(index)) = actual {
                let expected = self
                    .declarations
                    .concretize_checked(expected, &substitutions)?;
                if self.metadata[index] != expected {
                    return Err(error(
                        "captured Type argument differs from checked frontend value provenance",
                    ));
                }
            } else if matches!(super::ungroup(term), Term::FieldAccess { .. }) {
                return Err(error(
                    "captured field Type argument requires frontend value provenance",
                ));
            }
        }
        Ok(())
    }
    /// Source body evaluation preserves the old statement/tail phase boundary.
    /// Recursive calls retain registered typed signatures; only frontend nodes
    /// are expanded here, and the backend receives ordinary verified SSA.
    fn inline_source_call(
        &mut self,
        key: Key,
        id: N,
        env: &mut Env,
        materialize: bool,
    ) -> Result<Option<V>> {
        self.validate_frontend_arguments(id, env)?;
        let children = self.prepared.checked.nodes()[id.0].children.clone();
        let mut arguments = vec![];
        for child in children {
            let Some(value) = self.binding_value(child, env)? else {
                return Ok(None);
            };
            arguments.push(value);
        }
        let target = self.prepared_functions[&key];
        self.validate_input_shapes(&key, &arguments)?;
        self.validate_dependent_inputs(&key, &arguments)?;
        let statement_use = key.purpose == Purpose::Statement;
        // Old if/loop/match results are materialized at their selected exits.
        // Keep these bodies modular when incoming snapshots can be passed
        // without forcing a deferred trap or changing an effect phase.
        if !statement_use
            && !target.frontend_only
            && target.signature.result.is_some()
            && (target.strict_result
                || (materialize
                    && !matches!(target.signature.result, Some(ConcreteType::Nominal(n, _)) if self.declarations.struct_fields(n).is_ok())))
            && arguments.iter().all(|v| {
                self.safe_snapshot(*v)
                    || (matches!(v, V::Runtime(_))
                        && matches!(
                            self.module.types[self.value(*v).ty.0],
                            c::Type::ProcessAlias { .. }
                        )
                        && self.module.ownership(
                            self.module.functions[self.functions[&key].0]
                                .signature
                                .result,
                        ) == c::Ownership::Copy)
            })
            && self.captures[&key].iter().all(|n| {
                env.get(n)
                    .is_some_and(|v| matches!(v, V::Runtime(_)) || self.safe_snapshot(*v))
            })
        {
            let mut values = arguments
                .into_iter()
                .map(|v| self.force(v))
                .collect::<Result<Vec<_>>>()?;
            for name in &self.captures[&key] {
                values.push(self.capture_value(env[name])?);
            }
            return self.function_call(&key, &values).map(Some);
        }
        for name in &self.captures[&key] {
            let value = self.capture_lookup(name, env)?;
            env.insert(name.clone(), value);
        }
        let mut scoped = env.clone();
        // Parameter names come from the checked declaration's original binders.
        // The prepared root block is shared; specialization types stay in target.
        let parameters = &target.parameter_names;
        for (name, value) in parameters.iter().zip(arguments) {
            let value = if self.process_shadow_needed(target, name) {
                self.capture_value(value)?
            } else {
                value
            };
            scoped.insert(name.clone(), value);
        }
        for (name, argument) in target.type_parameter_names.iter().zip(&key.arguments) {
            scoped.insert(name.clone(), self.metadata_value(argument.clone()));
        }
        let before = self.prepared;
        self.prepared = target;
        self.inline_stack.push(key);
        let has_return = target.checked.contains_return(target.checked.root());
        let result = if statement_use && !has_return {
            let node = &target.checked.nodes()[target.checked.root().0];
            let CheckedNodeKind::Block(body) = &node.kind else {
                unreachable!()
            };
            let children = node.children.clone();
            let statements = body.statements.len();
            let tail_if = body
                .tail
                .as_deref()
                .is_some_and(|t| matches!(super::ungroup(t), Term::If(_)));

            (|| {
                for (i, child) in children.iter().take(statements).enumerate() {
                    self.node(*child, &mut scoped)?;
                    if self.current.is_none() {
                        if i + 1 < statements
                            && let Some(diagnostic) = self.dead_statement_diagnostic(*child)
                        {
                            return Err(diagnostic);
                        }
                        return Ok(None);
                    }
                }
                if tail_if {
                    self.node(*children.last().unwrap(), &mut scoped)?;
                }
                if self.current.is_some() {
                    self.unit().map(Some)
                } else {
                    Ok(None)
                }
            })()
        } else {
            self.binding_value(target.checked.root(), &mut scoped)
        };
        self.inline_stack.pop();
        self.prepared = before;
        result
    }
    fn safe_snapshot(&self, value: V) -> bool {
        let V::Deferred(index) = value else {
            return matches!(value, V::Runtime(_))
                && !matches!(
                    self.module.types[self.value(value).ty.0],
                    c::Type::ProcessAlias { .. }
                );
        };
        let (prepared, node, env) = &self.deferred[index];
        fn safe(prepared: &Prepared, id: N, env: &Env, emitter: &Emitter<'_>) -> bool {
            let node = &prepared.checked.nodes()[id.0];
            if matches!(node.constant, Some(c::Constant::Bool(_)))
                && let Some(path) = node.path()
                && let Some(value) = env.get(&path.segments[0].lexeme)
            {
                return emitter.safe_snapshot(*value);
            }
            if node.constant.is_some() {
                return true;
            }
            if let Some(path) = node.path() {
                return path.segments.len() == 1
                    && env
                        .get(&path.segments[0].lexeme)
                        .is_some_and(|v| emitter.safe_snapshot(*v));
            }
            matches!(prepared.checked.call(id),Some(ResolvedCall::Builtin(name))
                if matches!(name.as_str(),"i32_add"|"i32_sub"|"i32_mul"|"i64_add"|"i64_sub"|"i64_mul"|"u32_add"|"u32_sub"|"u32_mul"|"u64_add"|"u64_sub"|"u64_mul"|"u8_add"|"u8_sub"|"u8_mul"))
                && node
                    .children
                    .iter()
                    .all(|child| safe(prepared, *child, env, emitter))
        }
        safe(prepared, *node, env, self)
    }
    fn safe_metadata_snapshot(&self, value: V) -> bool {
        match value {
            V::Metadata(_) | V::Evidence(_) => true,
            V::Aggregate(index) => self.aggregates[index]
                .1
                .iter()
                .all(|v| self.safe_metadata_snapshot(*v)),
            V::Variant(index) => self.variants[index]
                .2
                .iter()
                .all(|value| self.safe_metadata_snapshot(*value)),
            V::Runtime(_)
                if matches!(
                    self.module.types[self.module.process_payload(self.value(value).ty).0],
                    c::Type::Resource {
                        kind: c::ResourceKind::Rc { .. }
                            | c::ResourceKind::Array { .. }
                            | c::ResourceKind::ArrayVl,
                        ..
                    }
                ) =>
            {
                true
            }
            _ => self.safe_snapshot(value),
        }
    }
    fn force(&mut self, value: V) -> Result<V> {
        if let V::Deferred(id) = value {
            let (prepared, node, mut env) = self.deferred[id].clone();
            let before = self.prepared;
            self.prepared = prepared;
            let result = self.node(node, &mut env);
            self.prepared = before;
            result?.ok_or_else(|| error("deferred scalar cannot terminate"))
        } else {
            Ok(value)
        }
    }
    fn dead_statement_diagnostic(&self, id: N) -> Option<Error> {
        let node = &self.prepared.checked.nodes()[id.0];
        match &node.kind {
            CheckedNodeKind::Statement(Statement::Break(_) | Statement::Continue(_)) => Some(
                Error::Unsupported("statements after loop control are not supported".into()),
            ),
            CheckedNodeKind::Statement(Statement::Let(_) | Statement::Expression(_)) => {
                let child = *node.children.first()?;
                if matches!(self.prepared.checked.call(child), Some(ResolvedCall::Builtin(name))
                    if matches!(name.as_str(),"IO::sys_exit"|"IO::panic"))
                {
                    Some(Error::Unsupported(
                        "statements after `IO::sys_exit` are not supported".into(),
                    ))
                } else {
                    self.dead_statement_diagnostic(child)
                }
            }
            CheckedNodeKind::Expression(Term::Block(_)) => {
                self.dead_statement_diagnostic(node.children[0])
            }
            CheckedNodeKind::Block(block) => node
                .children
                .iter()
                .take(block.statements.len())
                .rev()
                .find_map(|child| self.dead_statement_diagnostic(*child)),
            // An infinite source loop can make IR non-returning without
            // rejecting following syntax that the old source accepts.
            _ => None,
        }
    }
    fn metadata_value(&mut self, value: ConcreteType) -> V {
        let id = self.metadata.len();
        self.metadata.push(value);
        V::Metadata(id)
    }
    fn restore(&mut self, before: &State) {
        let mut restored = before.clone();
        restored
            .values
            .extend(self.state.values.iter().skip(before.values.len()).cloned());
        self.state = restored;
    }
    fn value(&self, v: V) -> c::Value {
        self.ssa_value(v.runtime().expect("expected materialized source value"))
    }
    fn ssa_value(&self, id: RuntimeValueId) -> c::Value {
        self.state.values[id.0].clone()
    }
    fn raw_value(&mut self, ty: c::TypeId) -> c::Value {
        let id = c::ValueId {
            function: self.function,
            index: self.next_value,
        };
        self.next_value += 1;
        c::Value { id, ty }
    }
    fn logical(&mut self, value: c::Value) -> V {
        let v = V::Runtime(RuntimeValueId(self.state.values.len()));
        if self.module.ownership(value.ty) == c::Ownership::Linear {
            self.state.live.insert(v);
        }
        self.state.values.push(value);
        v
    }
    fn block(&mut self, types: &[c::TypeId]) -> (c::BlockId, Vec<V>) {
        let block = c::BlockId {
            function: self.function,
            index: self.module.functions[self.function.0].blocks.len(),
        };
        let parameters: Vec<_> = types.iter().map(|t| self.raw_value(*t)).collect();
        let values = parameters
            .iter()
            .cloned()
            .map(|v| self.logical(v))
            .collect();
        self.module.functions[self.function.0]
            .blocks
            .push(c::Block {
                parameters,
                instructions: vec![],
                terminator: None,
                origin: c::Origin::generated("source block"),
            });
        self.module
            .source_origins
            .insert(c::SourceSubject::Block(block), self.active_origin.clone());
        (block, values)
    }
    fn append_raw(&mut self, ty: c::TypeId, operation: c::Operation) -> Result<V> {
        let block = self
            .current
            .ok_or_else(|| error("instruction after source termination"))?;
        let result = self.raw_value(ty);
        let index = self.module.functions[self.function.0].blocks[block.index]
            .instructions
            .len();
        if let Some((context, node)) = self.active_checked_node {
            self.module.source_node_links.insert(
                c::SourceSubject::Instruction(block, index),
                c::SourceSubject::CheckedNode(context, node.0),
            );
        }
        self.module.source_origins.insert(
            c::SourceSubject::Instruction(block, index),
            self.active_origin.clone(),
        );
        let origin = self
            .active_origin
            .legacy(&self.module.source_map, "checked source instruction");
        self.module.functions[self.function.0].blocks[block.index]
            .instructions
            .push(c::Instruction {
                result: result.clone(),
                operation,
                origin,
            });
        Ok(self.logical(result))
    }
    fn consume(&mut self, v: V) -> Result<c::ValueId> {
        let value = self.ssa_value(v.runtime()?);
        if self.module.ownership(value.ty) == c::Ownership::Linear && !self.state.live.remove(&v) {
            return Err(error("source owner already consumed"));
        }
        Ok(value.id)
    }
    fn emit(
        &mut self,
        ty: c::TypeId,
        operands: &[V],
        operation: impl FnOnce(Vec<c::ValueId>) -> c::Operation,
    ) -> Result<V> {
        let values = operands
            .iter()
            .map(|v| self.runtime_value(*v))
            .collect::<Result<Vec<_>>>()?;
        let argument_types = values.iter().map(|v| self.value(*v).ty).collect::<Vec<_>>();
        let operands = values
            .into_iter()
            .map(|v| self.consume(v))
            .collect::<Result<Vec<_>>>()?;
        let mut operation = operation(operands);
        let mut argument_types = argument_types;
        // Homogeneous slots carry the canonical source handle, while the Rc
        // object retains its concrete clone/drop callbacks. This consumes only
        // owning roots; raw global aliases still require an explicit share.
        if let c::Operation::Intrinsic {
            intrinsic,
            arguments,
        } = &mut operation
        {
            let declaration = &self.module.intrinsics[intrinsic.0];
            if matches!(
                c::decode_array_intrinsic(declaration),
                Some((c::ArrayIntrinsic::Set, _, _))
            ) || matches!(
                c::decode_slots_intrinsic(declaration),
                Some((c::SlotsIntrinsic::PutEmpty, _))
            ) {
                let expected = declaration.signature.parameters[2];
                let actual = argument_types[2];
                if actual != expected && self.module.rc_storage_compatible(actual, expected) {
                    let packed =
                        self.append_raw(expected, c::Operation::RcStorage(arguments[2]))?;
                    arguments[2] = self.consume(packed)?;
                    argument_types[2] = expected;
                }
            }
        }
        let process = argument_types
            .iter()
            .any(|t| self.module.source_identity(*t) != *t);
        if process {
            if matches!(operation, c::Operation::Call { .. }) {
                return self.append_raw(ty, operation);
            }
            let (ty, operation) = match operation {
                c::Operation::Intrinsic {
                    intrinsic,
                    arguments,
                } if c::decode_array_intrinsic(&self.module.intrinsics[intrinsic.0]).is_some() => {
                    let ty = self
                        .module
                        .process_array_result(intrinsic, &argument_types)
                        .ok_or_else(|| {
                            let declaration = &self.module.intrinsics[intrinsic.0];
                            if matches!(c::decode_array_intrinsic(declaration),
                                Some((c::ArrayIntrinsic::Set, _, _)))
                            {
                                let expected = declaration.signature.parameters[2];
                                if matches!(self.module.types[expected.0],
                                    c::Type::Resource { kind: c::ResourceKind::Rc { .. }, .. })
                                {
                                    let actual = argument_types[2];
                                    if self.module.ownership(actual) != c::Ownership::Linear {
                                        return error("Rc array storage requires an owning handle; explicitly share imported Rc values");
                                    }
                                    if actual != expected {
                                        return error("Rc array element payload callback ABI is unsupported");
                                    }
                                }
                            }
                            error("invalid source process array contract")
                        })?;
                    (
                        ty,
                        c::Operation::ProcessArray {
                            intrinsic,
                            arguments,
                        },
                    )
                }
                c::Operation::Intrinsic {
                    intrinsic,
                    arguments,
                } if c::decode_io_intrinsic(&self.module.intrinsics[intrinsic.0]).is_some() => {
                    let ty = self
                        .module
                        .process_io_result(intrinsic, &argument_types)
                        .ok_or_else(|| error("invalid source process IO contract"))?;
                    (
                        ty,
                        c::Operation::ProcessIo {
                            intrinsic,
                            arguments,
                        },
                    )
                }
                c::Operation::Intrinsic {
                    intrinsic,
                    arguments,
                } if c::decode_cuda_intrinsic(&self.module.intrinsics[intrinsic.0]).is_some() => {
                    let ty = self
                        .module
                        .process_cuda_result(intrinsic, &argument_types)
                        .ok_or_else(|| error("invalid source process CUDA contract"))?;
                    (
                        ty,
                        c::Operation::ProcessCuda {
                            intrinsic,
                            arguments,
                        },
                    )
                }
                op @ (c::Operation::CopyAt { .. }
                | c::Operation::VariantPeek { .. }
                | c::Operation::RcNew { .. }
                | c::Operation::RcAlternativeRelease(_)) => (ty, op),
                op @ (c::Operation::RcShare(_)
                | c::Operation::RcRead { .. }
                | c::Operation::RcRelease { .. }
                | c::Operation::VariantTagAt { .. }
                | c::Operation::VariantUnpack { .. })
                    if !matches!(
                        self.module.types[argument_types[0].0],
                        c::Type::ProcessAlias { .. }
                    ) =>
                {
                    (ty, op)
                }
                c::Operation::RcShare(value) => {
                    let handle = self.module.process_payload(argument_types[0]);
                    let ty = self
                        .module
                        .process_shape(ty, vec![argument_types[0], handle]);
                    (ty, c::Operation::ProcessRcShare(value))
                }
                c::Operation::RcRead { value, clone } => {
                    let c::Type::Tuple(fields) = &self.module.types[ty.0] else {
                        return Err(error("Rc read result"));
                    };
                    let child = fields[1];
                    let ty = self
                        .module
                        .process_shape(ty, vec![argument_types[0], child]);
                    (ty, c::Operation::ProcessRcRead { value, clone })
                }
                c::Operation::RcRelease { value, drop } => {
                    (ty, c::Operation::ProcessRcRelease { value, drop })
                }
                c::Operation::VariantTagAt { value, path } => {
                    (ty, c::Operation::ProcessVariantTagAt { value, path })
                }
                c::Operation::VariantUnpack { value, variant } => {
                    let c::Type::Tuple(fields) = self.module.types[ty.0].clone() else {
                        return Err(error("ADT unpack result"));
                    };
                    let fields = fields
                        .into_iter()
                        .map(|t| self.module.process_result(t))
                        .collect();
                    let ty = self.module.intern_type(c::Type::Tuple(fields));
                    (ty, c::Operation::ProcessVariantUnpack { value, variant })
                }
                c::Operation::Variant { variant, fields } => (
                    self.module
                        .adt_payload_graph(ty, variant, argument_types)
                        .ok_or_else(|| error("owning ADT payload graph"))?,
                    c::Operation::Variant { variant, fields },
                ),
                c::Operation::Aggregate(fields) => (
                    self.module.intern_type(c::Type::ProcessShape {
                        payload: ty,
                        fields: argument_types,
                    }),
                    c::Operation::ProcessAggregate(fields),
                ),
                _ => {
                    return Err(error(
                        "process alias operation requires a dedicated typed contract",
                    ));
                }
            };
            self.append_raw(ty, operation)
        } else {
            self.append_raw(ty, operation)
        }
    }
    fn function_call(&mut self, key: &Key, values: &[V]) -> Result<V> {
        self.validate_input_shapes(key, values)?;
        // An unexpanded call can write through a shared storage capability.
        // Its writer equations must be proved before any alias keeps evidence.
        let target = self.prepared_functions[key];
        self.validate_dependent_inputs(key, values)?;
        let metadata_shape = if let Some(template) =
            self.prepared_functions[key].metadata_result_shape.clone()
        {
            if !values.iter().all(|v| self.safe_metadata_snapshot(*v)) {
                return Err(error(
                    "regular metadata ABI requires a safe frontend snapshot",
                ));
            }
            let inputs = values
                .iter()
                .map(|v| self.source_shape(*v))
                .collect::<Result<Vec<_>>>()?;
            Some(
                shape_graph::instantiate(&template, &inputs, self.declarations, self.nominals)
                    .ok_or_else(|| {
                        error("regular metadata result requires compatible input evidence")
                    })?,
            )
        } else if let Some(indices) = &self.prepared_functions[key].metadata_result_parameters {
            if !values
                .iter()
                .all(|value| self.safe_metadata_snapshot(*value))
            {
                return Err(error(
                    "recursive metadata ABI would force a deferred scalar; frontend phase graph required",
                ));
            }
            let inputs = values
                .iter()
                .map(|value| self.source_shape(*value))
                .collect::<Result<Vec<_>>>()?;
            let result_ty = self.prepared_functions[key]
                .signature
                .result
                .as_ref()
                .unwrap()
                .clone();
            let runtime_ty = self.module.functions[self.functions[key].0]
                .signature
                .result;
            let shape = self.origin_shape(indices, &result_ty, runtime_ty, Some(&inputs))?;
            Some(shape)
        } else {
            None
        };
        let returned_roots = if let Some(super::return_provenance::Origin::Parameters(indices)) =
            target.metadata_result_parameters.as_ref()
        {
            let mut roots = Some(BTreeSet::new());
            for index in indices {
                roots = roots
                    .zip(values.get(*index).and_then(|v| self.storage_root_set(*v)))
                    .map(|(mut a, b)| {
                        a.extend(b);
                        a
                    });
            }
            roots
        } else {
            None
        };
        if target.storage_writers[target.checked.root().0]
            && values.iter().any(|v| self.has_shared_storage(*v))
        {
            let mut roots = Some(BTreeSet::new());
            for value in values {
                roots = roots.zip(self.storage_root_set(*value)).map(|(mut a, b)| {
                    a.extend(b);
                    a
                });
            }
            self.poison_storage_roots(roots.as_ref(), None);
        }
        let mut values = values
            .iter()
            .map(|v| self.runtime_value(*v))
            .collect::<Result<Vec<_>>>()?;
        let function = self.function_call_target(key, &values)?;
        let signature = self.module.functions[function.0].signature.clone();
        // Equivalent cyclic anchors retain distinct IR types. Explicit checked
        // coercions align the call ABI without erasing an owner/alias mask.
        for (value, expected) in values.iter_mut().zip(signature.parameters) {
            *value = self.coerce_process_value(*value, expected)?;
        }
        let result = signature.result;
        let value = self.emit(result, &values, |arguments| c::Operation::Call {
            function,
            arguments,
        })?;
        let value = match metadata_shape {
            Some(shape) => self.restore_source_value(value, &shape)?,
            None => value,
        };
        if let Some(cell) = self.storage_aliases.get(&value) {
            self.storage_roots[*cell] = returned_roots;
        }
        Ok(value)
    }

    /// Register the actual owner/descriptor parameter graph before emitting
    /// either a returning call or a terminal never call. Both paths preserve
    /// the same source identity and recursive specialization contract.
    fn function_call_target(&mut self, key: &Key, values: &[V]) -> Result<c::FunctionId> {
        let parameters = values.iter().map(|v| self.value(*v).ty).collect::<Vec<_>>();
        let base = self.functions[key];
        let signature = self.module.functions[base.0].signature.clone();
        let function = if signature.parameters == parameters {
            base
        } else {
            if parameters.len() != signature.parameters.len()
                || !parameters
                    .iter()
                    .zip(&signature.parameters)
                    .all(|(actual, expected)| {
                        self.module.source_identity(*actual)
                            == self.module.source_identity(*expected)
                    })
            {
                return Err(error(
                    "process argument/result specialization requires a frontend ownership graph",
                ));
            }
            let specialization = (key.clone(), parameters.clone());
            let existing = self
                .process_functions
                .functions
                .iter()
                .filter(|((candidate, inputs), _)| {
                    candidate == key
                        && inputs.len() == parameters.len()
                        && inputs.iter().zip(&parameters).all(|(expected, actual)| {
                            process_flow::equivalent_graphs(self.module, *actual, *expected)
                                && self.module.payload_widening(*actual, *expected)
                        })
                })
                .map(|(_, id)| *id)
                .min();
            if let Some(id) = existing {
                id
            } else {
                // Register the signature before the body so recursive calls
                // retain this descriptor ABI rather than forging owner parameters.
                let result = if self.module.types[signature.result.0] == c::Type::Never {
                    signature.result
                } else {
                    process_flow::Flow::new(
                        self.module,
                        self.prepared_functions,
                        self.functions,
                        &mut self.process_functions.equations,
                        self.declarations,
                        self.nominals,
                        self.process_imports,
                    )
                    .solve(key, &parameters)?
                };
                let id = self.module.function(
                    format!(
                        "{}@process{:?}",
                        self.module.functions[base.0].name, parameters
                    ),
                    c::Signature { parameters, result },
                    c::Target::Cpu,
                );
                self.process_functions.functions.insert(specialization, id);
                self.process_functions.pending.push((key.clone(), id));
                id
            }
        };
        Ok(function)
    }

    fn constant(&mut self, value: c::Constant) -> Result<V> {
        let ty = self.module.intern_type(value.ty());
        let id = self.module.constant(value);
        self.append_raw(ty, c::Operation::Constant(id))
    }
    fn unit(&mut self) -> Result<V> {
        self.constant(c::Constant::Unit)
    }
    fn terminate(&mut self, term: c::Terminator) -> Result<()> {
        let block = self
            .current
            .take()
            .ok_or_else(|| error("duplicate source terminator"))?;
        if let Some((context, node)) = self.active_checked_node {
            self.module.source_node_links.insert(
                c::SourceSubject::Terminator(block),
                c::SourceSubject::CheckedNode(context, node.0),
            );
        }
        self.module.source_origins.insert(
            c::SourceSubject::Terminator(block),
            self.active_origin.clone(),
        );
        let edges = match &term {
            c::Terminator::Br(_) => 1,
            c::Terminator::CondBr { .. } => 2,
            _ => 0,
        };
        for i in 0..edges {
            self.module
                .source_origins
                .insert(c::SourceSubject::Edge(block, i), self.active_origin.clone());
        }
        self.module.functions[self.function.0].blocks[block.index].terminator = Some(term);
        Ok(())
    }
    fn edge(&self, block: c::BlockId, values: &[V]) -> Result<c::Edge> {
        Ok(c::Edge {
            block,
            arguments: values
                .iter()
                .map(|v| Ok(self.ssa_value(v.runtime()?).id))
                .collect::<Result<_>>()?,
            end_regions: vec![],
        })
    }
    fn split(&mut self, condition: V) -> Result<(c::BlockId, c::BlockId, State)> {
        let before = self.state.clone();
        let carried: Vec<_> = before.live.iter().copied().collect();
        let types: Vec<_> = carried.iter().map(|v| self.value(*v).ty).collect();
        let (yes, _) = self.block(&types);
        self.restore(&before);
        let (no, _) = self.block(&types);
        self.restore(&before);
        self.terminate(c::Terminator::CondBr {
            condition: self.ssa_value(condition.runtime()?).id,
            yes: self.edge(yes, &carried)?,
            no: self.edge(no, &carried)?,
        })?;
        Ok((yes, no, before))
    }
    fn enter(&mut self, block: c::BlockId, before: &State, carried: &[V]) {
        self.restore(before);
        self.state.live.clear();
        let parameters = self.module.functions[self.function.0].blocks[block.index]
            .parameters
            .clone();
        for (v, parameter) in carried.iter().zip(parameters) {
            self.state.values[v.runtime().expect("carried value is a runtime owner").0] = parameter;
            if self.module.ownership(self.value(*v).ty) == c::Ownership::Linear {
                self.state.live.insert(*v);
            }
        }
        self.current = Some(block);
    }
    /// Merge descriptors component by component; a fresh sibling remains linear
    /// unless that same field receives a descriptor on another incoming edge.
    fn merge_process_types(&mut self, left: c::TypeId, right: c::TypeId) -> Result<c::TypeId> {
        process_flow::merge_types(self.module, left, right)
    }
    fn process_fields(&mut self, ty: c::TypeId) -> Result<Vec<c::TypeId>> {
        process_flow::fields(self.module, ty)
    }
    fn append_at(&mut self, block: usize, ty: c::TypeId, operation: c::Operation) -> c::ValueId {
        let result = self.raw_value(ty);
        let id = result.id;
        self.module.functions[self.function.0].blocks[block]
            .instructions
            .push(c::Instruction {
                result,
                operation,
                origin: c::Origin::generated("process graph edge transfer"),
            });
        id
    }
    fn coerce_process_id(
        &mut self,
        block: usize,
        value: c::ValueId,
        actual: c::TypeId,
        expected: c::TypeId,
    ) -> Result<c::ValueId> {
        if actual == expected {
            return Ok(value);
        }
        if let (
            c::Type::RcAlternative { handles: input, .. },
            c::Type::RcAlternative {
                handles: output, ..
            },
        ) = (&self.module.types[actual.0], &self.module.types[expected.0])
            && let Some(cases) = input
                .iter()
                .map(|h| {
                    output.iter().position(|candidate| {
                        self.module.payload_widening(*h, *candidate)
                            && self.module.payload_widening(*candidate, *h)
                    })
                })
                .collect::<Option<Vec<_>>>()
        {
            return Ok(self.append_at(
                block,
                expected,
                c::Operation::RcAlternativeRemap { value, cases },
            ));
        }
        if let c::Type::RcAlternative { handles, .. } = self.module.types[expected.0].clone()
            && !matches!(self.module.types[actual.0], c::Type::RcAlternative { .. })
        {
            let exact = self.module.process_payload(actual);
            if let Some(handle) = handles
                .into_iter()
                .find(|h| process_flow::equivalent_graphs(self.module, exact, *h))
            {
                let target = if matches!(self.module.types[actual.0], c::Type::ProcessAlias { .. })
                {
                    self.module
                        .intern_type(c::Type::ProcessAlias { payload: handle })
                } else {
                    handle
                };
                let value = self.coerce_process_id(block, value, actual, target)?;
                return Ok(self.append_at(block, expected, c::Operation::RcAlternative(value)));
            }
        }
        if matches!(
            self.module.types[expected.0],
            c::Type::OwnedAdt { .. }
                | c::Type::Resource {
                    kind: c::ResourceKind::Rc { .. },
                    ..
                }
        ) && self.module.payload_widening(actual, expected)
        {
            return Ok(self.append_at(block, expected, c::Operation::WidenPayload(value)));
        }
        if let c::Type::ProcessAlias { payload } = self.module.types[expected.0] {
            if matches!(self.module.types[actual.0], c::Type::ProcessAlias { .. })
                && self.module.payload_widening(actual, expected)
            {
                return Ok(self.append_at(block, expected, c::Operation::WidenPayload(value)));
            }
            if self.module.payload_widening(actual, payload) {
                let value = self.coerce_process_id(block, value, actual, payload)?;
                return Ok(self.append_at(block, expected, c::Operation::ProcessBind(value)));
            }
        }
        if let c::Type::ProcessShape { fields, .. } = self.module.types[expected.0].clone() {
            let actual_fields = self.process_fields(actual)?;
            let process = matches!(
                self.module.types[actual.0],
                c::Type::ProcessShape { .. } | c::Type::ProcessAlias { .. }
            );
            // Emit the complete projection group before any child transfer.
            let values = actual_fields
                .iter()
                .enumerate()
                .map(|(field, ty)| {
                    self.append_at(
                        block,
                        *ty,
                        if process {
                            c::Operation::ProcessProject {
                                aggregate: value,
                                field,
                            }
                        } else {
                            c::Operation::Project {
                                aggregate: value,
                                field,
                            }
                        },
                    )
                })
                .collect::<Vec<_>>();
            let values = values
                .into_iter()
                .zip(actual_fields)
                .zip(fields)
                .map(|((v, a), e)| self.coerce_process_id(block, v, a, e))
                .collect::<Result<Vec<_>>>()?;
            return Ok(self.append_at(block, expected, c::Operation::ProcessAggregate(values)));
        }
        if matches!(self.module.types[expected.0], c::Type::ProcessAlias { payload } if payload == actual)
        {
            return Ok(self.append_at(block, expected, c::Operation::ProcessBind(value)));
        }
        Err(error(format!(
            "cannot convert process value in `{}` from {:?} to {:?}",
            self.prepared.key.declaration.name,
            self.module.types[actual.0],
            self.module.types[expected.0],
        )))
    }
    fn coerce_process_value(&mut self, value: V, expected: c::TypeId) -> Result<V> {
        let actual = self.value(value).ty;
        if actual == expected {
            return Ok(value);
        }
        let id = self.consume(value)?;
        let block = self
            .current
            .ok_or_else(|| error("process transfer after termination"))?
            .index;
        let id = self.coerce_process_id(block, id, actual, expected)?;
        Ok(self.logical(c::Value { id, ty: expected }))
    }
    fn join_edge(&mut self, join: &mut Option<Join>, result: V) -> Result<()> {
        let mut shape = self.source_shape(result)?;
        // Unit carries completion of a Type-only branch, never the Type value.
        let mut result = if matches!(result, V::Metadata(_) | V::Evidence(_)) {
            self.unit()?
        } else {
            self.runtime_value(result)?
        };
        if let Some(join) = join.as_mut() {
            // Metadata proof and actual owner masks are separate parts of the
            // same edge. Widen real runtime capabilities even when static
            // metadata shapes already agree; never replace an alias by an owner.
            let left = self.value(join.result).ty;
            let right = self.value(result).ty;
            if left != right {
                if self.module.source_identity(left) != self.module.source_identity(right) {
                    return Err(error(
                        "runtime source identities differ across control-flow exits",
                    ));
                }
                let merged = self.merge_process_types(left, right)?;
                if merged != left {
                    let predecessors = self.module.functions[self.function.0]
                        .blocks
                        .iter()
                        .enumerate()
                        .filter_map(|(index, block)| match &block.terminator {
                            Some(c::Terminator::Br(edge)) if edge.block == join.block => {
                                Some((index, edge.arguments[0]))
                            }
                            _ => None,
                        })
                        .collect::<Vec<_>>();
                    for (index, value) in predecessors {
                        let value = self.coerce_process_id(index, value, left, merged)?;
                        let Some(c::Terminator::Br(edge)) =
                            &mut self.module.functions[self.function.0].blocks[index].terminator
                        else {
                            unreachable!()
                        };
                        edge.arguments[0] = value;
                    }
                    self.module.functions[self.function.0].blocks[join.block.index].parameters[0]
                        .ty = merged;
                    self.state.values[join.result.runtime()?.0].ty = merged;
                    if self.module.ownership(merged) == c::Ownership::Copy {
                        self.state.live.remove(&join.result);
                    }
                }
                result = self.coerce_process_value(result, merged)?;
            }
            if join.shape != shape {
                join.shape = join_metadata_shapes(&join.shape, &shape).ok_or_else(|| {
                    error(format!("frontend value shapes differ across runtime control-flow exits: {:?} / {:?}", join.shape, shape))
                })?;
                shape = join.shape.clone();
            }
        }
        let mut carried: Vec<_> = self
            .state
            .live
            .iter()
            .copied()
            .filter(|v| *v != result)
            .collect();
        carried.sort();
        if join.is_none() {
            let before = self.state.clone();
            let mut types = vec![self.value(result).ty];
            types.extend(carried.iter().map(|v| self.value(*v).ty));
            let (block, parameters) = self.block(&types);
            let result = parameters[0];
            self.restore(&before);
            *join = Some(Join {
                shape,
                block,
                carried: carried.clone(),
                result,
            });
        }
        let join = join.as_ref().unwrap();
        if join.carried != carried {
            return Err(error("branch owner sets disagree"));
        }
        let mut values = vec![result];
        values.extend(carried);
        self.terminate(c::Terminator::Br(self.edge(join.block, &values)?))
    }
    fn enter_join(&mut self, join: Join, before: &State) -> Result<V> {
        let parameters = self.module.functions[self.function.0].blocks[join.block.index]
            .parameters
            .clone();
        self.restore(before);
        self.state.live.clear();
        // New logical IDs must never alias handles allocated in another arm.
        let result_index = join.result.runtime()?.0;
        while self.state.values.len() <= result_index {
            self.state.values.push(parameters[0].clone());
        }
        self.state.values[result_index] = parameters[0].clone();
        if self.module.ownership(parameters[0].ty) == c::Ownership::Linear {
            self.state.live.insert(join.result);
        }
        for (v, parameter) in join.carried.iter().zip(parameters.into_iter().skip(1)) {
            self.state.values[v.runtime()?.0] = parameter;
            self.state.live.insert(*v);
        }
        self.current = Some(join.block);
        self.restore_source_value(join.result, &join.shape)
    }
    fn ty(&self, node: N) -> Result<c::TypeId> {
        self.prepared.types[node.0]
            .ok_or_else(|| error("compile-time or Never node has no runtime value"))
    }
    fn fields(&self, ty: c::TypeId) -> Result<Vec<c::TypeId>> {
        self.module
            .product_fields(ty)
            .map(|fields| fields.to_vec())
            .ok_or_else(|| error("not an aggregate"))
    }
    fn has_shared_storage(&self, value: V) -> bool {
        if self.storage_aliases.contains_key(&value) {
            return true;
        }
        match value {
            V::Aggregate(index) => self.aggregates[index]
                .1
                .iter()
                .any(|v| self.has_shared_storage(*v)),
            V::Variant(index) => self.variants[index]
                .2
                .iter()
                .any(|v| self.has_shared_storage(*v)),
            V::Runtime(_) => {
                fn contains(
                    module: &c::Module,
                    ty: c::TypeId,
                    alias: bool,
                    seen: &mut BTreeSet<(c::TypeId, bool)>,
                ) -> bool {
                    if !seen.insert((ty, alias)) {
                        return false;
                    }
                    match &module.types[ty.0] {
                        c::Type::ProcessAlias { payload } => contains(module, *payload, true, seen),
                        c::Type::ProcessShape { fields, .. }
                        | c::Type::Struct { fields, .. }
                        | c::Type::Tuple(fields) => {
                            fields.iter().any(|ty| contains(module, *ty, alias, seen))
                        }
                        c::Type::Adt { variants, .. } | c::Type::OwnedAdt { variants, .. } => {
                            variants
                                .iter()
                                .flat_map(|v| &v.fields)
                                .any(|ty| contains(module, *ty, alias, seen))
                        }
                        c::Type::Resource {
                            kind: c::ResourceKind::Array { .. } | c::ResourceKind::ArrayVl,
                            ..
                        } => alias,
                        _ => false,
                    }
                }
                contains(
                    self.module,
                    self.value(value).ty,
                    false,
                    &mut BTreeSet::new(),
                )
            }
            _ => false,
        }
    }
    // None is an unproved root set and may overlap every visible allocation.
    fn storage_root_set(&self, value: V) -> Option<BTreeSet<usize>> {
        if let Some(cell) = self.storage_aliases.get(&value) {
            return self.storage_roots[*cell].clone();
        }
        let children = match value {
            V::Aggregate(i) => Some(self.aggregates[i].1.as_slice()),
            V::Variant(i) => Some(self.variants[i].2.as_slice()),
            _ => None,
        };
        if let Some(children) = children {
            let mut roots = BTreeSet::new();
            for child in children {
                roots.extend(self.storage_root_set(*child)?);
            }
            return Some(roots);
        }
        if self.has_shared_storage(value) {
            None
        } else {
            Some(BTreeSet::new())
        }
    }
    fn poison_storage_roots(&mut self, roots: Option<&BTreeSet<usize>>, except: Option<usize>) {
        for (cell, evidence) in self.storage_evidence.iter_mut().enumerate() {
            if Some(cell) != except
                && roots
                    .zip(self.storage_roots[cell].as_ref())
                    .is_none_or(|(a, b)| !a.is_disjoint(b))
            {
                *evidence = StorageEvidence::Unknown;
            }
        }
    }
    fn storage_shape(&self, value: V) -> Option<SourceShape> {
        let cell = *self.storage_aliases.get(&value)?;
        Some(SourceShape::Array(
            self.module.source_identity(self.value(value).ty),
            self.storage_evidence[cell].clone(),
        ))
    }
    fn source_shape(&mut self, value: V) -> Result<SourceShape> {
        if let Some(shape) = self.storage_shape(value) {
            return Ok(shape);
        }
        if let Some(shape) = self.runtime_shapes.get(&value) {
            return Ok(shape.clone());
        }
        Ok(match value {
            V::Metadata(i) => SourceShape::Metadata(self.metadata[i].clone()),
            V::Evidence(i) => SourceShape::Evidence(self.evidence[i].clone()),
            V::Variant(i) => {
                let (ty, variant, fields) = self.variants[i].clone();
                SourceShape::Variant(
                    ty,
                    variant,
                    fields
                        .into_iter()
                        .map(|v| self.source_shape(v))
                        .collect::<Result<_>>()?,
                )
            }
            V::Aggregate(i) => {
                let (ty, fields) = self.aggregates[i].clone();
                SourceShape::Aggregate(
                    ty,
                    fields
                        .into_iter()
                        .map(|v| self.source_shape(v))
                        .collect::<Result<_>>()?,
                )
            }
            _ => {
                let value = self.force(value)?;
                SourceShape::Runtime(self.module.source_identity(self.value(value).ty))
            }
        })
    }
    fn flow_type(&mut self, value: V) -> Result<Option<c::TypeId>> {
        Ok(match value {
            V::Runtime(_) => Some(self.value(value).ty),
            V::Variant(_) => {
                return Err(error(
                    "metadata ADT cannot enter a runtime ownership specialization",
                ));
            }
            V::Metadata(_) | V::Evidence(_) => None,
            V::Deferred(index) => {
                let (prepared, id, _) = &self.deferred[index];
                prepared.types[id.0]
            }
            V::Aggregate(index) => {
                let (payload, values) = self.aggregates[index].clone();
                let fields = values
                    .into_iter()
                    .map(|v| self.flow_type(v))
                    .collect::<Result<Vec<_>>>()?
                    .into_iter()
                    .flatten()
                    .collect::<Vec<_>>();
                if fields == self.fields(payload)? {
                    Some(payload)
                } else {
                    Some(
                        self.module
                            .intern_type(c::Type::ProcessShape { payload, fields }),
                    )
                }
            }
        })
    }
    fn process_shadow_needed(&self, prepared: &Prepared, name: &str) -> bool {
        self.process_imports.contains(name)
            && prepared
                .calls
                .values()
                .any(|key| self.captures[key].iter().any(|capture| capture == name))
    }
    fn capture_value(&mut self, value: V) -> Result<V> {
        if let V::Variant(_) = value {
            return Err(error(
                "metadata ADT capture requires a frontend ownership graph",
            ));
        }
        if let V::Aggregate(index) = value {
            let (ty, fields) = self.aggregates[index].clone();
            let fields = fields
                .into_iter()
                .map(|v| self.capture_value(v))
                .collect::<Result<Vec<_>>>()?;
            return self.source_aggregate(ty, fields);
        }
        if matches!(value, V::Runtime(_))
            && self.module.ownership(self.value(value).ty) == c::Ownership::Linear
        {
            let alias = self.process_binding(value)?;
            self.state.values[value.runtime()?.0] = self.value(alias);
        }
        Ok(value)
    }
    fn process_binding(&mut self, value: V) -> Result<V> {
        if let V::Variant(_) = value {
            return Err(error(
                "metadata ADT global binding requires a frontend ownership graph",
            ));
        }
        if let V::Aggregate(index) = value {
            let (ty, fields) = self.aggregates[index].clone();
            let fields = fields
                .into_iter()
                .map(|v| self.process_binding(v))
                .collect::<Result<Vec<_>>>()?;
            return self.source_aggregate(ty, fields);
        }
        if !matches!(value, V::Runtime(_))
            || self.module.ownership(self.value(value).ty) == c::Ownership::Copy
        {
            return Ok(value);
        }
        if let c::Type::ProcessShape { payload, .. } = self.module.types[self.value(value).ty.0] {
            let fields = self.unpack(value)?;
            let fields = fields
                .into_iter()
                .map(|v| self.process_binding(v))
                .collect::<Result<Vec<_>>>()?;
            return self.source_aggregate(payload, fields);
        }
        if !self.module.process_alias_supported(self.value(value).ty) {
            // Resources without an explicit descriptor contract retain their
            // ordinary ownership. Capturing them requires a separate contract.
            return Ok(value);
        }
        let ty = self.module.process_result(self.value(value).ty);
        let owner = self.consume(value)?;
        let result = self.append_raw(ty, c::Operation::ProcessBind(owner))?;
        if let Some(shape) = self.runtime_shapes.get(&value).cloned() {
            if let SourceShape::Array(_, proof) = &shape {
                let cell = if let Some(cell) = self.storage_aliases.get(&value) {
                    *cell
                } else {
                    let cell = self.storage_evidence.len();
                    self.storage_evidence.push(proof.clone());
                    self.storage_roots.push(Some(BTreeSet::from([cell])));
                    self.storage_aliases.insert(value, cell);
                    cell
                };
                self.storage_aliases.insert(result, cell);
            }
            self.runtime_shapes.insert(result, shape);
        }
        Ok(result)
    }
    fn runtime_value(&mut self, value: V) -> Result<V> {
        match value {
            V::Variant(i) => {
                let (ty, variant, fields) = self.variants[i].clone();
                let fields = fields
                    .into_iter()
                    .map(|v| self.runtime_value(v))
                    .collect::<Result<Vec<_>>>()?;
                self.emit(ty, &fields, |fields| c::Operation::Variant {
                    variant,
                    fields,
                })
            }
            V::Aggregate(i) => {
                let (ty, fields) = self.aggregates[i].clone();
                let fields = fields
                    .into_iter()
                    .filter(|v| !matches!(v, V::Metadata(_) | V::Evidence(_)))
                    .map(|v| self.runtime_value(v))
                    .collect::<Result<Vec<_>>>()?;
                self.emit(ty, &fields, c::Operation::Aggregate)
            }
            V::Metadata(_) | V::Evidence(_) => Err(error("metadata has no runtime operand")),
            _ => self.force(value),
        }
    }
    fn restore_source_value(&mut self, value: V, shape: &SourceShape) -> Result<V> {
        match shape {
            SourceShape::Runtime(_) => Ok(value),
            SourceShape::Graph(handle) => self.restore_source_value(value, &handle.view()),
            SourceShape::Array(_, proof) => {
                // A contextual ABI is validated at the call edge. Attach its
                // proved result to this real handle, rather than treating an
                // arbitrary owning-array snapshot as a global alias proof.
                if matches!(
                    self.module.types[self.value(value).ty.0],
                    c::Type::ProcessAlias { .. }
                ) && !self.storage_aliases.contains_key(&value)
                {
                    let cell = self.storage_evidence.len();
                    self.storage_evidence.push(proof.clone());
                    self.storage_roots.push(None);
                    self.storage_aliases.insert(value, cell);
                }
                self.runtime_shapes.insert(value, shape.clone());
                Ok(value)
            }
            SourceShape::Variants(_, _) | SourceShape::Rc(_, _) | SourceShape::Parameter(_, _) => {
                self.runtime_shapes.insert(value, shape.clone());
                Ok(value)
            }
            SourceShape::Variant(ty, variant, fields) => {
                let actual = self.module.process_payload(self.value(value).ty);
                let types = match &self.module.types[actual.0] {
                    c::Type::Adt { variants, .. } | c::Type::OwnedAdt { variants, .. } => {
                        variants[*variant].fields.clone()
                    }
                    _ => return Err(error("metadata ADT runtime layout")),
                };
                let tuple = self.module.intern_type(c::Type::Tuple(types));
                let payload = self.emit(tuple, &[value], |v| c::Operation::VariantUnpack {
                    value: v[0],
                    variant: *variant,
                })?;
                let runtime = self.unpack(payload)?;
                if runtime.len() != fields.len() {
                    return Err(error("metadata ADT erased field arity"));
                }
                let restored = runtime
                    .into_iter()
                    .zip(fields)
                    .map(|(v, shape)| self.restore_source_value(v, shape))
                    .collect::<Result<Vec<_>>>()?;
                Ok(self.source_variant(*ty, *variant, restored))
            }
            SourceShape::Metadata(t) => Ok(self.metadata_value(t.clone())),
            SourceShape::Evidence(origin) => Ok(self.evidence_value(origin.clone())),
            SourceShape::Aggregate(ty, fields) => {
                let runtime_fields = self.unpack(value)?;
                let mut runtime = runtime_fields.into_iter();
                let mut values = vec![];
                for field in fields {
                    let field = field.unfolded();
                    values.push(match &field {
                        SourceShape::Metadata(t) => self.metadata_value(t.clone()),
                        SourceShape::Evidence(origin) => self.evidence_value(origin.clone()),
                        _ => self.restore_source_value(
                            runtime
                                .next()
                                .ok_or_else(|| error("erased aggregate arity"))?,
                            &field,
                        )?,
                    });
                }
                if runtime.next().is_some() {
                    return Err(error("erased aggregate arity"));
                }
                self.source_aggregate(*ty, values)
            }
        }
    }
    fn source_value_type(&self, value: V) -> c::TypeId {
        match value {
            V::Aggregate(i) => self.aggregates[i].0,
            V::Variant(i) => self.variants[i].0,
            _ => self.module.process_payload(self.value(value).ty),
        }
    }
    fn source_aggregate(&mut self, ty: c::TypeId, fields: Vec<V>) -> Result<V> {
        if fields.iter().any(|v| {
            self.runtime_shapes.contains_key(v)
                || matches!(
                    v,
                    V::Metadata(_)
                        | V::Evidence(_)
                        | V::Aggregate(_)
                        | V::Deferred(_)
                        | V::Variant(_)
                )
        }) {
            let index = self.aggregates.len();
            self.aggregates.push((ty, fields));
            Ok(V::Aggregate(index))
        } else {
            self.emit(ty, &fields, c::Operation::Aggregate)
        }
    }
    fn source_variant(&mut self, ty: c::TypeId, variant: usize, fields: Vec<V>) -> V {
        let index = self.variants.len();
        self.variants.push((ty, variant, fields));
        V::Variant(index)
    }
    fn unpack(&mut self, value: V) -> Result<Vec<V>> {
        if let V::Aggregate(index) = value {
            return Ok(self.aggregates[index].1.clone());
        }
        let process = matches!(
            self.module.types[self.value(value).ty.0],
            c::Type::ProcessAlias { .. }
        );
        let shape = match &self.module.types[self.value(value).ty.0] {
            c::Type::ProcessShape { fields, .. } => Some(fields.clone()),
            _ => None,
        };
        let fields = shape
            .clone()
            .unwrap_or(self.fields(self.source_value_type(value))?);
        let aggregate = self.consume(value)?;
        fields
            .into_iter()
            .enumerate()
            .map(|(field, ty)| {
                if shape.is_some() {
                    self.append_raw(ty, c::Operation::ProcessProject { aggregate, field })
                } else if process {
                    let ty = self.module.process_result(ty);
                    self.append_raw(ty, c::Operation::ProcessProject { aggregate, field })
                } else {
                    self.append_raw(ty, c::Operation::Project { aggregate, field })
                }
            })
            .collect()
    }
    fn bind(&mut self, pattern: &BindingPattern, value: V, env: &mut Env) -> Result<()> {
        match pattern {
            BindingPattern::Name(n) => {
                // A shadowing import name is a new dynamic process binding.
                // Transfer at its definition, before branches can capture it;
                // the ordinary source local checker still checks its consumption.
                let value = if self.process_shadow_needed(self.prepared, n) {
                    self.capture_value(value)?
                } else {
                    value
                };
                env.insert(n.clone(), value);
            }
            BindingPattern::Wildcard => {
                if self.state.live.contains(&value) {
                    return Err(error("discarded owner"));
                }
            }
            BindingPattern::Tuple(ps) => {
                let fields = self.unpack(value)?;
                if ps.len() != fields.len() {
                    return Err(error("tuple binding arity"));
                }
                for (p, v) in ps.iter().zip(fields) {
                    self.bind(p, v, env)?;
                }
            }
            BindingPattern::Struct { fields, .. } => {
                let values = self.unpack(value)?;
                let nominal = self
                    .nominals
                    .get(&self.source_value_type(value))
                    .copied()
                    .ok_or_else(|| error("struct identity missing"))?;
                for (name_field, p) in fields {
                    let index = self.declarations.struct_field_index(nominal, name_field)?;
                    self.bind(
                        p,
                        *values
                            .get(index)
                            .ok_or_else(|| error("metadata aggregate layout unavailable"))?,
                        env,
                    )?;
                }
            }
        }
        Ok(())
    }
}

#[cfg(test)]
pub(super) mod tests;
