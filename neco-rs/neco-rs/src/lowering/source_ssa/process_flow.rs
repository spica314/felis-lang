//! Abstract descriptor flow over checked nodes, before registering recursive ABIs.
//! This is a frontend type graph; no source runtime operation is generated here.
use super::*;
/// Completion and runtime representation are independent facts. Metadata has a
/// normal edge but deliberately has no physical operand.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Completion {
    Bottom,
    Metadata,
    Runtime(c::TypeId),
}
impl Completion {
    fn normal(operand: Option<c::TypeId>) -> Self {
        operand.map(Self::Runtime).unwrap_or(Self::Metadata)
    }
    fn operand(self) -> Option<c::TypeId> {
        match self {
            Self::Runtime(t) => Some(t),
            _ => None,
        }
    }
    fn join(self, module: &mut c::Module, right: Self) -> Result<Self> {
        match (self, right) {
            (Self::Bottom, other) | (other, Self::Bottom) => Ok(other),
            (Self::Metadata, Self::Metadata) => Ok(Self::Metadata),
            (Self::Runtime(a), Self::Runtime(b)) => merge_types(module, a, b).map(Self::Runtime),
            _ => Err(error("process flow normal edge phase mismatch")),
        }
    }
}
use Completion::{Bottom, Metadata, Runtime};
struct LoopFlow {
    states: Vec<c::TypeId>,
    result: Completion,
}

struct Bindings<'a> {
    values: HashMap<String, c::TypeId>,
    parent: Option<&'a Bindings<'a>>,
}

impl Bindings<'_> {
    fn child(&self) -> Bindings<'_> {
        Bindings {
            values: HashMap::new(),
            parent: Some(self),
        }
    }

    fn get(&self, name: &str) -> Option<c::TypeId> {
        self.values
            .get(name)
            .copied()
            .or_else(|| self.parent.and_then(|parent| parent.get(name)))
    }

    fn snapshot(&self) -> Vec<(String, c::TypeId)> {
        let mut visible = BTreeMap::new();
        let mut scope = Some(self);
        while let Some(current) = scope {
            for (name, ty) in &current.values {
                visible.entry(name.as_str()).or_insert(*ty);
            }
            scope = current.parent;
        }
        visible
            .into_iter()
            .map(|(name, ty)| (name.into(), ty))
            .collect()
    }
}

type Instance = (Key, Vec<c::TypeId>);
// Keep contextual declaration identity outside the argument search. Ordering
// preserves the original lexicographically least equivalent input graph.
type Results = HashMap<Key, BTreeMap<Vec<c::TypeId>, c::TypeId>>;
// Reverse call edges identify exactly which results need recomputation.
type Dependents = HashMap<Instance, std::collections::HashSet<Instance>>;
pub(super) type LoopHeaders = HashMap<
    (Key, N, Vec<(String, c::TypeId)>, Vec<c::TypeId>),
    std::collections::BTreeMap<c::TypeId, c::TypeId>,
>;

#[derive(Default)]
struct Worklist {
    pending: std::collections::VecDeque<Instance>,
    queued: std::collections::HashSet<Instance>,
}

impl Worklist {
    fn push(&mut self, instance: Instance) {
        if self.queued.insert(instance.clone()) {
            self.pending.push_back(instance);
        }
    }

    fn pop(&mut self) -> Option<Instance> {
        let instance = self.pending.pop_front()?;
        self.queued.remove(&instance);
        Some(instance)
    }
}

#[derive(Default)]
pub(super) struct Equations {
    results: Results,
    loop_headers: LoopHeaders,
    dependents: Dependents,
    settled: bool,
}
pub(super) struct Flow<'a> {
    pub module: &'a mut c::Module,
    pub prepared: &'a HashMap<Key, &'a Prepared>,
    pub functions: &'a HashMap<Key, c::FunctionId>,
    pub declarations: &'a super::super::source_types::TypeDeclarations,
    pub nominals: &'a HashMap<c::TypeId, super::super::source_types::NominalId>,
    pub process_imports: &'a BTreeSet<String>,
    pub results: &'a mut Results,
    loop_headers: &'a mut LoopHeaders,
    dependents: &'a mut Dependents,
    settled: &'a mut bool,
    active: std::collections::HashSet<Instance>,
    evaluation_stack: Vec<Instance>,
    worklist: Option<Worklist>,
    type_revision: u64,
    loop_revision: u64,
    loops: Vec<LoopFlow>,
    returns: Vec<Completion>,
    contexts: Vec<std::collections::BTreeMap<c::TypeId, c::TypeId>>,
}
impl<'a> Flow<'a> {
    pub fn new(
        module: &'a mut c::Module,
        prepared: &'a HashMap<Key, &'a Prepared>,
        functions: &'a HashMap<Key, c::FunctionId>,
        equations: &'a mut Equations,
        declarations: &'a super::super::source_types::TypeDeclarations,
        nominals: &'a HashMap<c::TypeId, super::super::source_types::NominalId>,
        process_imports: &'a BTreeSet<String>,
    ) -> Self {
        let Equations {
            results,
            loop_headers,
            dependents,
            settled,
        } = equations;
        Self {
            module,
            prepared,
            functions,
            results,
            loop_headers,
            dependents,
            settled,
            declarations,
            nominals,
            process_imports,
            active: Default::default(),
            evaluation_stack: vec![],
            worklist: None,
            type_revision: 0,
            loop_revision: 0,
            loops: vec![],
            returns: vec![],
            contexts: vec![],
        }
    }

    fn ordered_instances(&self, instances: impl IntoIterator<Item = Instance>) -> Vec<Instance> {
        let mut instances = instances.into_iter().collect::<Vec<_>>();
        instances.sort_by_key(|(key, parameters)| (self.functions[key], parameters.clone()));
        instances
    }

    fn schedule(&mut self, instance: Instance) {
        if let Some(worklist) = &mut self.worklist {
            worklist.push(instance);
        }
    }

    fn schedule_all(&mut self) {
        let instances = self
            .results
            .iter()
            .flat_map(|(key, inputs)| {
                inputs
                    .keys()
                    .map(|parameters| (key.clone(), parameters.clone()))
            })
            .collect::<Vec<_>>();
        for instance in self.ordered_instances(instances) {
            self.schedule(instance);
        }
    }

    fn note_type_table_growth(&mut self, previous_len: usize, previous_revision: u64) {
        // Most changes append interned types. In-place recursive anchor updates
        // advance the revision explicitly at their mutation site.
        if self.module.types.len() != previous_len && self.type_revision == previous_revision {
            self.type_revision = self.type_revision.wrapping_add(1);
        }
    }

    fn schedule_after_visit(
        &mut self,
        instance: &Instance,
        result_changed: bool,
        previous_type_revision: u64,
        previous_loop_revision: u64,
    ) {
        if self.worklist.is_none() {
            return;
        }
        if self.type_revision != previous_type_revision
            || self.loop_revision != previous_loop_revision
        {
            // Type graphs are shared and recursive anchors can be updated in
            // place, so any graph/cache change conservatively invalidates all
            // prepared flow instances.
            self.schedule_all();
        } else if result_changed {
            let dependents = self
                .dependents
                .get(instance)
                .into_iter()
                .flatten()
                .cloned()
                .collect::<Vec<_>>();
            for dependent in self.ordered_instances(dependents) {
                self.schedule(dependent);
            }
        }
    }

    pub fn solve(&mut self, key: &Key, parameters: &[c::TypeId]) -> Result<c::TypeId> {
        // Signature registration only writes solved result IDs between
        // queries. A settled visit has an existing anchor for each reachable
        // instance, so those writes cannot change its transfer.
        if *self.settled
            && let Some(inputs) = self.results.get(key)
            && let Some(matched) = matching_inputs(self.module, inputs, parameters)
        {
            return Ok(inputs[matched]);
        }
        // Source fields only widen from unique owners to process descriptors;
        // the prepared graph is finite, so the dependency worklist converges.
        // A settled set only needs the new root. Graph mutations will
        // invalidate the set through schedule_after_visit. A separate
        // loop_states query may have changed it outside the worklist.
        self.worklist = Some(Worklist::default());
        if !*self.settled {
            self.schedule_all();
        }
        self.schedule((key.clone(), parameters.to_vec()));
        while let Some(instance) = self.worklist.as_mut().and_then(Worklist::pop) {
            self.visit(&instance.0, &instance.1)?;
        }
        self.worklist = None;
        *self.settled = true;

        let inputs = self
            .results
            .get(key)
            .and_then(|inputs| matching_inputs(self.module, inputs, parameters))
            .cloned()
            .ok_or_else(|| error("process flow root result missing"))?;
        self.results
            .get(key)
            .and_then(|results| results.get(&inputs))
            .copied()
            .ok_or_else(|| error("process flow root result missing"))
    }
    fn visit(&mut self, key: &Key, parameters: &[c::TypeId]) -> Result<c::TypeId> {
        let previous_type_len = self.module.types.len();
        let previous_type_revision = self.type_revision;
        let previous_loop_revision = self.loop_revision;
        // Recursive reconstruction can allocate a new cyclic graph ID with
        // exactly the same nominal fields and owner/alias masks. Use an existing
        // equivalent flow instance across both active calls and fixed-point
        // passes. Different descriptor masks never share an instance.
        let instance = self
            .results
            .get(key)
            .and_then(|inputs| matching_inputs(self.module, inputs, parameters))
            .map(|inputs| (key.clone(), inputs.clone()))
            .unwrap_or_else(|| (key.clone(), parameters.to_vec()));
        if let Some(caller) = self.evaluation_stack.last().cloned() {
            self.dependents
                .entry(instance.clone())
                .or_default()
                .insert(caller);
        }
        let parameters = instance.1.as_slice();
        let original = self.module.source_identity(
            self.module.functions[self.functions[key].0]
                .signature
                .result,
        );
        // A provisional ABI anchor is not an observed normal owner. Joining
        // it into an alias-only first result would invent an ownership choice
        // and change the source's explicit process-release contract.
        let previous = self
            .results
            .get(key)
            .and_then(|inputs| inputs.get(parameters))
            .copied();
        // During a solve, an existing callee already has an equation.
        // Read its current approximation instead of recursively evaluating
        // every path through the call graph. The edge registered above
        // requeues this caller if the result changes. Worklist roots still
        // execute their transfer, as do first visits and standalone queries.
        if self.worklist.is_some()
            && !self.evaluation_stack.is_empty()
            && let Some(result) = previous
        {
            return Ok(result);
        }
        let first_result = previous.is_none();
        let provisional = if let Some(result) = previous {
            result
        } else {
            let result = recursive_result_graph(self.module, original, &mut Default::default());
            self.results
                .entry(key.clone())
                .or_default()
                .insert(parameters.to_vec(), result);
            result
        };
        if !self.active.insert(instance.clone()) {
            self.note_type_table_growth(previous_type_len, previous_type_revision);
            self.schedule_after_visit(
                &instance,
                previous.is_none(),
                previous_type_revision,
                previous_loop_revision,
            );
            return Ok(provisional);
        }
        self.evaluation_stack.push(instance.clone());
        let evaluated: Result<c::TypeId> = (|| {
            let mut anchors = Default::default();
            collect_result_anchors(
                self.module,
                provisional,
                &mut anchors,
                &mut Default::default(),
            );
            self.contexts.push(anchors);
            let p = self.prepared[key];
            let mut env = Bindings {
                values: p
                    .captures
                    .iter()
                    .cloned()
                    .zip(parameters.iter().skip(p.parameter_names.len()).copied())
                    .collect(),
                parent: None,
            };
            // Runtime parameters shadow capture names, matching the concrete emitter.
            for (name, ty) in p.parameter_names.iter().zip(parameters) {
                let ty = if self.shadow_needed(p, name) {
                    process_binding_type(self.module, *ty)
                } else {
                    *ty
                };
                env.values.insert(name.clone(), ty);
            }
            self.returns.push(Bottom);
            let result = self.node(p, p.checked.root(), &mut env)?;
            let result = result
                .join(self.module, self.returns.pop().unwrap())?
                .operand();
            self.contexts.pop();
            let result = if let Some(result) = result {
                if first_result {
                    result
                } else {
                    merge_types(self.module, provisional, result)?
                }
            } else {
                provisional
            };
            self.results
                .entry(instance.0.clone())
                .or_default()
                .insert(instance.1.clone(), result);
            Ok(result)
        })();
        self.evaluation_stack.pop();
        self.active.remove(&instance);
        let result = evaluated?;
        self.note_type_table_growth(previous_type_len, previous_type_revision);
        self.schedule_after_visit(
            &instance,
            previous != Some(result),
            previous_type_revision,
            previous_loop_revision,
        );
        Ok(result)
    }
    pub fn loop_states(
        &mut self,
        p: &Prepared,
        id: N,
        env: HashMap<String, c::TypeId>,
        states: Vec<c::TypeId>,
    ) -> Result<(Vec<c::TypeId>, Completion)> {
        *self.settled = false;
        self.loop_states_scoped(
            p,
            id,
            &Bindings {
                values: env,
                parent: None,
            },
            states,
        )
    }

    fn loop_states_scoped(
        &mut self,
        p: &Prepared,
        id: N,
        env: &Bindings<'_>,
        mut states: Vec<c::TypeId>,
    ) -> Result<(Vec<c::TypeId>, Completion)> {
        let node = &p.checked.nodes()[id.0];
        let CheckedNodeKind::Loop(loop_) = &node.kind else {
            return Err(error("process flow loop identity"));
        };
        for (parameter, ty) in loop_.parameters.iter().zip(&mut states) {
            if self.shadow_needed(p, &parameter.binder.name) {
                *ty = process_binding_type(self.module, *ty);
            }
        }
        let header = (p.key.clone(), id, env.snapshot(), states.clone());
        let mut anchors = self.contexts.last().cloned().unwrap_or_default();
        if let Some(cached) = self.loop_headers.get(&header) {
            anchors.extend(cached.iter().map(|(source, graph)| (*source, *graph)));
        } else {
            // Allocate only demanded constructor shells in this checked loop.
            // Nested targets solve their own checked frame before returning.
            let mut work = vec![*node.children.last().unwrap()];
            let mut seen = BTreeSet::new();
            while let Some(child) = work.pop() {
                if !seen.insert(child.0) {
                    continue;
                }
                if matches!(
                    p.checked.call(child),
                    Some(ResolvedCall::Constructor { .. })
                ) && let Some(source) = p.types[child.0]
                    && recursive_source(self.module, source)
                    && !anchors.contains_key(&source)
                {
                    recursive_result_graph(self.module, source, &mut anchors);
                }
                if !matches!(p.checked.nodes()[child.0].kind, CheckedNodeKind::Loop(_)) {
                    work.extend(p.checked.demanded_children(child, self.declarations));
                }
            }
            self.loop_headers.insert(header, anchors.clone());
            self.loop_revision = self.loop_revision.wrapping_add(1);
        }
        self.contexts.push(anchors);
        let result = (|| {
            loop {
                let mut scoped = env.child();
                for (parameter, ty) in loop_.parameters.iter().zip(&states) {
                    scoped.values.insert(parameter.binder.name.clone(), *ty);
                }
                self.loops.push(LoopFlow {
                    states: states.clone(),
                    result: Bottom,
                });
                self.node(p, *node.children.last().unwrap(), &mut scoped)?;
                let context = self.loops.pop().unwrap();
                if context.states == states {
                    return Ok((states, context.result));
                }
                states = context.states;
            }
        })();
        self.contexts.pop();
        result
    }
    fn shadow_needed(&self, p: &Prepared, name: &str) -> bool {
        self.process_imports.contains(name)
            && p.calls
                .values()
                .any(|key| self.prepared[key].captures.contains(name))
    }
    fn bind(
        &mut self,
        p: &Prepared,
        pattern: &BindingPattern,
        ty: c::TypeId,
        env: &mut Bindings<'_>,
    ) -> Result<()> {
        match pattern {
            BindingPattern::Name(n) => {
                let ty = if self.shadow_needed(p, n) {
                    process_binding_type(self.module, ty)
                } else {
                    ty
                };
                env.values.insert(n.clone(), ty);
            }
            BindingPattern::Tuple(ps) => {
                for (pattern, t) in ps.iter().zip(fields(self.module, ty)?) {
                    self.bind(p, pattern, t, env)?;
                }
            }
            BindingPattern::Struct {
                fields: patterns, ..
            } => {
                let types = fields(self.module, ty)?;
                for (name, pattern) in patterns {
                    let nominal = self.nominals[&self.module.process_payload(ty)];
                    let source_index = self.declarations.struct_field_index(nominal, name)?;
                    if matches!(
                        self.declarations.struct_fields(nominal)?[source_index].1,
                        super::super::source_types::SourceType::Type
                            | super::super::source_types::SourceType::Kind(_)
                    ) {
                        continue;
                    }
                    let index = self.field_index(ty, name)?;
                    self.bind(p, pattern, types[index], env)?;
                }
            }
            BindingPattern::Wildcard => {}
        }
        Ok(())
    }
    fn field_index(&self, ty: c::TypeId, name: &str) -> Result<usize> {
        let payload = self.module.process_payload(ty);
        let nominal = self
            .nominals
            .get(&payload)
            .copied()
            .ok_or_else(|| error("process flow nominal identity missing"))?;
        let index = self.declarations.struct_field_index(nominal, name)?;
        Ok(self
            .declarations
            .struct_fields(nominal)?
            .iter()
            .take(index)
            .filter(|(_, ty)| {
                !matches!(
                    ty,
                    super::super::source_types::SourceType::Type
                        | super::super::source_types::SourceType::Kind(_)
                )
            })
            .count())
    }
    fn pattern(
        &mut self,
        p: &Prepared,
        pattern: &ResolvedPattern,
        ty: c::TypeId,
        env: &mut Bindings<'_>,
    ) -> Result<()> {
        match pattern {
            ResolvedPattern::Binding(n) => {
                self.bind(p, &BindingPattern::Name(n.clone()), ty, env)?;
            }
            ResolvedPattern::Product { fields, names } => {
                let payload = self.module.process_payload(ty);
                let types = self
                    .module
                    .product_fields(ty)
                    .ok_or_else(|| error("process product pattern type"))?
                    .to_vec();
                let slots = product_pattern_slots(
                    self.module,
                    self.declarations,
                    self.nominals,
                    ty,
                    fields.len(),
                    names,
                )?;
                for (pattern, slot) in fields.iter().zip(slots) {
                    let Some(slot) = slot else {
                        continue;
                    };
                    let t = types[slot];
                    let t = if payload != ty {
                        self.module.process_result(t)
                    } else {
                        t
                    };
                    self.pattern(p, pattern, t, env)?;
                }
            }
            ResolvedPattern::Wildcard => {}
            ResolvedPattern::Constructor {
                variant,
                fields: patterns,
                ..
            } => {
                let payload = self.module.process_payload(ty);
                let nominal = self
                    .nominals
                    .get(&self.module.source_identity(payload))
                    .copied()
                    .ok_or_else(|| error("process flow pattern nominal missing"))?;
                let slots = self.declarations.pattern_slots(nominal, *variant)?.to_vec();
                let (c::Type::Adt { variants, .. } | c::Type::OwnedAdt { variants, .. }) =
                    &self.module.types[payload.0]
                else {
                    return Err(error("process flow pattern needs ADT"));
                };
                let types = variants[*variant].fields.clone();
                for (pattern, slot) in patterns.iter().zip(slots) {
                    if let Some(slot) = slot {
                        let field = if payload != ty {
                            self.module.process_result(types[slot])
                        } else {
                            types[slot]
                        };
                        self.pattern(p, pattern, field, env)?;
                    }
                }
            }
        }
        Ok(())
    }
    fn node(&mut self, p: &Prepared, id: N, env: &mut Bindings<'_>) -> Result<Completion> {
        // Never still has evaluated children (which may break/return). Visit
        // those edges before suppressing the node's own normal result.
        let result = self.evaluate_node(p, id, env)?;
        Ok(if p.checked.node_type(id) == &ResolvedSourceType::Never {
            Bottom
        } else {
            result
        })
    }
    fn evaluate_node(&mut self, p: &Prepared, id: N, env: &mut Bindings<'_>) -> Result<Completion> {
        let node = &p.checked.nodes()[id.0];
        let original = p.types[id.0];
        let unit = self.module.intern_type(c::Type::Unit);
        if !matches!(
            p.checked.node_type(id),
            ResolvedSourceType::Type | ResolvedSourceType::Kind(_)
        ) && let Some(path) = node.path()
            && path.segments.len() == 1
            && let Some(ty) = env.get(&path.segments[0].lexeme)
        {
            return Ok(Runtime(ty));
        }
        if let Some(call) = p.checked.call(id) {
            let mut args = vec![];
            for child in &node.children {
                match self.node(p, *child, env)? {
                    Runtime(ty) => args.push(ty),
                    Metadata => {}
                    Bottom => return Ok(Bottom),
                }
            }
            if let Some(key) = p.calls.get(&id) {
                let target = self.prepared[key];
                if !target.policy.frontend_only {
                    for (index, capture) in target.captures.iter().enumerate() {
                        let ty = if let Some(ty) = env.get(capture) {
                            ty
                        } else if matches!(capture.as_str(), "true" | "false") {
                            let ty = self.module.functions[self.functions[key].0]
                                .signature
                                .parameters[target.signature.parameters.len() + index];
                            if self.module.types[ty.0] != c::Type::Bool {
                                return Err(error("process flow capture missing"));
                            }
                            ty
                        } else {
                            return Err(error("process flow capture missing"));
                        };
                        args.push(ty);
                    }
                    let result = self.visit(key, &args)?;
                    return Ok(if target.signature.result.is_none() {
                        Metadata
                    } else {
                        Runtime(result)
                    });
                }
                return Ok(Completion::normal(original));
            }
            if let ResolvedCall::Builtin(name) = call {
                if matches!(name.as_str(), "IO::sys_exit" | "IO::panic") {
                    return Ok(Bottom);
                }
                if name == "rc_new"
                    && let (Some(payload), Some(result)) = (args.first(), original)
                {
                    return Ok(Completion::normal(
                        self.module.rc_payload_graph(result, *payload),
                    ));
                }
                if (matches!(name.as_str(), "rc_share" | "rc_read" | "rc_read_shared")
                    || name.starts_with("rc_read:"))
                    && let Some(handle) = args.first()
                {
                    let owner = match &self.module.types[handle.0] {
                        c::Type::RcAlternative { handles, .. } => handles[0],
                        _ => self.module.process_payload(*handle),
                    };
                    let c::Type::Resource {
                        kind: c::ResourceKind::Rc { .. },
                        arguments,
                    } = self.module.types[owner.0].clone()
                    else {
                        return Ok(Completion::normal(original));
                    };
                    let child = if name == "rc_share" {
                        if matches!(self.module.types[handle.0], c::Type::RcAlternative { .. }) {
                            *handle
                        } else {
                            owner
                        }
                    } else {
                        self.module.cloned_payload_type(arguments[0])
                    };
                    let pair = self.module.intern_type(c::Type::Tuple(vec![owner, child]));
                    return Ok(Runtime(
                        self.module.process_shape(pair, vec![*handle, child]),
                    ));
                }
                if matches!(
                    name.as_str(),
                    "array_get"
                        | "array_share_get"
                        | "array_len"
                        | "array_clone"
                        | "array_share_clone"
                ) && let (Some(array), Some(result)) = (args.first(), original)
                {
                    let c::Type::Tuple(ts) = self.module.types[result.0].clone() else {
                        return Ok(Completion::normal(original));
                    };
                    return Ok(Runtime(
                        self.module.process_shape(result, vec![*array, ts[1]]),
                    ));
                }
                if matches!(
                    name.as_str(),
                    "IO::sys_open" | "IO::sys_read" | "IO::sys_write" | "IO::sys_send"
                ) {
                    let owner_index = if name == "IO::sys_open" { 0 } else { 1 };
                    if let (Some(owner), Some(result)) = (args.get(owner_index), original) {
                        let c::Type::Tuple(ts) = self.module.types[result.0].clone() else {
                            return Ok(Completion::normal(original));
                        };
                        let mut fields = ts;
                        let result_index = if name == "IO::sys_open" || fields.len() == 2 {
                            0
                        } else {
                            1
                        };
                        // Owned descriptors now precede owned buffers in the result.
                        // StaticBytes IO has no returned buffer to substitute.
                        if name == "IO::sys_open"
                            || self.module.types[owner.0] != c::Type::StaticBytes
                        {
                            fields[result_index] = *owner;
                        }
                        return Ok(Runtime(self.module.process_shape(result, fields)));
                    }
                }
                if matches!(name.as_str(), "IO::arrayvl_to_ptx" | "IO::arrayvl_from_ptx")
                    && let Some(result) = original
                {
                    let c::Type::Tuple(mut fields) = self.module.types[result.0].clone() else {
                        return Ok(Completion::normal(original));
                    };
                    fields[0] = args[0];
                    fields[1] = args[1];
                    return Ok(Runtime(self.module.process_shape(result, fields)));
                }
                if matches!(name.as_str(), "array_set" | "array_validate_prefix") {
                    return Ok(Completion::normal(args.first().copied()));
                }
            }
            if let ResolvedCall::Constructor { variant, .. } = call
                && let Some(original) = original
            {
                if let Some(anchor) = self.contexts.last().and_then(|a| a.get(&original)).copied() {
                    let c::Type::OwnedAdt { variants, .. } = &self.module.types[anchor.0] else {
                        return Err(error("recursive result anchor is not an owning ADT"));
                    };
                    let before = variants[*variant].fields.clone();
                    if before.len() != args.len() {
                        return Err(error("recursive constructor arity"));
                    }
                    let fields = before
                        .into_iter()
                        .zip(args)
                        .map(|(a, b)| merge_types(self.module, a, b))
                        .collect::<Result<Vec<_>>>()?;
                    let changed = {
                        let c::Type::OwnedAdt { variants, .. } = &mut self.module.types[anchor.0]
                        else {
                            unreachable!()
                        };
                        let changed = variants[*variant].fields != fields;
                        variants[*variant].fields = fields;
                        changed
                    };
                    if changed {
                        self.type_revision = self.type_revision.wrapping_add(1);
                    }
                    return Ok(Runtime(anchor));
                }
                return Ok(Completion::normal(
                    self.module.adt_payload_graph(original, *variant, args),
                ));
            }
            return Ok(Completion::normal(original));
        }
        match &node.kind {
            CheckedNodeKind::Block(block) => {
                let mut scoped = env.child();
                for child in node.children.iter().take(block.statements.len()) {
                    if self.node(p, *child, &mut scoped)? == Bottom {
                        return Ok(Bottom);
                    }
                }
                if block.tail.is_some() {
                    self.node(p, *node.children.last().unwrap(), &mut scoped)
                } else {
                    Ok(Runtime(unit))
                }
            }
            CheckedNodeKind::Loop(loop_) => {
                let mut states = vec![];
                for child in node.children.iter().take(loop_.parameters.len()) {
                    match self.node(p, *child, env)? {
                        Runtime(ty) => states.push(ty),
                        Metadata => {}
                        Bottom => return Ok(Bottom),
                    }
                }
                Ok(self.loop_states_scoped(p, id, env, states)?.1)
            }
            CheckedNodeKind::Statement(Statement::Continue(_)) => {
                let mut next = vec![];
                for child in &node.children {
                    match self.node(p, *child, env)? {
                        Runtime(ty) => next.push(ty),
                        Metadata => {}
                        Bottom => return Ok(Bottom),
                    }
                }
                let before = self
                    .loops
                    .last()
                    .ok_or_else(|| error("process flow continue outside loop"))?
                    .states
                    .clone();
                if before.len() != next.len() {
                    return Err(error("process flow continue arity"));
                }
                let states = before
                    .into_iter()
                    .zip(next)
                    .map(|(a, b)| merge_types(self.module, a, b))
                    .collect::<Result<Vec<_>>>()?;
                self.loops.last_mut().unwrap().states = states;
                Ok(Bottom)
            }
            CheckedNodeKind::Statement(Statement::Return(_)) => {
                let value = self.node(p, node.children[0], env)?;
                if let Some(before) = self.returns.last_mut() {
                    *before = before.join(self.module, value)?;
                }
                Ok(Bottom)
            }
            CheckedNodeKind::Statement(Statement::Break(_)) => {
                let value = if let Some(child) = node.children.first() {
                    self.node(p, *child, env)?
                } else {
                    Runtime(unit)
                };
                let context = self
                    .loops
                    .last_mut()
                    .ok_or_else(|| error("process flow break outside loop"))?;
                context.result = context.result.join(self.module, value)?;
                Ok(Bottom)
            }
            CheckedNodeKind::Statement(Statement::Let(b)) => {
                match self.node(p, node.children[0], env)? {
                    Runtime(ty) => self.bind(p, &b.binder, ty, env)?,
                    Metadata => {}
                    Bottom => return Ok(Bottom),
                }
                Ok(Runtime(unit))
            }
            CheckedNodeKind::Statement(
                Statement::Expression(_) | Statement::If(_) | Statement::Loop(_),
            ) => {
                if let Some(child) = node.children.first()
                    && self.node(p, *child, env)? == Bottom
                {
                    return Ok(Bottom);
                }
                Ok(Runtime(unit))
            }
            CheckedNodeKind::Branch(_) => {
                if self.node(p, node.children[0], env)? == Bottom {
                    return Ok(Bottom);
                }
                let mut result = Bottom;
                for child in p
                    .checked
                    .demanded_children(id, self.declarations)
                    .iter()
                    .skip(1)
                {
                    let value = self.node(p, *child, &mut env.child())?;
                    result = result.join(self.module, value)?;
                }
                // A statement-if without else has a genuine Unit normal edge.
                if node.children.len() == 2 && p.checked.literal_branch(id) != Some(true) {
                    result = result.join(self.module, Runtime(unit))?;
                }
                Ok(result)
            }
            CheckedNodeKind::Expression(term) => match super::super::ungroup(term) {
                Term::Block(_) | Term::If(_) | Term::Loop(_) => self.node(p, node.children[0], env),
                Term::Match(_) => {
                    let scrutinee = self.node(p, node.children[0], env)?;
                    if scrutinee == Bottom {
                        return Ok(Bottom);
                    }
                    let patterns = p
                        .checked
                        .patterns(id)
                        .ok_or_else(|| error("process flow match patterns"))?;
                    let mut result = Bottom;
                    for (index, child) in p.checked.demanded_match_arms(id) {
                        let mut scoped = env.child();
                        if let Runtime(ty) = scrutinee {
                            self.pattern(p, &patterns[index], ty, &mut scoped)?;
                        }
                        let value = self.node(p, child, &mut scoped)?;
                        result = result.join(self.module, value)?;
                    }
                    Ok(result)
                }
                Term::FieldAccess { field, .. } => match self.node(p, node.children[0], env)? {
                    Runtime(receiver) => {
                        if original.is_none() {
                            return Ok(Metadata);
                        }
                        let index = self.field_index(receiver, field)?;
                        Ok(Completion::normal(
                            fields(self.module, receiver)?.get(index).copied(),
                        ))
                    }
                    value => Ok(value),
                },
                Term::StructLiteral { fields: names, .. } => {
                    let Some(payload) = original else {
                        return Err(error("process struct runtime type missing"));
                    };
                    let mut types = fields(self.module, payload)?;
                    for (name, child) in names.iter().zip(&node.children) {
                        match self.node(p, *child, env)? {
                            Runtime(ty) => {
                                let index = self.field_index(payload, &name.name)?;
                                types[index] = ty;
                            }
                            Metadata => {}
                            Bottom => return Ok(Bottom),
                        }
                    }
                    Ok(Runtime(self.module.process_shape(payload, types)))
                }
                Term::Tuple(_) => {
                    let mut args = vec![];
                    for child in &node.children {
                        match self.node(p, *child, env)? {
                            Runtime(ty) => args.push(ty),
                            Metadata => {}
                            Bottom => return Ok(Bottom),
                        }
                    }
                    let Some(payload) = original else {
                        return Ok(Metadata);
                    };
                    let original_fields = fields(self.module, payload)?;
                    if args == original_fields {
                        Ok(Runtime(payload))
                    } else {
                        Ok(Runtime(self.module.intern_type(c::Type::ProcessShape {
                            payload,
                            fields: args,
                        })))
                    }
                }
                _ => Ok(Completion::normal(original)),
            },
            _ => Ok(Completion::normal(original)),
        }
    }
}
pub(super) fn fields(module: &mut c::Module, ty: c::TypeId) -> Result<Vec<c::TypeId>> {
    match module.types[ty.0].clone() {
        c::Type::Tuple(fields)
        | c::Type::Struct { fields, .. }
        | c::Type::ProcessShape { fields, .. } => Ok(fields),
        c::Type::ProcessAlias { payload } => {
            let fields = fields(module, payload)?;
            Ok(fields
                .into_iter()
                .map(|t| module.process_result(t))
                .collect())
        }
        _ => Err(error("process flow requires aggregate")),
    }
}
pub(super) fn merge_types(
    module: &mut c::Module,
    left: c::TypeId,
    right: c::TypeId,
) -> Result<c::TypeId> {
    merge_graphs(module, left, right, &mut Default::default())
}
fn merge_graphs(
    module: &mut c::Module,
    left: c::TypeId,
    right: c::TypeId,
    cache: &mut std::collections::BTreeMap<(c::TypeId, c::TypeId), c::TypeId>,
) -> Result<c::TypeId> {
    let key = if left < right {
        (left, right)
    } else {
        (right, left)
    };
    if let Some(result) = cache.get(&key) {
        return Ok(*result);
    }
    if left == right {
        return Ok(left);
    }
    let payload = module.source_identity(left);
    if payload != module.source_identity(right) {
        return Err(error("process flow result source identity differs"));
    }
    let cases = |t: c::TypeId| match &module.types[t.0] {
        c::Type::RcAlternative { handles, .. } => handles.clone(),
        c::Type::ProcessAlias { payload } => vec![*payload],
        _ => vec![t],
    };
    let (a, b) = (cases(left), cases(right));
    if (matches!(module.types[left.0], c::Type::RcAlternative { .. })
        || matches!(module.types[right.0], c::Type::RcAlternative { .. })
        || (matches!(&module.types[payload.0], c::Type::Resource { kind: c::ResourceKind::Rc { .. }, arguments } if arguments.first().is_some_and(|p| recursive_source(module, *p)))
            && (matches!(module.types[left.0], c::Type::ProcessAlias { .. })
                != matches!(module.types[right.0], c::Type::ProcessAlias { .. }))))
        && a.iter().chain(&b).all(|t| {
            matches!(
                module.types[t.0],
                c::Type::Resource {
                    kind: c::ResourceKind::Rc { .. },
                    ..
                }
            )
        })
    {
        let mut handles = a;
        for handle in b {
            if !handles
                .iter()
                .any(|old| equivalent_graphs(module, *old, handle))
            {
                handles.push(handle);
            }
        }
        handles.sort();
        return Ok(module.intern_type(c::Type::RcAlternative { payload, handles }));
    }
    if module.payload_widening(right, left) {
        return Ok(left);
    }
    if module.payload_widening(left, right) {
        return Ok(right);
    }
    if matches!(module.types[left.0], c::Type::ProcessAlias { .. })
        || matches!(module.types[right.0], c::Type::ProcessAlias { .. })
    {
        let a = module.process_payload(left);
        let b = module.process_payload(right);
        let payload = merge_graphs(module, a, b, cache)?;
        return Ok(module.process_result(payload));
    }
    if let (
        c::Type::Resource {
            kind: c::ResourceKind::Rc { .. },
            arguments: a,
        },
        c::Type::Resource {
            kind: c::ResourceKind::Rc { .. },
            arguments: b,
        },
    ) = (module.types[left.0].clone(), module.types[right.0].clone())
    {
        let child = merge_graphs(module, a[0], b[0], cache)?;
        return module
            .rc_payload_graph(payload, child)
            .ok_or_else(|| error("Rc flow graph identity"));
    }
    if matches!(module.types[left.0], c::Type::OwnedAdt { .. })
        || matches!(module.types[right.0], c::Type::OwnedAdt { .. })
    {
        let variants = |t| match &module.types[t] {
            c::Type::Adt { variants, .. } | c::Type::OwnedAdt { variants, .. } => {
                Some(variants.clone())
            }
            _ => None,
        };
        if let (Some(mut a), Some(b)) = (variants(left.0), variants(right.0)) {
            if let Some(index) = (0..module.types.len()).find(|i| {
                matches!(module.types[*i],c::Type::OwnedAdt { payload: p, .. } if p == payload)
                    && union_matches(module, left, right, c::TypeId(*i), &mut Default::default())
            }) {
                return Ok(c::TypeId(index));
            }
            let result = c::TypeId(module.types.len());
            module.types.push(c::Type::OwnedAdt {
                payload,
                variants: vec![],
            });
            cache.insert(key, result);
            for (a, b) in a.iter_mut().zip(b) {
                for (a, b) in a.fields.iter_mut().zip(b.fields) {
                    *a = merge_graphs(module, *a, b, cache)?;
                }
            }
            module.types[result.0] = c::Type::OwnedAdt {
                payload,
                variants: a,
            };
            return Ok(result);
        }
    }
    if matches!(
        module.types[left.0],
        c::Type::ProcessShape { .. } | c::Type::Tuple(_)
    ) || matches!(
        module.types[right.0],
        c::Type::ProcessShape { .. } | c::Type::Tuple(_)
    ) {
        let left = fields(module, left)?;
        let right = fields(module, right)?;
        let fields = left
            .into_iter()
            .zip(right)
            .map(|(a, b)| merge_graphs(module, a, b, cache))
            .collect::<Result<Vec<_>>>()?;
        return Ok(module.intern_type(c::Type::ProcessShape { payload, fields }));
    }
    if module.process_alias_supported(payload) {
        return Ok(module.process_result(payload));
    }
    Err(error("process flow results cannot merge"))
}

pub(super) fn process_binding_type(module: &mut c::Module, ty: c::TypeId) -> c::TypeId {
    if let c::Type::ProcessShape { payload, fields } = module.types[ty.0].clone() {
        let fields = fields
            .into_iter()
            .map(|t| process_binding_type(module, t))
            .collect();
        module.process_shape(payload, fields)
    } else if module.process_alias_supported(ty) {
        module.process_result(ty)
    } else {
        ty
    }
}

// Nominal shell anchors make recursive result graphs finite before visiting
// their bodies. No source depth/count limit or library-specific case is used.
fn recursive_source(module: &c::Module, ty: c::TypeId) -> bool {
    fn visit(
        module: &c::Module,
        ty: c::TypeId,
        active: &mut BTreeSet<c::TypeId>,
        done: &mut BTreeSet<c::TypeId>,
    ) -> bool {
        if active.contains(&ty) {
            return matches!(module.types[ty.0], c::Type::Adt { .. });
        }
        if !done.insert(ty) {
            return false;
        }
        active.insert(ty);
        let fields = match &module.types[ty.0] {
            c::Type::Adt { variants, .. } => variants
                .iter()
                .flat_map(|v| &v.fields)
                .copied()
                .collect::<Vec<_>>(),
            c::Type::Resource {
                kind: c::ResourceKind::Rc { .. },
                arguments,
            } => arguments.clone(),
            c::Type::Tuple(fields) | c::Type::Struct { fields, .. } => fields.clone(),
            _ => vec![],
        };
        let result = fields.into_iter().any(|t| visit(module, t, active, done));
        active.remove(&ty);
        result
    }
    visit(module, ty, &mut Default::default(), &mut Default::default())
}
fn recursive_result_graph(
    module: &mut c::Module,
    source: c::TypeId,
    anchors: &mut std::collections::BTreeMap<c::TypeId, c::TypeId>,
) -> c::TypeId {
    if let Some(anchor) = anchors.get(&source) {
        return *anchor;
    }
    if !recursive_source(module, source) {
        return source;
    }
    match module.types[source.0].clone() {
        c::Type::Adt { mut variants, .. } if module.ownership(source) == c::Ownership::Linear => {
            let anchor = c::TypeId(module.types.len());
            module.types.push(c::Type::OwnedAdt {
                payload: source,
                variants: vec![],
            });
            anchors.insert(source, anchor);
            for v in &mut variants {
                for field in &mut v.fields {
                    *field = recursive_result_graph(module, *field, anchors);
                }
            }
            module.types[anchor.0] = c::Type::OwnedAdt {
                payload: source,
                variants,
            };
            anchor
        }
        c::Type::Resource {
            kind: c::ResourceKind::Rc { .. },
            arguments,
        } => {
            let payload = recursive_result_graph(module, arguments[0], anchors);
            module
                .rc_payload_graph(source, payload)
                .expect("recursive Rc source identity")
        }
        c::Type::Tuple(fields) | c::Type::Struct { fields, .. } => {
            let fields = fields
                .into_iter()
                .map(|t| recursive_result_graph(module, t, anchors))
                .collect();
            module.process_shape(source, fields)
        }
        _ => source,
    }
}
fn collect_result_anchors(
    module: &c::Module,
    ty: c::TypeId,
    anchors: &mut std::collections::BTreeMap<c::TypeId, c::TypeId>,
    seen: &mut BTreeSet<c::TypeId>,
) {
    if !seen.insert(ty) {
        return;
    }
    let fields = match &module.types[ty.0] {
        c::Type::ProcessAlias { payload } => vec![*payload],
        c::Type::RcAlternative { handles, .. } => handles.clone(),
        c::Type::OwnedAdt { payload, variants } => {
            anchors.entry(*payload).or_insert(ty);
            variants
                .iter()
                .flat_map(|v| &v.fields)
                .copied()
                .collect::<Vec<_>>()
        }
        c::Type::Resource {
            kind: c::ResourceKind::Rc { .. },
            arguments,
        } => arguments.clone(),
        c::Type::Tuple(fields)
        | c::Type::Struct { fields, .. }
        | c::Type::ProcessShape { fields, .. } => fields.clone(),
        _ => vec![],
    };
    for field in fields {
        collect_result_anchors(module, field, anchors, seen);
    }
}

// Exact least mask union, checked coinductively. Reusing a previous finite
// union prevents otherwise identical cyclic graphs from expanding on each pass.
fn union_matches(
    m: &c::Module,
    a: c::TypeId,
    b: c::TypeId,
    out: c::TypeId,
    seen: &mut BTreeSet<(c::TypeId, c::TypeId, c::TypeId)>,
) -> bool {
    if !seen.insert((a, b, out)) {
        return true;
    }
    if m.source_identity(a) != m.source_identity(b)
        || m.source_identity(a) != m.source_identity(out)
    {
        return false;
    }
    if let (
        c::Type::RcAlternative { handles: a, .. },
        c::Type::RcAlternative { handles: b, .. },
        c::Type::RcAlternative { handles: out, .. },
    ) = (&m.types[a.0], &m.types[b.0], &m.types[out.0])
    {
        return a.len() == b.len()
            && a.len() == out.len()
            && a.iter()
                .zip(b)
                .zip(out)
                .all(|((a, b), out)| union_matches(m, *a, *b, *out, seen));
    }
    if matches!(m.types[a.0], c::Type::RcAlternative { .. })
        || matches!(m.types[b.0], c::Type::RcAlternative { .. })
        || matches!(m.types[out.0], c::Type::RcAlternative { .. })
    {
        return false;
    }
    let aliases = matches!(m.types[a.0], c::Type::ProcessAlias { .. })
        || matches!(m.types[b.0], c::Type::ProcessAlias { .. });
    let valid = if aliases {
        if let c::Type::ProcessAlias { payload } = m.types[out.0] {
            union_matches(m, m.process_payload(a), m.process_payload(b), payload, seen)
        } else {
            false
        }
    } else {
        match (&m.types[a.0], &m.types[b.0], &m.types[out.0]) {
            (
                c::Type::Resource {
                    kind: c::ResourceKind::Rc { name: an },
                    arguments: aa,
                },
                c::Type::Resource {
                    kind: c::ResourceKind::Rc { name: bn },
                    arguments: ba,
                },
                c::Type::Resource {
                    kind: c::ResourceKind::Rc { name: cn },
                    arguments: ca,
                },
            ) => {
                an == bn
                    && an == cn
                    && aa.len() == 1
                    && ba.len() == 1
                    && ca.len() == 1
                    && union_matches(m, aa[0], ba[0], ca[0], seen)
            }
            (
                c::Type::Adt { variants: av, .. } | c::Type::OwnedAdt { variants: av, .. },
                c::Type::Adt { variants: bv, .. } | c::Type::OwnedAdt { variants: bv, .. },
                c::Type::Adt { variants: cv, .. } | c::Type::OwnedAdt { variants: cv, .. },
            ) => {
                av.len() == bv.len()
                    && av.len() == cv.len()
                    && av.iter().zip(bv).zip(cv).all(|((a, b), c)| {
                        a.name == b.name
                            && a.name == c.name
                            && a.fields.len() == b.fields.len()
                            && a.fields.len() == c.fields.len()
                            && a.fields
                                .iter()
                                .zip(&b.fields)
                                .zip(&c.fields)
                                .all(|((a, b), c)| union_matches(m, *a, *b, *c, seen))
                    })
            }
            (
                c::Type::Tuple(af)
                | c::Type::Struct { fields: af, .. }
                | c::Type::ProcessShape { fields: af, .. },
                c::Type::Tuple(bf)
                | c::Type::Struct { fields: bf, .. }
                | c::Type::ProcessShape { fields: bf, .. },
                c::Type::Tuple(cf)
                | c::Type::Struct { fields: cf, .. }
                | c::Type::ProcessShape { fields: cf, .. },
            ) => {
                af.len() == bf.len()
                    && af.len() == cf.len()
                    && af
                        .iter()
                        .zip(bf)
                        .zip(cf)
                        .all(|((a, b), c)| union_matches(m, *a, *b, *c, seen))
            }
            _ => a == b && a == out,
        }
    };
    // Keep proved triples for the whole comparison. Re-visiting a DAG branch
    // must not expand all of its recursive paths again. A failed child stops
    // this comparison immediately, so no failed triple can prove a later edge.
    valid
}

fn matching_inputs<'a>(
    module: &c::Module,
    inputs: &'a BTreeMap<Vec<c::TypeId>, c::TypeId>,
    parameters: &[c::TypeId],
) -> Option<&'a Vec<c::TypeId>> {
    inputs.keys().find(|inputs| {
        inputs.len() == parameters.len()
            && inputs
                .iter()
                .zip(parameters)
                .all(|(a, b)| equivalent_graphs(module, *a, *b))
    })
}

/// Exact nominal graph and descriptor-mask equivalence, independent of anchor IDs.
pub(super) fn equivalent_graphs(module: &c::Module, a: c::TypeId, b: c::TypeId) -> bool {
    // These are IDs in the same prepared module, not persisted equivalence
    // results. Reflexivity remains valid when an anchor's fields are updated.
    a == b || union_matches(module, a, a, b, &mut Default::default())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn recursive_mask_equivalence_checks_fields_after_cycle_edges() {
        let mut m = c::Module::default();
        let source = m.intern_type(c::Type::Adt {
            name: "Chain".into(),
            arguments: vec![],
            variants: vec![],
        });
        let rc = m.intern_type(c::Type::Resource {
            kind: c::ResourceKind::Rc { name: "Rc".into() },
            arguments: vec![source],
        });
        let variants = |child| {
            vec![
                c::Variant {
                    name: "end".into(),
                    fields: vec![],
                },
                c::Variant {
                    name: "link".into(),
                    fields: vec![child, child, child],
                },
            ]
        };
        m.types[source.0] = c::Type::Adt {
            name: "Chain".into(),
            arguments: vec![],
            variants: variants(rc),
        };
        let mut graph = |borrow_last: bool| {
            let shell = c::TypeId(m.types.len());
            m.types.push(c::Type::OwnedAdt {
                payload: source,
                variants: vec![],
            });
            let root = m.intern_type(c::Type::Resource {
                kind: c::ResourceKind::Rc { name: "Rc".into() },
                arguments: vec![shell],
            });
            let mut fields = variants(root);
            if borrow_last {
                fields[1].fields[2] = m.process_result(root);
            }
            m.types[shell.0] = c::Type::OwnedAdt {
                payload: source,
                variants: fields,
            };
            root
        };
        let a = graph(false);
        let b = graph(false);
        let conflicting = graph(true);
        assert!(equivalent_graphs(&m, a, b));
        // The first two child edges close cycles. A later alias field must
        // still be inspected; graph memoization cannot manufacture an owner.
        assert!(!equivalent_graphs(&m, a, conflicting));
        assert!(!equivalent_graphs(&m, conflicting, a));
        // An exact numeric match is not necessarily the least equivalent
        // candidate. Keep the old minimum rule even with distinct cyclic IDs.
        let candidates =
            BTreeMap::from([(vec![b], b), (vec![conflicting], conflicting), (vec![a], a)]);
        assert_eq!(matching_inputs(&m, &candidates, &[b]), Some(&vec![a]));
        assert_eq!(
            matching_inputs(&m, &candidates, &[conflicting]),
            Some(&vec![conflicting])
        );
        assert_eq!(matching_inputs(&m, &candidates, &[a, b]), None);
        // Compare all combinations against the original coinductive check,
        // including different masks and duplicate graph representations.
        for left in [source, rc, a, b, conflicting] {
            for right in [source, rc, a, b, conflicting] {
                assert_eq!(
                    equivalent_graphs(&m, left, right),
                    union_matches(&m, left, left, right, &mut Default::default())
                );
            }
        }
    }
}
