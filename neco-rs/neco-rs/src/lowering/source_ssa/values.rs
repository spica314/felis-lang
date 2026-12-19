//! Frontend value handles, snapshots, and their SSA materialization.
use super::*;

// Logical frontend value handles survive CFG edges. Every live linear
// temporary, including an earlier argument/tuple element, is transferred.
// Only the mapping to SSA ValueIds changes on entering another block.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct RuntimeValueId(pub(super) usize);

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct MetadataId(pub(super) usize);
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct EvidenceId(pub(super) usize);
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct DeferredId(pub(super) usize);
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct AggregateId(pub(super) usize);
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct VariantId(pub(super) usize);

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) enum V {
    Runtime(RuntimeValueId),
    Metadata(MetadataId),
    Evidence(EvidenceId),
    Deferred(DeferredId),
    Aggregate(AggregateId),
    Variant(VariantId),
}
impl V {
    pub(super) fn runtime(self) -> Result<RuntimeValueId> {
        match self {
            V::Runtime(id) => Ok(id),
            _ => Err(error(
                "frontend value must be materialized before runtime use",
            )),
        }
    }
}
pub(super) type Env = HashMap<String, V>;

#[derive(Clone)]
pub(super) struct State {
    pub(super) values: Vec<c::Value>,
    pub(super) live: BTreeSet<V>,
}

impl Emitter<'_> {
    pub(super) fn safe_snapshot(&self, value: V) -> bool {
        let V::Deferred(index) = value else {
            return matches!(value, V::Runtime(_))
                && !matches!(
                    self.module.types[self.value(value).ty.0],
                    c::Type::ProcessAlias { .. }
                );
        };
        let (prepared, node, env) = &self.deferred[index.0];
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
    pub(super) fn safe_metadata_snapshot(&self, value: V) -> bool {
        match value {
            V::Metadata(_) | V::Evidence(_) => true,
            V::Aggregate(index) => self.aggregates[index.0]
                .1
                .iter()
                .all(|v| self.safe_metadata_snapshot(*v)),
            V::Variant(index) => self.variants[index.0]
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
    pub(super) fn force(&mut self, value: V) -> Result<V> {
        if let V::Deferred(id) = value {
            let (prepared, node, mut env) = self.deferred[id.0].clone();
            let before = self.prepared;
            self.prepared = prepared;
            let result = self.node(node, &mut env);
            self.prepared = before;
            result?.ok_or_else(|| error("deferred scalar cannot terminate"))
        } else {
            Ok(value)
        }
    }
    pub(super) fn metadata_value(&mut self, value: ConcreteType) -> V {
        let id = self.metadata.len();
        self.metadata.push(value);
        V::Metadata(MetadataId(id))
    }
    pub(super) fn restore(&mut self, before: &State) {
        let mut restored = before.clone();
        restored
            .values
            .extend(self.state.values.iter().skip(before.values.len()).cloned());
        self.state = restored;
    }
    pub(super) fn value(&self, v: V) -> c::Value {
        self.ssa_value(v.runtime().expect("expected materialized source value"))
    }
    pub(super) fn ssa_value(&self, id: RuntimeValueId) -> c::Value {
        self.state.values[id.0].clone()
    }
    pub(super) fn raw_value(&mut self, ty: c::TypeId) -> c::Value {
        let id = c::ValueId {
            function: self.function,
            index: self.next_value,
        };
        self.next_value += 1;
        c::Value { id, ty }
    }
    pub(super) fn logical(&mut self, value: c::Value) -> V {
        let v = V::Runtime(RuntimeValueId(self.state.values.len()));
        if self.module.ownership(value.ty) == c::Ownership::Linear {
            self.state.live.insert(v);
        }
        self.state.values.push(value);
        v
    }
    pub(super) fn block(&mut self, types: &[c::TypeId]) -> (c::BlockId, Vec<V>) {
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
    pub(super) fn append_raw(&mut self, ty: c::TypeId, operation: c::Operation) -> Result<V> {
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
    pub(super) fn consume(&mut self, v: V) -> Result<c::ValueId> {
        let value = self.ssa_value(v.runtime()?);
        if self.module.ownership(value.ty) == c::Ownership::Linear && !self.state.live.remove(&v) {
            return Err(error("source owner already consumed"));
        }
        Ok(value.id)
    }
}
