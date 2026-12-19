//! Module storage and the core type graph's owning module container.
use super::*;

/// Failure boundary for heap shells (Rc, ADT and immortal payloads).
/// Array contracts retain their own trap semantics independently.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum HeapSyscallFailure {
    #[default]
    Trap,
    Exit(i32),
}

#[derive(Debug, Clone, Default)]
pub struct Module {
    pub source_map: SourceMap,
    pub payload_callback_types: std::collections::BTreeMap<FunctionId, TypeId>,
    pub source_contexts: std::collections::BTreeMap<usize, String>,
    pub source_type_argument_counts: std::collections::BTreeMap<(usize, usize), usize>,
    pub source_node_counts: std::collections::BTreeMap<usize, usize>,
    pub source_node_links: std::collections::BTreeMap<SourceSubject, SourceSubject>,
    pub source_origins: std::collections::BTreeMap<SourceSubject, SourceOrigin>,
    pub heap_syscall_failure: HeapSyscallFailure,
    /// Verified type-specialized release callbacks for CPU Rc array slots.
    pub array_element_drops: std::collections::BTreeMap<TypeId, FunctionId>,
    pub types: Vec<Type>,
    pub constants: Vec<Constant>,
    pub intrinsics: Vec<Intrinsic>,
    pub functions: Vec<Function>,
}
