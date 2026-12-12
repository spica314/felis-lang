use super::*;
use std::fmt::Write;

fn value(v: ValueId) -> String {
    format!("%{}", v.index)
}
fn values(v: &[ValueId]) -> String {
    v.iter().map(|v| value(*v)).collect::<Vec<_>>().join(", ")
}
fn regions(r: &[RegionId]) -> String {
    format!(
        "end [{}]",
        r.iter()
            .map(|r| format!("r{}", r.index))
            .collect::<Vec<_>>()
            .join(", ")
    )
}
fn edge(e: &Edge) -> String {
    format!(
        "b{}({}) {}",
        e.block.index,
        values(&e.arguments),
        regions(&e.end_regions)
    )
}
fn operation(op: &Operation) -> String {
    match op {
        Operation::RcStorage(v) => format!("rc_storage {}", value(*v)),
        Operation::WidenPayload(v) => format!("widen_payload {}", value(*v)),
        Operation::ProcessRcShare(v) => format!("process_rc_share {}", value(*v)),
        Operation::ProcessRcRead { value: v, clone } => {
            format!("process_rc_read {}, @{}", value(*v), clone.0)
        }
        Operation::ProcessRcRelease { value: v, drop } => {
            format!("process_rc_release {}, @{}", value(*v), drop.0)
        }
        Operation::ProcessVariantTagAt { value: v, path } => {
            format!("process_variant_tag_at {}, {path:?}", value(*v))
        }
        Operation::ProcessVariantUnpack { value: v, variant } => {
            format!("process_variant_unpack {}, {variant}", value(*v))
        }
        Operation::ProcessVariant { variant, fields } => {
            format!("process_variant {variant}({})", values(fields))
        }
        Operation::RcAlternativeRemap { value: v, cases } => {
            format!("rc_alternative_remap {} {cases:?}", value(*v))
        }
        Operation::RcAlternativeRelease(v) => format!("rc_alternative_release {}", value(*v)),
        Operation::RcAlternative(v) => format!("rc_alternative {}", value(*v)),
        Operation::ProcessBind(v) => format!("process_bind {}", value(*v)),
        Operation::ProcessArray {
            intrinsic,
            arguments,
        } => format!("process_array #{}({})", intrinsic.0, values(arguments)),
        Operation::ProcessCuda {
            intrinsic,
            arguments,
        } => format!("process_cuda #{}({})", intrinsic.0, values(arguments)),
        Operation::ProcessIo {
            intrinsic,
            arguments,
        } => format!("process_io #{}({})", intrinsic.0, values(arguments)),
        Operation::ProcessAggregate(v) => format!("process_aggregate ({})", values(v)),
        Operation::ProcessProject { aggregate, field } => {
            format!("process_project {}, {field}", value(*aggregate))
        }
        Operation::StaticData(id) => format!("static_data d{}", id.0),
        Operation::StaticBytesLen(v) => format!("static_bytes_len {}", value(*v)),
        Operation::StaticBytesGet { bytes, index } => {
            format!("static_bytes_get {}, {}", value(*bytes), value(*index))
        }
        Operation::Constant(c) => format!("const c{}", c.0),
        Operation::Binary { op, lhs, rhs } => format!("{op:?} {}, {}", value(*lhs), value(*rhs)),
        Operation::Compare { op, lhs, rhs } => {
            format!("cmp.{op:?} {}, {}", value(*lhs), value(*rhs))
        }
        Operation::Sqrt(v) => format!("sqrt {}", value(*v)),
        Operation::Convert(v) => format!("convert {}", value(*v)),
        Operation::Bitcast(v) => format!("bitcast {}", value(*v)),
        Operation::Variant { variant, fields } => format!("variant {variant} ({})", values(fields)),
        Operation::VariantPeek { value: v, variant } => {
            format!("variant_peek {} {variant}", value(*v))
        }
        Operation::CopyAt { value: v, path } => {
            format!("copy_at {} {path:?}", value(*v))
        }
        Operation::VariantTagAt { value: v, path } => {
            format!("variant_tag_at {} {path:?}", value(*v))
        }
        Operation::VariantTag(v) => format!("variant_tag {}", value(*v)),
        Operation::VariantUnpack { value: v, variant } => {
            format!("variant_unpack {}, {variant}", value(*v))
        }
        Operation::CloneView(v) => format!("clone_view {}", value(*v)),
        Operation::ViewProject { view, field } => format!("view_project {}, {field}", value(*view)),
        Operation::ViewVariantTag(v) => format!("view_variant_tag {}", value(*v)),
        Operation::ViewVariantField {
            view,
            variant,
            field,
        } => format!("view_variant_field {}, {variant}, {field}", value(*view)),
        Operation::RcNew {
            payload,
            clone,
            drop,
        } => {
            format!(
                "rc_new {} clone=@{} drop=@{}",
                value(*payload),
                clone.0,
                drop.0
            )
        }
        Operation::RcShare(v) => format!("rc_share {}", value(*v)),
        Operation::RcRead { value: v, clone } => {
            format!("rc_read {} clone=@{}", value(*v), clone.0)
        }
        Operation::RcRelease { value: v, drop } => {
            format!("rc_release {} drop=@{}", value(*v), drop.0)
        }
        Operation::Aggregate(v) => format!("aggregate ({})", values(v)),
        Operation::Project { aggregate, field } => {
            format!("project {}, {field}", value(*aggregate))
        }
        Operation::Call {
            function,
            arguments,
        } => format!("call @{}({})", function.0, values(arguments)),
        Operation::Intrinsic {
            intrinsic,
            arguments,
        } => format!("intrinsic #{}({})", intrinsic.0, values(arguments)),
        Operation::LocalAllocInit { region, initial } => {
            format!("local_alloc_init r{}, {}", region.index, value(*initial))
        }
        Operation::Load(v) => format!("load {}", value(*v)),
        Operation::Store {
            reference,
            value: v,
        } => format!("store {}, {}", value(*reference), value(*v)),
    }
}
impl VerifiedModule<'_> {
    /// Debugging format only: deterministic for the same module, not an interchange ABI.
    pub fn dump(&self) -> String {
        let m = self.module();
        let mut out = String::new();
        if m.heap_syscall_failure != HeapSyscallFailure::Trap {
            writeln!(out, "heap_syscall_failure {:?}", m.heap_syscall_failure).unwrap();
        }
        for (i, t) in m.types.iter().enumerate() {
            writeln!(out, "type t{i} = {t:?}").unwrap();
        }
        for (i, c) in m.constants.iter().enumerate() {
            match c {
                Constant::F32Bits(bits) => {
                    writeln!(out, "const c{i} = f32.bits 0x{bits:08x}").unwrap()
                }
                _ => writeln!(out, "const c{i} = {c:?}").unwrap(),
            }
        }
        for (i, d) in m.intrinsics.iter().enumerate() {
            writeln!(
                out,
                "intrinsic #{i} {:?}::{:?} {:?} -> t{} targets={:?} effects={:?} constraints={:?}",
                d.namespace,
                d.name,
                d.signature.parameters,
                d.signature.result.0,
                d.targets,
                d.effects,
                d.constraints
            )
            .unwrap();
        }
        for (i, f) in m.functions.iter().enumerate() {
            writeln!(
                out,
                "fn @{i} {:?} {:?} -> t{} [{:?}, {:?}] entry=b{} {{",
                f.name,
                f.signature.parameters,
                f.signature.result.0,
                f.target,
                f.target.numeric_profile(),
                f.entry.index
            )
            .unwrap();
            for (i, r) in f.regions.iter().enumerate() {
                writeln!(out, "  region r{i}: t{} {:?}", r.ty.0, r.origin).unwrap();
            }
            for (i, b) in f.blocks.iter().enumerate() {
                let params = b
                    .parameters
                    .iter()
                    .map(|v| format!("{}: t{}", value(v.id), v.ty.0))
                    .collect::<Vec<_>>()
                    .join(", ");
                writeln!(out, "b{i}({params}):").unwrap();
                for ins in &b.instructions {
                    writeln!(
                        out,
                        "  {}: t{} = {}",
                        value(ins.result.id),
                        ins.result.ty.0,
                        operation(&ins.operation)
                    )
                    .unwrap();
                }
                let term = match b.terminator.as_ref().unwrap() {
                    Terminator::Trap { end_regions } => format!("trap {}", regions(end_regions)),
                    Terminator::Br(e) => format!("br {}", edge(e)),
                    Terminator::CondBr { condition, yes, no } => {
                        format!("cond_br {}, {}, {}", value(*condition), edge(yes), edge(no))
                    }
                    Terminator::Return {
                        value: v,
                        end_regions,
                    } => format!("return {} {}", value(*v), regions(end_regions)),
                    Terminator::CallNever {
                        function,
                        arguments,
                        end_regions,
                    } => format!(
                        "call_never @{}({}) {}",
                        function.0,
                        values(arguments),
                        regions(end_regions)
                    ),
                    Terminator::NonReturning {
                        intrinsic,
                        arguments,
                        end_regions,
                    } => format!(
                        "noreturn #{}({}) {}",
                        intrinsic.0,
                        values(arguments),
                        regions(end_regions)
                    ),
                };
                writeln!(out, "  {term}").unwrap();
            }
            writeln!(out, "}}").unwrap();
        }
        out
    }
}
