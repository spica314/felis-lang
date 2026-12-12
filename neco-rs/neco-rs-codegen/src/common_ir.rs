//! Direct typed SSA/CFG emission with CPU-only storage and no source IR adapter.
use std::collections::{BTreeMap, HashMap};

#[derive(Clone, Copy, Debug)]
enum CodeTarget {
    Function(c::FunctionId),
    RcDrop(c::FunctionId),
}

use super::{
    AddressTarget, CODE_VIRTUAL_ADDRESS, ImageRelocation, emit_address, emit_frame_prologue,
    emit_jump_placeholder, patch_jumps_to, patch_jumps_to_current,
};
use crate::core_ir as c;
use crate::{Error, Result};

mod arrays;
mod cuda;
mod instructions;
mod intrinsics;
mod io;
mod layout;
mod machine;
mod rc;

use arrays::{
    array_address, array_copy, array_drop_slot, array_element, array_free, array_new, array_prefix,
    array_range_address, array_rc_element, array_rc_scan, array_retain, array_slots,
};
use cuda::cuda_instruction;
use instructions::{instruction, rc_positive, view_offset};
use intrinsics::intrinsic_instruction;
use io::io_instruction;
use layout::{FunctionLayout, allocate, layout, region_words};
use machine::{
    binary, binary_with_accumulator, call, call_target, compare, convert, copy, edge, float_bits,
    float_load, heap_syscall_check, load, memory, memory_store, mmap, mmap_with_failure,
    register_arithmetic, require, store,
};
use rc::{rc_instruction, rc_read_instruction, rc_release_instruction};

#[derive(Clone, Copy)]
enum Scalar {
    I32,
    I64,
    U32,
    U64,
    F32,
    U8,
    Bool,
    Pointer,
}
#[derive(Clone, Copy)]
struct Slot {
    offset: i32,
    kind: Scalar,
}
#[derive(Clone)]
enum Place {
    Unit,
    Scalar(Slot),
    Aggregate(Vec<Place>),
}
impl Place {
    fn leaves(&self) -> Vec<Slot> {
        match self {
            Self::Unit => vec![],
            Self::Scalar(s) => vec![*s],
            Self::Aggregate(fields) => fields.iter().flat_map(Self::leaves).collect(),
        }
    }
    fn scalar(&self) -> Slot {
        let Self::Scalar(s) = self else {
            unreachable!("verified scalar")
        };
        *s
    }
}
/// All leaves and region words use qwords. Width is retained for loads/stores,
/// arithmetic and conversion; padding bits never participate in scalar operations.
#[derive(Default)]
struct Frame {
    bytes: i32,
}
impl Frame {
    fn slot(&mut self, kind: Scalar) -> Result<Slot> {
        self.bytes = self
            .bytes
            .checked_add(8)
            .ok_or_else(|| unsupported("stack frame exceeds i32 offsets"))?;
        Ok(Slot {
            offset: -self.bytes,
            kind,
        })
    }
    fn size(&self) -> usize {
        (self.bytes as usize).next_multiple_of(16)
    }
}
fn unsupported(s: impl Into<String>) -> Error {
    Error(format!("common IR CPU backend: {}", s.into()))
}
// Byte offsets in these fixup streams refer to this emitted code buffer.
struct CodeOutput<'a> {
    code: &'a mut Vec<u8>,
    calls: &'a mut Vec<(usize, CodeTarget)>,
    external_calls: &'a mut Vec<super::ExternalCall>,
    relocations: &'a mut Vec<ImageRelocation>,
}

/// A byte image is the artifact/driver boundary shared with the direct native
/// ELF writer. It carries no source AST, old operations or CPU expression IR.
pub fn image(
    verified: &c::VerifiedModule<'_>,
    entry: c::FunctionId,
    artifacts: &c::StaticData,
    entry_abi: super::EntryAbi,
) -> Result<super::ProgramImage> {
    image_with_ranges(verified, entry, artifacts, entry_abi, None)
}

/// Optional ranges use final code-segment offsets; all fixups preserve byte lengths.
pub fn image_with_ranges(
    verified: &c::VerifiedModule<'_>,
    entry: c::FunctionId,
    artifacts: &c::StaticData,
    entry_abi: super::EntryAbi,
    ranges: Option<&mut Vec<crate::CodeRange>>,
) -> Result<super::ProgramImage> {
    let owned = verified
        .verify_ownership()
        .map_err(|e| unsupported(e.to_string()))?;
    image_owned(&owned, entry, artifacts, entry_abi, ranges)
}

/// Emit a CPU image after structural and linear ownership verification.
pub fn image_owned(
    verified: &c::OwnedVerifiedModule<'_>,
    entry: c::FunctionId,
    artifacts: &c::StaticData,
    entry_abi: super::EntryAbi,
    mut ranges: Option<&mut Vec<crate::CodeRange>>,
) -> Result<super::ProgramImage> {
    let mut record = |subject, reason, start, end| {
        if let Some(ranges) = &mut ranges {
            ranges.push(crate::CodeRange {
                subject,
                reason,
                offset: start,
                length: end - start,
            });
        }
    };
    let m = verified.module();
    // Validate every reference before emission, including unreachable function
    // bodies. An absent artifact never produces a fabricated zero pointer.
    for i in m
        .functions
        .iter()
        .flat_map(|f| &f.blocks)
        .flat_map(|b| &b.instructions)
    {
        if let c::Operation::StaticData(id) = i.operation {
            artifacts
                .get(id)
                .ok_or_else(|| unsupported("missing static data artifact"))?;
        }
    }
    let mut static_bytes = vec![];
    let mut data = vec![];
    for bytes in artifacts.entries() {
        let address = static_bytes.len() as u64;
        let length = i32::try_from(bytes.len())
            .map_err(|_| unsupported("static bytes length exceeds i32"))?;
        data.push((address, length));
        let size = bytes
            .len()
            .checked_add(1)
            .ok_or_else(|| unsupported("static data size overflow"))?;
        static_bytes
            .try_reserve(size)
            .map_err(|_| unsupported("static data allocation failed"))?;
        static_bytes.extend_from_slice(bytes);
        static_bytes.push(0);
    }
    let f = m
        .functions
        .get(entry.0)
        .ok_or_else(|| unsupported("unknown entry function"))?;
    if f.target != c::Target::Cpu
        || !f.signature.parameters.is_empty()
        || m.types[f.signature.result.0] != c::Type::I32
    {
        return Err(unsupported(
            "entry must be a CPU function with no parameters and i32 result",
        ));
    }
    if entry_abi == super::EntryAbi::KernelStart
        && m.intrinsics
            .iter()
            .any(|i| c::decode_cuda_intrinsic(i).is_some() && i.effects.external)
    {
        return Err(unsupported(
            "CUDA imports require libc-start artifact emission",
        ));
    }
    let requires_argv = m.intrinsics.iter().any(|i| {
        c::is_arena_identity(i)
            || matches!(
                c::decode_io_intrinsic(i),
                Some((c::IoIntrinsic::ArgCount | c::IoIntrinsic::ArgCopy, _))
            )
    });
    let mut layouts = vec![];
    let mut frame_sizes = vec![];
    for f in &m.functions {
        if f.target != c::Target::Cpu {
            return Err(unsupported("PTX functions are not supported"));
        }
        let mut frame = Frame::default();
        layouts.push(layout(m, f, &mut frame)?);
        if frame.size() > i32::MAX as usize {
            return Err(unsupported("aligned stack frame exceeds i32 size"));
        }
        frame_sizes.push(frame.size());
    }
    let mut frame = Frame::default();
    let result = frame.slot(Scalar::I32)?;
    if frame.size() > i32::MAX as usize {
        return Err(unsupported("aligned stack frame exceeds i32 size"));
    }
    let mut code = vec![];
    let mut relocations = vec![];
    if requires_argv {
        super::emit_argv_global_init(&mut code, &mut relocations, entry_abi);
    }
    if entry_abi == super::EntryAbi::LibcMain {
        code.extend_from_slice(&[0x53, 0x41, 0x54, 0x41, 0x55]);
    }
    emit_frame_prologue(frame.size(), &mut code);
    if entry_abi == super::EntryAbi::LibcMain {
        code.extend_from_slice(&[0x49, 0x89, 0xec]);
    } // r12 = root main frame
    let mut calls = vec![];
    let mut external_calls = vec![];
    call(entry, &[], &[result], &mut code, &mut calls)?;
    load(result, &mut code);
    match entry_abi {
        super::EntryAbi::KernelStart => {
            code.extend_from_slice(&[0x89, 0xc7, 0xb8, 60, 0, 0, 0, 0x0f, 0x05])
        }
        super::EntryAbi::LibcMain => {
            code.extend_from_slice(&[0xc9, 0x41, 0x5d, 0x41, 0x5c, 0x5b, 0xc3])
        }
    }
    record(None, Some("startup shim"), 0, code.len());
    let mut function_labels = vec![];
    for (function_index, ((f, l), size)) in m
        .functions
        .iter()
        .zip(&layouts)
        .zip(frame_sizes)
        .enumerate()
    {
        let function = c::FunctionId(function_index);
        let prologue_start = code.len();
        function_labels.push(code.len());
        emit_frame_prologue(size, &mut code);
        let params = f.blocks[f.entry.index]
            .parameters
            .iter()
            .flat_map(|v| l.values[&v.id].leaves())
            .collect::<Vec<_>>();
        // Never callees have no result-pointer argument at all.
        let parameter_base = if m.types[f.signature.result.0] == c::Type::Never {
            16
        } else {
            24
        };
        for (index, dest) in params.iter().enumerate() {
            memory(
                &[0x48, 0x8b, 0x85],
                (parameter_base + index * 8) as i32,
                &mut code,
            );
            store(*dest, &mut code);
        }
        code.push(0xe9);
        let mut patches = vec![(emit_jump_placeholder(&mut code), f.entry.index)];
        let mut labels = vec![];
        record(
            Some(c::SourceSubject::Function(function)),
            Some("function prologue and parameter transfer"),
            prologue_start,
            code.len(),
        );
        for (block_index, b) in f.blocks.iter().enumerate() {
            let block = c::BlockId {
                function,
                index: block_index,
            };
            labels.push(code.len());
            let mut accumulator = None;
            for (index, i) in b.instructions.iter().enumerate() {
                let start = code.len();
                let keep_accumulator = l.register_results.contains(&i.result.id);
                instruction(
                    m,
                    i,
                    l,
                    &data,
                    accumulator,
                    keep_accumulator,
                    CodeOutput {
                        code: &mut code,
                        calls: &mut calls,
                        external_calls: &mut external_calls,
                        relocations: &mut relocations,
                    },
                )?;
                accumulator = keep_accumulator.then_some(i.result.id);
                record(
                    Some(c::SourceSubject::Instruction(block, index)),
                    match &i.operation {
                        c::Operation::Call { .. } => Some("call ABI"),
                        c::Operation::Intrinsic { .. }
                        | c::Operation::ProcessArray { .. }
                        | c::Operation::ProcessIo { .. }
                        | c::Operation::ProcessCuda { .. } => {
                            Some("intrinsic checks and ABI expansion")
                        }
                        _ => None,
                    },
                    start,
                    code.len(),
                );
            }
            let terminator_start = code.len();
            match b.terminator.as_ref().expect("verified terminator") {
                c::Terminator::Trap { .. } => code.extend_from_slice(&[0x0f, 0x0b]),
                c::Terminator::Br(e) => {
                    let start = code.len();
                    edge(e, f, l, &mut code, &mut patches);
                    record(
                        Some(c::SourceSubject::Edge(block, 0)),
                        Some("edge parallel copies"),
                        start,
                        code.len(),
                    );
                }
                c::Terminator::CondBr { condition, yes, no } => {
                    load(l.values[condition].scalar(), &mut code);
                    code.extend_from_slice(&[0x84, 0xc0, 0x0f, 0x84]);
                    let false_patch = emit_jump_placeholder(&mut code);
                    let yes_start = code.len();
                    edge(yes, f, l, &mut code, &mut patches);
                    record(
                        Some(c::SourceSubject::Edge(block, 0)),
                        Some("edge parallel copies"),
                        yes_start,
                        code.len(),
                    );
                    patch_jumps_to_current(&[false_patch], &mut code);
                    let no_start = code.len();
                    edge(no, f, l, &mut code, &mut patches);
                    record(
                        Some(c::SourceSubject::Edge(block, 1)),
                        Some("edge parallel copies"),
                        no_start,
                        code.len(),
                    );
                }
                c::Terminator::Return { value, .. } => {
                    for (index, leaf) in l.values[value].leaves().iter().enumerate() {
                        load(*leaf, &mut code);
                        code.extend_from_slice(&[0x4c, 0x8b, 0x5d, 0x10]);
                        memory(&[0x49, 0x89, 0x83], (index * 8) as i32, &mut code);
                    }
                    code.extend_from_slice(&[0xc9, 0xc3]);
                }
                c::Terminator::CallNever {
                    function,
                    arguments,
                    ..
                } => {
                    let args = arguments
                        .iter()
                        .flat_map(|id| l.values[id].leaves())
                        .collect::<Vec<_>>();
                    // Never calls pass arguments only, with no result slot/pointer.
                    let padding = args.len() % 2;
                    if padding != 0 {
                        code.extend_from_slice(&[0x48, 0x83, 0xec, 8]);
                    }
                    for arg in args.iter().rev() {
                        load(*arg, &mut code);
                        code.push(0x50);
                    }
                    code.push(0xe8);
                    calls.push((
                        emit_jump_placeholder(&mut code),
                        CodeTarget::Function(*function),
                    ));
                    // A corrupted callee returning violates its verified contract.
                    code.extend_from_slice(&[0x0f, 0x0b]);
                }
                c::Terminator::NonReturning {
                    intrinsic,
                    arguments,
                    ..
                } => {
                    match c::decode_io_intrinsic(&m.intrinsics[intrinsic.0]) {
                        Some((c::IoIntrinsic::Exit, None)) => {
                            load(l.values[&arguments[0]].scalar(), &mut code)
                        }
                        Some((c::IoIntrinsic::Panic, Some(buffer))) => {
                            let message = &l.values[&arguments[0]];
                            if m.types[buffer.0] == c::Type::StaticBytes {
                                let (pointer, length) = array_slots(message);
                                load(pointer, &mut code);
                                code.extend_from_slice(&[0x48, 0x89, 0xc6]);
                                load(length, &mut code);
                                code.extend_from_slice(&[0x89, 0xc2]);
                            } else {
                                load(message.scalar(), &mut code);
                                code.extend_from_slice(&[0x48, 0x85, 0xc0]);
                                require(&mut code, 0x75);
                                code.extend_from_slice(&[0x83, 0x38, 0]);
                                require(&mut code, 0x74);
                                code.extend_from_slice(&[0x48, 0x8b, 0x40, 8, 0x48, 0x85, 0xc0]);
                                require(&mut code, 0x75);
                                code.extend_from_slice(&[0x83, 0x38, 0]);
                                require(&mut code, 0x74);
                                code.extend_from_slice(&[0x8b, 0x50, 24, 0x85, 0xd2]);
                                require(&mut code, 0x79);
                                code.extend_from_slice(&[0x3b, 0x50, 16]);
                                require(&mut code, 0x76);
                                code.extend_from_slice(&[0x48, 0x8b, 0x70, 8]);
                            }
                            code.extend_from_slice(&[
                                0xbf, 2, 0, 0, 0, 0xb8, 1, 0, 0, 0, 0x0f, 0x05, 0xb8, 101, 0, 0, 0,
                            ]);
                        }
                        _ => return Err(unsupported("non-returning intrinsics are not connected")),
                    }
                    match entry_abi {
                        super::EntryAbi::KernelStart => code.extend_from_slice(&[
                            0x89, 0xc7, 0xb8, 60, 0, 0, 0, 0x0f, 0x05, 0x0f, 0x0b,
                        ]),
                        // A source exit returns from main even when reached in a
                        // nested source call. r12 is reserved from core emission.
                        super::EntryAbi::LibcMain => code.extend_from_slice(&[
                            0x4c, 0x89, 0xe5, 0xc9, 0x41, 0x5d, 0x41, 0x5c, 0x5b, 0xc3,
                        ]),
                    }
                }
            }
            record(
                Some(c::SourceSubject::Terminator(block)),
                None,
                terminator_start,
                code.len(),
            );
        }
        for (patch, block) in patches {
            patch_jumps_to(&[patch], labels[block], &mut code);
        }
    }
    let drops = calls
        .iter()
        .filter_map(|(_, target)| match target {
            CodeTarget::RcDrop(id) => Some(*id),
            _ => None,
        })
        .collect::<std::collections::BTreeSet<_>>();
    let mut drop_labels = BTreeMap::new();
    for drop in drops {
        let start = code.len();
        drop_labels.insert(drop, code.len());
        let mut frame = Frame::default();
        let pointer = frame.slot(Scalar::Pointer)?;
        let payload = allocate(m, m.functions[drop.0].signature.parameters[0], &mut frame)?;
        if frame.size() > i32::MAX as usize {
            return Err(unsupported("Rc drop-view stack frame exceeds i32 size"));
        }
        emit_frame_prologue(frame.size(), &mut code);
        memory(&[0x48, 0x8b, 0x85], 24, &mut code);
        store(pointer, &mut code);
        for (index, leaf) in payload.leaves().iter().enumerate() {
            load(pointer, &mut code);
            memory(&[0x48, 0x8b, 0x80], (index * 8) as i32, &mut code);
            store(*leaf, &mut code);
        }
        call(drop, &payload.leaves(), &[], &mut code, &mut calls)?;
        code.extend_from_slice(&[0xc9, 0xc3]);
        record(
            Some(c::SourceSubject::Function(drop)),
            Some("Rc drop ABI view"),
            start,
            code.len(),
        );
    }
    for (patch, target) in calls {
        let label = match target {
            CodeTarget::Function(function) => function_labels[function.0],
            CodeTarget::RcDrop(function) => drop_labels[&function],
        };
        patch_jumps_to(&[patch], label, &mut code);
    }
    if code.len() > i32::MAX as usize {
        return Err(unsupported(
            "generated code exceeds signed 32-bit relative reference range",
        ));
    }
    Ok(super::ProgramImage {
        code,
        data: static_bytes,
        requires_argv,
        external_calls,
        code_virtual_address: CODE_VIRTUAL_ADDRESS,
        relocations,
    })
}

#[cfg(test)]
mod local_storage_tests {
    use super::machine::edge_copies;
    use super::*;

    #[test]
    fn edge_copies_capture_dependencies_but_directly_copy_disjoint_slots() {
        let slot = |offset, kind| Slot { offset, kind };
        let a = slot(-8, Scalar::I32);
        let b = slot(-16, Scalar::I32);
        let x = slot(-24, Scalar::I32);
        let y = slot(-32, Scalar::I32);
        let t = slot(-40, Scalar::I32);
        let u = slot(-48, Scalar::I32);
        let emit = |copies: &[(Slot, Slot, Slot)]| {
            let mut code = vec![];
            edge_copies(copies, &mut code);
            code
        };
        let mut direct = vec![];
        load(a, &mut direct);
        store(x, &mut direct);
        load(a, &mut direct); // Fanout reads the same source twice.
        store(y, &mut direct);
        assert_eq!(emit(&[(a, t, x), (a, u, y)]), direct);
        for copies in [vec![(a, t, b), (b, u, a)], vec![(a, t, b), (b, u, x)]] {
            let mut captured = vec![];
            for (source, tmp, _) in &copies {
                load(*source, &mut captured);
                store(*tmp, &mut captured);
            }
            for (_, tmp, dest) in &copies {
                load(*tmp, &mut captured);
                store(*dest, &mut captured);
            }
            assert_eq!(
                emit(&copies),
                captured,
                "swap and chain must retain capture"
            );
        }
        assert!(emit(&[]).is_empty());
        for kind in [
            Scalar::I64,
            Scalar::U32,
            Scalar::U64,
            Scalar::F32,
            Scalar::U8,
            Scalar::Bool,
            Scalar::Pointer,
        ] {
            let source = slot(-8, kind);
            let dest = slot(-16, kind);
            let tmp = slot(-24, kind);
            let mut expected = vec![];
            load(source, &mut expected);
            store(dest, &mut expected);
            assert_eq!(emit(&[(source, tmp, dest)]), expected);
        }
    }

    #[test]
    fn local_structural_views_share_slots_but_parameters_and_cross_block_views_do_not() {
        let mut m = c::Module::default();
        let int = m.intern_type(c::Type::I32);
        let tuple = m.intern_type(c::Type::Tuple(vec![int]));
        let constant = m.constant(c::Constant::I32(7));
        let f = m.function(
            "structural-storage",
            c::Signature {
                parameters: vec![tuple],
                result: int,
            },
            c::Target::Cpu,
        );
        let origin = || c::Origin::generated("CPU local storage test");
        let mut b = c::FunctionBuilder::new(&mut m, f).unwrap();
        let entry = b.block(&[tuple], origin()).unwrap();
        let next = b.block(&[], origin()).unwrap();
        let parameter = b.parameters(entry).unwrap()[0];
        let value = b
            .append(entry, int, c::Operation::Constant(constant), origin())
            .unwrap();
        let packed = b
            .append(entry, tuple, c::Operation::Aggregate(vec![value]), origin())
            .unwrap();
        let projected = b
            .append(
                entry,
                int,
                c::Operation::Project {
                    aggregate: packed,
                    field: 0,
                },
                origin(),
            )
            .unwrap();
        let snapshot = b
            .append(
                entry,
                int,
                c::Operation::Project {
                    aggregate: parameter,
                    field: 0,
                },
                origin(),
            )
            .unwrap();
        b.terminate(
            entry,
            c::Terminator::Br(c::Edge {
                block: next,
                arguments: vec![],
                end_regions: vec![],
            }),
        )
        .unwrap();
        let cross_block = b
            .append(
                next,
                int,
                c::Operation::Project {
                    aggregate: packed,
                    field: 0,
                },
                origin(),
            )
            .unwrap();
        b.terminate(
            next,
            c::Terminator::Return {
                value: cross_block,
                end_regions: vec![],
            },
        )
        .unwrap();
        c::verify(&m).unwrap();
        let mut frame = Frame::default();
        let l = layout(&m, &m.functions[f.0], &mut frame).unwrap();
        let slot = |id| l.values[&id].leaves()[0].offset;
        assert_eq!(slot(value), slot(packed));
        assert_eq!(slot(value), slot(projected));
        assert_ne!(slot(parameter), slot(snapshot));
        assert_ne!(slot(packed), slot(cross_block));
        let mut code = vec![];
        copy(&l.values[&packed], &l.values[&projected], &mut code);
        assert!(code.is_empty(), "structural view must not emit a self-copy");
        copy(&l.values[&parameter], &l.values[&snapshot], &mut code);
        assert!(!code.is_empty(), "parameter snapshot must retain a copy");
    }
    #[test]
    fn owner_forwarding_confines_parameters_and_preserves_escaped_snapshots() {
        // Whole-block rejection deliberately includes an unrelated scalar escape,
        // not just a direct use of the owner-return tuple.
        for mode in [
            "return",
            "edge",
            "tuple_escape",
            "view_escape",
            "scalar_escape",
            "foreign_parameter",
        ] {
            let mut m = c::Module::default();
            let int = m.intern_type(c::Type::I32);
            let array = m.intern_type(c::Type::Resource {
                kind: c::ResourceKind::ArrayVl,
                arguments: vec![int],
            });
            let len = m
                .owned_array_intrinsic(c::ArrayIntrinsic::Len, array, int)
                .unwrap();
            let pair = m.intrinsics[len.0].signature.result;
            let zero = m.constant(c::Constant::I32(0));
            let f = m.function(
                "owner-forwarding",
                c::Signature {
                    parameters: vec![array],
                    result: array,
                },
                c::Target::Cpu,
            );
            let origin = || c::Origin::generated("CPU owner forwarding boundary");
            let mut b = c::FunctionBuilder::new(&mut m, f).unwrap();
            let entry = b.block(&[array], origin()).unwrap();
            let next = if mode == "return" {
                entry
            } else {
                b.block(&if mode == "edge" { vec![array] } else { vec![] }, origin())
                    .unwrap()
            };
            let parameter = b.parameters(entry).unwrap()[0];
            let target = if mode == "foreign_parameter" {
                next
            } else {
                entry
            };
            let read = b
                .append(
                    target,
                    pair,
                    c::Operation::Intrinsic {
                        intrinsic: len,
                        arguments: vec![parameter],
                    },
                    origin(),
                )
                .unwrap();
            let owner = b
                .append(
                    target,
                    array,
                    c::Operation::Project {
                        aggregate: read,
                        field: 0,
                    },
                    origin(),
                )
                .unwrap();
            let scalar = b
                .append(entry, int, c::Operation::Constant(zero), origin())
                .unwrap();
            if mode == "return" {
                b.terminate(
                    entry,
                    c::Terminator::Return {
                        value: owner,
                        end_regions: vec![],
                    },
                )
                .unwrap();
            } else {
                b.terminate(
                    entry,
                    c::Terminator::Br(c::Edge {
                        block: next,
                        arguments: if mode == "edge" { vec![owner] } else { vec![] },
                        end_regions: vec![],
                    }),
                )
                .unwrap();
                let result = match mode {
                    "edge" => b.parameters(next).unwrap()[0],
                    "tuple_escape" => b
                        .append(
                            next,
                            array,
                            c::Operation::Project {
                                aggregate: read,
                                field: 0,
                            },
                            origin(),
                        )
                        .unwrap(),
                    "scalar_escape" => {
                        b.append(
                            next,
                            int,
                            c::Operation::Binary {
                                op: c::BinaryOp::Add,
                                lhs: scalar,
                                rhs: scalar,
                            },
                            origin(),
                        )
                        .unwrap();
                        owner
                    }
                    _ => owner,
                };
                b.terminate(
                    next,
                    c::Terminator::Return {
                        value: result,
                        end_regions: vec![],
                    },
                )
                .unwrap();
            }
            c::verify(&m).unwrap();
            let mut frame = Frame::default();
            let l = layout(&m, &m.functions[f.0], &mut frame).unwrap();
            let offsets = |id| {
                l.values[&id]
                    .leaves()
                    .iter()
                    .map(|s| s.offset)
                    .collect::<Vec<_>>()
            };
            let forwarded = mode == "return" || mode == "edge";
            assert_eq!(offsets(parameter) == offsets(owner), forwarded, "{mode}");
            let Place::Aggregate(fields) = &l.values[&read] else {
                unreachable!()
            };
            assert!(
                !offsets(parameter).contains(&fields[1].scalar().offset),
                "read value is always a fresh snapshot"
            );
        }
    }
}
