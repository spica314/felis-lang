use super::*;
use crate::ir::StorageSlot;

fn location(slot: StorageSlot, program: &LoweredProgram) -> (i32, u8) {
    match slot {
        StorageSlot::ArrayField { slot, offset } => (array_slot_offset(program, slot) + offset, 8),
        StorageSlot::I32(n) => (i32_slot_offset(program, n), 4),
        StorageSlot::I64(n) => (i64_slot_offset(program, n), 8),
        StorageSlot::F32(n) => (f32_slot_offset(program, n), 4),
        StorageSlot::U8(n) => (u8_slot_offset(program, n), 1),
        StorageSlot::Bool(n) => (bool_slot_offset(program, n), 1),
        StorageSlot::Heap(n) => (heap_slot_offset(program, n), 8),
        StorageSlot::Array(_) => unreachable!("array descriptor addresses are stored separately"),
    }
}

pub(super) fn store(
    heap: usize,
    offset: i32,
    source: StorageSlot,
    code: &mut Vec<u8>,
    program: &LoweredProgram,
) {
    let width = if let StorageSlot::Array(slot) = source {
        emit_array_descriptor(slot, code, program);
        code.extend_from_slice(&[0x4c, 0x89, 0xd8]); // rax = r11
        8
    } else {
        let (slot, width) = location(source, program);
        match width {
            1 => code.extend_from_slice(&[0x0f, 0xb6, 0x85]),
            4 => code.extend_from_slice(&[0x8b, 0x85]),
            8 => code.extend_from_slice(&[0x48, 0x8b, 0x85]),
            _ => unreachable!(),
        }
        code.extend_from_slice(&slot.to_le_bytes());
        width
    };
    code.extend_from_slice(&[0x4c, 0x8b, 0x9d]);
    code.extend_from_slice(&heap_slot_offset(program, heap).to_le_bytes());
    match width {
        1 => code.extend_from_slice(&[0x41, 0x88, 0x83]),
        4 => code.extend_from_slice(&[0x41, 0x89, 0x83]),
        8 => code.extend_from_slice(&[0x49, 0x89, 0x83]),
        _ => unreachable!(),
    }
    code.extend_from_slice(&offset.to_le_bytes());
}

pub(super) fn load(
    heap: usize,
    offset: i32,
    dest: StorageSlot,
    code: &mut Vec<u8>,
    program: &LoweredProgram,
) {
    let (slot, width) = location(dest, program);
    code.extend_from_slice(&[0x4c, 0x8b, 0x9d]);
    code.extend_from_slice(&heap_slot_offset(program, heap).to_le_bytes());
    match width {
        1 => code.extend_from_slice(&[0x41, 0x0f, 0xb6, 0x83]),
        4 => code.extend_from_slice(&[0x41, 0x8b, 0x83]),
        8 => code.extend_from_slice(&[0x49, 0x8b, 0x83]),
        _ => unreachable!(),
    }
    code.extend_from_slice(&offset.to_le_bytes());
    match width {
        1 => code.extend_from_slice(&[0x88, 0x85]),
        4 => code.extend_from_slice(&[0x89, 0x85]),
        8 => code.extend_from_slice(&[0x48, 0x89, 0x85]),
        _ => unreachable!(),
    }
    code.extend_from_slice(&slot.to_le_bytes());
}
