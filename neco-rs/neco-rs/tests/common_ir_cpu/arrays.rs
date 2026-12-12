use super::*;

fn range_copy_fixture(
    element: Type,
    wide: bool,
    fixed: bool,
    source_start: i64,
    dest_start: i64,
    count: i64,
) -> (Module, FunctionId) {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let index = m.intern_type(if wide { Type::I64 } else { Type::I32 });
    let boolean = m.intern_type(Type::Bool);
    let unit = m.intern_type(Type::Unit);
    // Unit denotes a LeakBox with an i32 payload for this fixture.
    let leak = element == Type::Unit;
    let float = element == Type::F32;
    let (literal, other) = match element {
        Type::I64 => (Constant::I64(0x123456789abcdef), Constant::I64(i64::MIN)),
        Type::U8 => (Constant::U8(251), Constant::U8(129)),
        Type::F32 => (Constant::F32Bits(0x7fa12345), Constant::F32Bits(0x80000000)),
        _ => (Constant::I32(42), Constant::I32(19)),
    };
    let value_type = m.intern_type(if leak { Type::I32 } else { element });
    let element = if leak {
        m.intern_type(Type::LeakBox { payload: int })
    } else {
        value_type
    };
    let array = m.intern_type(Type::Resource {
        kind: if fixed {
            ResourceKind::Array { length: 3 }
        } else {
            ResourceKind::ArrayVl
        },
        arguments: vec![element],
    });
    let new_box = leak.then(|| {
        m.leak_box_intrinsic(LeakBoxIntrinsic::New, element)
            .unwrap()
    });
    let read_box = leak.then(|| {
        m.leak_box_intrinsic(LeakBoxIntrinsic::Read, element)
            .unwrap()
    });
    let ops = [
        ArrayIntrinsic::New,
        ArrayIntrinsic::Set,
        ArrayIntrinsic::Get,
        ArrayIntrinsic::CopyRange,
        ArrayIntrinsic::Free,
    ]
    .map(|op| m.owned_array_intrinsic(op, array, index).unwrap());
    let pair = m.intrinsics[ops[3].0].signature.result;
    let get_pair = m.intrinsics[ops[2].0].signature.result;
    let length = m.constant(Constant::I32(3));
    let literal = m.constant(literal);
    let other = m.constant(other);
    let indices = [0, 1, source_start, dest_start, count, 2].map(|n| {
        m.constant(if wide {
            Constant::I64(n)
        } else {
            Constant::I32(n as i32)
        })
    });
    let ok = m.constant(Constant::I32(17));
    let fail = m.constant(Constant::I32(99));
    let f = function(&mut m, "range copy", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let e = b.block(&[], origin()).unwrap();
    let length = append(&mut b, e, int, Operation::Constant(length));
    let v = append(&mut b, e, value_type, Operation::Constant(literal));
    let z = append(&mut b, e, value_type, Operation::Constant(other));
    let slots = indices.map(|c| append(&mut b, e, index, Operation::Constant(c)));
    let (v_handle, z_handle) = if let Some(new) = new_box {
        (
            intrinsic(&mut b, e, element, new, vec![v]),
            intrinsic(&mut b, e, element, new, vec![z]),
        )
    } else {
        (v, z)
    };
    let src = intrinsic(&mut b, e, array, ops[0], vec![length]);
    let src = intrinsic(&mut b, e, array, ops[1], vec![src, slots[0], z_handle]);
    let src = intrinsic(&mut b, e, array, ops[1], vec![src, slots[1], v_handle]);
    let src = intrinsic(&mut b, e, array, ops[1], vec![src, slots[5], v_handle]);
    let dst = intrinsic(&mut b, e, array, ops[0], vec![length]);
    let dst = intrinsic(&mut b, e, array, ops[1], vec![dst, slots[0], z_handle]);
    let dst = intrinsic(&mut b, e, array, ops[1], vec![dst, slots[1], z_handle]);
    let dst = intrinsic(&mut b, e, array, ops[1], vec![dst, slots[5], z_handle]);
    let copied = intrinsic(
        &mut b,
        e,
        pair,
        ops[3],
        vec![src, slots[2], dst, slots[3], slots[4]],
    );
    let owners = split(&mut b, e, copied, &[array, array]);
    let read = intrinsic(&mut b, e, get_pair, ops[2], vec![owners[0], slots[1]]);
    let src = split(&mut b, e, read, &[array, element]);
    intrinsic(&mut b, e, unit, ops[4], vec![src[0]]);
    let read = intrinsic(&mut b, e, get_pair, ops[2], vec![owners[1], slots[0]]);
    let dst = split(&mut b, e, read, &[array, element]);
    let read = intrinsic(&mut b, e, get_pair, ops[2], vec![dst[0], slots[1]]);
    let last = split(&mut b, e, read, &[array, element]);
    let read = intrinsic(&mut b, e, get_pair, ops[2], vec![last[0], slots[5]]);
    let tail = split(&mut b, e, read, &[array, element]);
    intrinsic(&mut b, e, unit, ops[4], vec![tail[0]]);
    let actual = [src[1], dst[1], last[1], tail[1]].map(|h| {
        if let Some(read) = read_box {
            // Payload remains readable after both array bodies have been released.
            intrinsic(&mut b, e, int, read, vec![h])
        } else {
            h
        }
    });
    let expected_at = |n| {
        if n >= dest_start && n - dest_start < count {
            if source_start + n - dest_start == 0 {
                z
            } else {
                v
            }
        } else {
            z
        }
    };
    let expected = [v, expected_at(0), expected_at(1), expected_at(2)];
    let good = b.block(&[], origin()).unwrap();
    let bad = b.block(&[], origin()).unwrap();
    let mut block = e;
    for (n, (got, expected)) in actual.into_iter().zip(expected).enumerate() {
        let (got, expected) = if float {
            (
                append(&mut b, block, int, Operation::Bitcast(got)),
                append(&mut b, block, int, Operation::Bitcast(expected)),
            )
        } else {
            (got, expected)
        };
        let condition = append(
            &mut b,
            block,
            boolean,
            Operation::Compare {
                op: Comparison::Eq,
                lhs: got,
                rhs: expected,
            },
        );
        let next = if n == 3 {
            good
        } else {
            b.block(&[], origin()).unwrap()
        };
        b.terminate(
            block,
            Terminator::CondBr {
                condition,
                yes: edge(next, vec![]),
                no: edge(bad, vec![]),
            },
        )
        .unwrap();
        block = next;
    }
    for (block, value) in [(good, ok), (bad, fail)] {
        let v = append(&mut b, block, int, Operation::Constant(value));
        b.terminate(block, ret(v)).unwrap();
    }
    verify_owned(&m).unwrap();
    (m, f)
}

#[test]
fn array_range_copy_preserves_bits_owners_and_leak_payloads() {
    for element in [Type::I32, Type::I64, Type::U8, Type::F32, Type::Unit] {
        for wide in [false, true] {
            for fixed in [false, true] {
                for (src, dst, count) in [(1, 1, 1), (3, 3, 0), (0, 0, 3), (1, 0, 2), (0, 1, 2)] {
                    let (m, f) = range_copy_fixture(element.clone(), wide, fixed, src, dst, count);
                    assert_eq!(run(&m, f), 17);
                }
            }
        }
    }
}

#[test]
fn array_range_copy_rejects_invalid_ranges_and_owner_aliases() {
    use std::os::unix::process::ExitStatusExt;
    for wide in [false, true] {
        let huge = if wide { i64::MAX } else { i32::MAX as i64 };
        for (src, dst, count) in [
            (-1, 1, 1),
            (1, -1, 1),
            (1, 1, -1),
            (3, 1, 1),
            (1, 3, 1),
            (4, 3, 0),
            (3, 4, 0),
            (1, 1, 3),
            (huge, 1, 0),
            (1, huge, 0),
            (1, 1, huge),
        ] {
            let (m, f) = range_copy_fixture(Type::I32, wide, false, src, dst, count);
            assert_eq!(run_status(&m, f).signal(), Some(4), "{src}, {dst}, {count}");
        }
    }
    let (m, f) = range_copy_fixture(Type::I32, true, false, 1, 1, 1);
    let copy = m
        .intrinsics
        .iter()
        .position(|i| i.name.starts_with("owned.copy_range."))
        .unwrap();
    for change in [0, 1, 2] {
        let mut bad = m.clone();
        match change {
            0 => bad.intrinsics[copy].effects.writes_memory = false,
            1 => bad.intrinsics[copy].targets = vec![Target::Ptx],
            _ => {
                bad.intrinsics[copy].signature.parameters[1] =
                    m.intrinsics[copy].signature.parameters[0]
            }
        }
        assert!(verify(&bad).is_err());
        assert!(verify_owned(&bad).is_err());
    }
    let mut bad = m.clone();
    for i in &mut bad.functions[f.0].blocks[0].instructions {
        if let Operation::Intrinsic {
            intrinsic,
            arguments,
        } = &mut i.operation
            && intrinsic.0 == copy
        {
            arguments[2] = arguments[0];
        }
    }
    assert!(verify(&bad).is_ok());
    assert!(verify_owned(&bad).is_err());
    assert!(compile_core_ir_to_elf(&verify(&bad).unwrap(), f).is_err());
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn array_range_copy_returns_original_bodies_without_allocating() {
    let _execution = ELF_EXECUTION.lock().unwrap();
    let (m, f) = range_copy_fixture(Type::I64, true, false, 1, 0, 2);
    let dir = std::env::temp_dir().join(format!("neco-range-trace-{}", std::process::id()));
    fs::create_dir(&dir).unwrap();
    let path = dir.join("program");
    fs::write(
        &path,
        compile_core_ir_to_elf(&verify(&m).unwrap(), f).unwrap(),
    )
    .unwrap();
    use std::os::unix::fs::PermissionsExt;
    fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();
    for fail in [0, 1, 2] {
        let output = Command::new("python3")
            .arg(
                std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                    .join("../../tests/testcases/owned-memory/trace.py"),
            )
            .arg(&path)
            .arg(fail.to_string())
            .arg("0")
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        let out = String::from_utf8(output.stdout).unwrap();
        if fail == 0 {
            for expected in [
                "\"exit\": 17",
                "\"allocations\": 2",
                "\"frees\": 2",
                "\"live\": 0",
            ] {
                assert!(out.contains(expected), "{out}");
            }
        } else {
            assert!(out.contains("\"signal\": 4"), "{out}");
        }
    }
    fs::remove_dir_all(dir).unwrap();
}

#[test]
fn array_owners_cross_calls_and_parallel_loop_edges() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let boolean = m.intern_type(Type::Bool);
    let unit = m.intern_type(Type::Unit);
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![int],
    });
    let pair = m.intern_type(Type::Tuple(vec![array, array]));
    let len_pair = m.intern_type(Type::Tuple(vec![array, int]));
    let new = m
        .owned_array_intrinsic(ArrayIntrinsic::New, array, int)
        .unwrap();
    let len = m
        .owned_array_intrinsic(ArrayIntrinsic::Len, array, int)
        .unwrap();
    let free = m
        .owned_array_intrinsic(ArrayIntrinsic::Free, array, int)
        .unwrap();
    let zero = m.constant(Constant::I32(0));
    let one = m.constant(Constant::I32(1));
    let two = m.constant(Constant::I32(2));
    let swap = function(&mut m, "swap owners", vec![pair], pair);
    let mut b = FunctionBuilder::new(&mut m, swap).unwrap();
    let e = b.block(&[pair], origin()).unwrap();
    let p = b.parameters(e).unwrap();
    let p = split(&mut b, e, p[0], &[array, array]);
    let v = append(&mut b, e, pair, Operation::Aggregate(vec![p[1], p[0]]));
    b.terminate(e, ret(v)).unwrap();
    let f = function(&mut m, "owner loop", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let e = b.block(&[], origin()).unwrap();
    let head = b.block(&[array, array, int], origin()).unwrap();
    let step = b.block(&[array, array, int], origin()).unwrap();
    let exit = b.block(&[array, array], origin()).unwrap();
    let zero = append(&mut b, e, int, Operation::Constant(zero));
    let one = append(&mut b, e, int, Operation::Constant(one));
    let two = append(&mut b, e, int, Operation::Constant(two));
    let a = intrinsic(&mut b, e, array, new, vec![zero]);
    let z = intrinsic(&mut b, e, array, new, vec![one]);
    let p = append(&mut b, e, pair, Operation::Aggregate(vec![a, z]));
    let p = append(
        &mut b,
        e,
        pair,
        Operation::Call {
            function: swap,
            arguments: vec![p],
        },
    );
    let p = split(&mut b, e, p, &[array, array]);
    b.terminate(e, Terminator::Br(edge(head, vec![p[0], p[1], zero])))
        .unwrap();
    let p = b.parameters(head).unwrap();
    let done = append(
        &mut b,
        head,
        boolean,
        Operation::Compare {
            op: Comparison::Eq,
            lhs: p[2],
            rhs: two,
        },
    );
    b.terminate(
        head,
        Terminator::CondBr {
            condition: done,
            yes: edge(exit, vec![p[0], p[1]]),
            no: edge(step, p),
        },
    )
    .unwrap();
    let p = b.parameters(step).unwrap();
    let next = append(
        &mut b,
        step,
        int,
        Operation::Binary {
            op: BinaryOp::Add,
            lhs: p[2],
            rhs: one,
        },
    );
    b.terminate(step, Terminator::Br(edge(head, vec![p[1], p[0], next])))
        .unwrap();
    let p = b.parameters(exit).unwrap();
    let a = intrinsic(&mut b, exit, len_pair, len, vec![p[0]]);
    let a = split(&mut b, exit, a, &[array, int]);
    let z = intrinsic(&mut b, exit, len_pair, len, vec![p[1]]);
    let z = split(&mut b, exit, z, &[array, int]);
    intrinsic(&mut b, exit, unit, free, vec![a[0]]);
    intrinsic(&mut b, exit, unit, free, vec![z[0]]);
    let result = append(
        &mut b,
        exit,
        int,
        Operation::Binary {
            op: BinaryOp::Sub,
            lhs: a[1],
            rhs: z[1],
        },
    );
    b.terminate(exit, ret(result)).unwrap();
    verify_owned(&m).unwrap();
    assert_eq!(run(&m, f), 1);
    // Ordinary SSA verification alone accepts owner duplication; emission must reject it.
    let mut bad = m.clone();
    if let Some(Terminator::Br(e)) = &mut bad.functions[f.0].blocks[step.index].terminator {
        e.arguments[1] = e.arguments[0];
    }
    let verified = verify(&bad).unwrap();
    assert!(verify_owned(&bad).is_err());
    assert!(
        compile_core_ir_to_elf(&verified, f)
            .unwrap_err()
            .to_string()
            .contains("Ownership")
    );
}

#[test]
fn array_lengths_fixed_shape_and_zero_size_contracts() {
    use std::os::unix::process::ExitStatusExt;
    for (length, fixed, success) in [
        (0, None, true),
        (2, Some(2), true),
        (0, Some(0), true),
        (-1, None, false),
        (1, Some(2), false),
    ] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let unit = m.intern_type(Type::Unit);
        let array = m.intern_type(Type::Resource {
            kind: fixed.map_or(ResourceKind::ArrayVl, |length| ResourceKind::Array {
                length,
            }),
            arguments: vec![int],
        });
        let new = m
            .owned_array_intrinsic(ArrayIntrinsic::New, array, int)
            .unwrap();
        let free = m
            .owned_array_intrinsic(ArrayIntrinsic::Free, array, int)
            .unwrap();
        if fixed.is_some() {
            assert!(
                m.owned_array_intrinsic(ArrayIntrinsic::Resize, array, int)
                    .is_none()
            );
        }
        let n = m.constant(Constant::I32(length));
        let ok = m.constant(Constant::I32(17));
        let f = function(&mut m, "array length", vec![], int);
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let e = b.block(&[], origin()).unwrap();
        let n = append(&mut b, e, int, Operation::Constant(n));
        let a = intrinsic(&mut b, e, array, new, vec![n]);
        intrinsic(&mut b, e, unit, free, vec![a]);
        let v = append(&mut b, e, int, Operation::Constant(ok));
        b.terminate(e, ret(v)).unwrap();
        verify_owned(&m).unwrap();
        if success {
            assert_eq!(run(&m, f), 17);
        } else {
            assert_eq!(run_status(&m, f).signal(), Some(4));
        }
    }
}

#[test]
fn owned_arrays_clone_resize_and_scalar_widths() {
    for (element, literal, changed) in [
        (Type::I32, Constant::I32(-12345), Constant::I32(29)),
        (
            Type::I64,
            Constant::I64(0x123456789abcdef),
            Constant::I64(-0x123456789abcdef),
        ),
        (Type::U8, Constant::U8(255), Constant::U8(129)),
        (
            Type::F32,
            Constant::F32Bits(0x7fc12345),
            Constant::F32Bits(0x80000000),
        ),
    ] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let boolean = m.intern_type(Type::Bool);
        let float = element == Type::F32;
        let element = m.intern_type(element);
        let array = m.intern_type(Type::Resource {
            kind: ResourceKind::ArrayVl,
            arguments: vec![element],
        });
        let pair = m.intern_type(Type::Tuple(vec![array, array]));
        let get_pair = m.intern_type(Type::Tuple(vec![array, element]));
        let unit = m.intern_type(Type::Unit);
        let new = m
            .owned_array_intrinsic(ArrayIntrinsic::New, array, int)
            .unwrap();
        let set = m
            .owned_array_intrinsic(ArrayIntrinsic::Set, array, int)
            .unwrap();
        let get = m
            .owned_array_intrinsic(ArrayIntrinsic::Get, array, int)
            .unwrap();
        let clone = m
            .owned_array_intrinsic(ArrayIntrinsic::Clone, array, int)
            .unwrap();
        let resize = m
            .owned_array_intrinsic(ArrayIntrinsic::Resize, array, int)
            .unwrap();
        let free = m
            .owned_array_intrinsic(ArrayIntrinsic::Free, array, int)
            .unwrap();
        let literals = [
            Constant::I32(0),
            Constant::I32(1),
            Constant::I32(2),
            Constant::I32(3),
            literal,
            changed,
        ];
        let constants = literals
            .into_iter()
            .map(|c| m.constant(c))
            .collect::<Vec<_>>();
        let ok = m.constant(Constant::I32(17));
        let fail = m.constant(Constant::I32(99));
        let f = function(&mut m, "owned scalar arrays", vec![], int);
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let entry = b.block(&[], origin()).unwrap();
        let second = b.block(&[], origin()).unwrap();
        let yes = b.block(&[], origin()).unwrap();
        let no = b.block(&[], origin()).unwrap();
        let c = constants
            .iter()
            .enumerate()
            .map(|(i, c)| {
                append(
                    &mut b,
                    entry,
                    if i < 4 { int } else { element },
                    Operation::Constant(*c),
                )
            })
            .collect::<Vec<_>>();
        let a = intrinsic(&mut b, entry, array, new, vec![c[2]]);
        let a = intrinsic(&mut b, entry, array, set, vec![a, c[0], c[4]]);
        let p = intrinsic(&mut b, entry, pair, clone, vec![a]);
        let p = split(&mut b, entry, p, &[array, array]);
        let a = p[0];
        let z = intrinsic(&mut b, entry, array, set, vec![p[1], c[0], c[5]]);
        let z = intrinsic(&mut b, entry, array, resize, vec![z, c[3]]);
        let z = intrinsic(&mut b, entry, array, resize, vec![z, c[1]]);
        let p = intrinsic(&mut b, entry, get_pair, get, vec![a, c[0]]);
        let p = split(&mut b, entry, p, &[array, element]);
        intrinsic(&mut b, entry, unit, free, vec![p[0]]);
        let got_a = p[1];
        let p = intrinsic(&mut b, entry, get_pair, get, vec![z, c[0]]);
        let p = split(&mut b, entry, p, &[array, element]);
        intrinsic(&mut b, entry, unit, free, vec![p[0]]);
        let got_z = p[1];
        // Compare f32 by exact bits, including NaN payload and signed zero.
        let (a, av, z, zv) = if float {
            let mut cast = |v| append(&mut b, entry, int, Operation::Bitcast(v));
            (cast(got_a), cast(c[4]), cast(got_z), cast(c[5]))
        } else {
            (got_a, c[4], got_z, c[5])
        };
        let cond = append(
            &mut b,
            entry,
            boolean,
            Operation::Compare {
                op: Comparison::Eq,
                lhs: a,
                rhs: av,
            },
        );
        b.terminate(
            entry,
            Terminator::CondBr {
                condition: cond,
                yes: edge(second, vec![]),
                no: edge(no, vec![]),
            },
        )
        .unwrap();
        let cond = append(
            &mut b,
            second,
            boolean,
            Operation::Compare {
                op: Comparison::Eq,
                lhs: z,
                rhs: zv,
            },
        );
        b.terminate(
            second,
            Terminator::CondBr {
                condition: cond,
                yes: edge(yes, vec![]),
                no: edge(no, vec![]),
            },
        )
        .unwrap();
        for (block, c) in [(yes, ok), (no, fail)] {
            let v = append(&mut b, block, int, Operation::Constant(c));
            b.terminate(block, ret(v)).unwrap();
        }
        verify_owned(&m).unwrap();
        assert_eq!(run(&m, f), 17);
    }
}
