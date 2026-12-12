use super::*;

fn rc_fixture(empty: bool) -> (Module, FunctionId) {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let payload = m.intern_type(Type::Struct {
        name: "pkg::RcPayload".into(),
        fields: if empty { vec![] } else { vec![int] },
    });
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc { name: "Rc".into() },
        arguments: vec![payload],
    });
    let new = m.owned_rc_intrinsic(RcIntrinsic::New, rc).unwrap();
    let share = m.owned_rc_intrinsic(RcIntrinsic::Share, rc).unwrap();
    let read = m.owned_rc_intrinsic(RcIntrinsic::Read, rc).unwrap();
    let release = m.owned_rc_intrinsic(RcIntrinsic::Release, rc).unwrap();
    let shared = m.intrinsics[share.0].signature.result;
    let read_ty = m.intrinsics[read.0].signature.result;
    let value = m.constant(Constant::I32(41));
    // The owner passes through a typed call, with no implicit retain.
    let identity = function(&mut m, "pass owner", vec![rc], rc);
    let mut b = FunctionBuilder::new(&mut m, identity).unwrap();
    let e = b.block(&[rc], origin()).unwrap();
    let p = b.parameters(e).unwrap()[0];
    b.terminate(e, ret(p)).unwrap();
    let f = function(&mut m, "rc", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let e = b.block(&[], origin()).unwrap();
    let value = append(&mut b, e, int, Operation::Constant(value));
    let payload_value = append(
        &mut b,
        e,
        payload,
        Operation::Aggregate(if empty { vec![] } else { vec![value] }),
    );
    let owner = intrinsic(&mut b, e, rc, new, vec![payload_value]);
    let owner = append(
        &mut b,
        e,
        rc,
        Operation::Call {
            function: identity,
            arguments: vec![owner],
        },
    );
    let pair = intrinsic(&mut b, e, shared, share, vec![owner]);
    let handles = split(&mut b, e, pair, &[rc, rc]);
    intrinsic(&mut b, e, unit, release, vec![handles[0]]);
    let pair = intrinsic(&mut b, e, read_ty, read, vec![handles[1]]);
    let fields = split(&mut b, e, pair, &[rc, payload]);
    intrinsic(&mut b, e, unit, release, vec![fields[0]]);
    let result = if empty {
        value
    } else {
        split(&mut b, e, fields[1], &[int])[0]
    };
    b.terminate(e, ret(result)).unwrap();
    (m, f)
}

#[test]
fn explicit_rc_share_read_release_and_nominal_empty_call_abi() {
    for empty in [false, true] {
        let (m, f) = rc_fixture(empty);
        verify_owned(&m).unwrap();
        assert_eq!(run(&m, f), 41);
        // A discarded owner or a duplicate release is invalid even when SSA types match.
        let mut bad = m.clone();
        let instructions = &mut bad.functions[f.0].blocks[0].instructions;
        let first_release = instructions.iter().position(|i| matches!(&i.operation,
            Operation::Intrinsic { intrinsic, .. } if m.intrinsics[intrinsic.0].name.starts_with("owned.release."))).unwrap();
        let handle = match &instructions[first_release].operation {
            Operation::Intrinsic { arguments, .. } => arguments[0],
            _ => unreachable!(),
        };
        let last_release = instructions.iter_mut().rfind(|i| matches!(&i.operation,
            Operation::Intrinsic { intrinsic, .. } if m.intrinsics[intrinsic.0].name.starts_with("owned.release."))).unwrap();
        if let Operation::Intrinsic { arguments, .. } = &mut last_release.operation {
            arguments[0] = handle;
        }
        verify(&bad).unwrap();
        assert!(verify_owned(&bad).is_err());
        assert!(compile_core_ir_to_elf(&verify(&bad).unwrap(), f).is_err());
        let mut discarded = m.clone();
        discarded.functions[f.0].blocks[0]
            .instructions
            .remove(first_release);
        verify(&discarded).unwrap();
        assert!(verify_owned(&discarded).is_err());
        assert!(compile_core_ir_to_elf(&verify(&discarded).unwrap(), f).is_err());
    }
}

#[test]
fn explicit_rc_payload_bits_and_leak_box_lifetime() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let float = m.intern_type(Type::F32);
    let wide = m.intern_type(Type::I64);
    let byte = m.intern_type(Type::U8);
    let boolean = m.intern_type(Type::Bool);
    let unit = m.intern_type(Type::Unit);
    let handle = m.intern_type(Type::LeakBox { payload: int });
    let payload = m.intern_type(Type::Struct {
        name: "pkg::BitsAndHandle".into(),
        fields: vec![float, wide, byte, boolean, handle],
    });
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc { name: "Rc".into() },
        arguments: vec![payload],
    });
    let new_box = m.leak_box_intrinsic(LeakBoxIntrinsic::New, handle).unwrap();
    let read_box = m
        .leak_box_intrinsic(LeakBoxIntrinsic::Read, handle)
        .unwrap();
    let new = m.owned_rc_intrinsic(RcIntrinsic::New, rc).unwrap();
    let read = m.owned_rc_intrinsic(RcIntrinsic::Read, rc).unwrap();
    let release = m.owned_rc_intrinsic(RcIntrinsic::Release, rc).unwrap();
    let read_ty = m.intrinsics[read.0].signature.result;
    let literal = m.constant(Constant::I32(19));
    let nan = m.constant(Constant::F32Bits(0x7fa12345));
    let expected_nan = m.constant(Constant::I32(0x7fa12345));
    let big = m.constant(Constant::I64(i64::MIN));
    let u8_lit = m.constant(Constant::U8(251));
    let truth = m.constant(Constant::Bool(true));
    let f = function(&mut m, "bits", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let e = b.block(&[], origin()).unwrap();
    let good = b.block(&[], origin()).unwrap();
    let bad = b.block(&[], origin()).unwrap();
    let literal = append(&mut b, e, int, Operation::Constant(literal));
    let h = intrinsic(&mut b, e, handle, new_box, vec![literal]);
    let nan = append(&mut b, e, float, Operation::Constant(nan));
    let expected_nan = append(&mut b, e, int, Operation::Constant(expected_nan));
    let big = append(&mut b, e, wide, Operation::Constant(big));
    let u8_lit = append(&mut b, e, byte, Operation::Constant(u8_lit));
    let truth = append(&mut b, e, boolean, Operation::Constant(truth));
    let p = append(
        &mut b,
        e,
        payload,
        Operation::Aggregate(vec![nan, big, u8_lit, truth, h]),
    );
    let r = intrinsic(&mut b, e, rc, new, vec![p]);
    let pair = intrinsic(&mut b, e, read_ty, read, vec![r]);
    let fields = split(&mut b, e, pair, &[rc, payload]);
    intrinsic(&mut b, e, unit, release, vec![fields[0]]);
    let values = split(&mut b, e, fields[1], &[float, wide, byte, boolean, handle]);
    let bits = append(&mut b, e, int, Operation::Bitcast(values[0]));
    let condition = append(
        &mut b,
        e,
        boolean,
        Operation::Compare {
            op: Comparison::Eq,
            lhs: bits,
            rhs: expected_nan,
        },
    );
    let mut conditions = vec![condition];
    for (actual, expected) in [(values[1], big), (values[2], u8_lit)] {
        let ok = append(
            &mut b,
            e,
            boolean,
            Operation::Compare {
                op: Comparison::Eq,
                lhs: actual,
                rhs: expected,
            },
        );
        conditions.push(ok);
    }
    conditions.push(values[3]);
    let result = intrinsic(&mut b, e, int, read_box, vec![values[4]]);
    let mut block = e;
    for (index, condition) in conditions.iter().enumerate() {
        let next = if index + 1 == conditions.len() {
            good
        } else {
            b.block(&[], origin()).unwrap()
        };
        b.terminate(
            block,
            Terminator::CondBr {
                condition: *condition,
                yes: edge(next, vec![]),
                no: edge(bad, vec![]),
            },
        )
        .unwrap();
        block = next;
    }
    b.terminate(good, ret(result)).unwrap();
    b.terminate(bad, ret(expected_nan)).unwrap();
    verify_owned(&m).unwrap();
    assert_eq!(run(&m, f), 19);
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn explicit_rc_counts_allocations_and_traps_allocation_failure() {
    let _execution = ELF_EXECUTION.lock().unwrap();
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    for empty in [false, true] {
        let (m, f) = rc_fixture(empty);
        let dir = std::env::temp_dir().join(format!(
            "neco-rc-trace-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&dir).unwrap();
        let path = dir.join("program");
        fs::write(
            &path,
            compile_core_ir_to_elf(&verify(&m).unwrap(), f).unwrap(),
        )
        .unwrap();
        use std::os::unix::fs::PermissionsExt;
        fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();
        for fail in [0, 1] {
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
                    "\"exit\": 41",
                    "\"allocations\": 1",
                    "\"frees\": 1",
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
}
