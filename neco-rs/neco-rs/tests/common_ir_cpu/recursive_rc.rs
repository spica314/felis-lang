use super::*;

fn recursive_rc_module() -> (Module, FunctionId) {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![int],
    });
    // Reserve the nominal node first; the child Rc handle breaks its layout cycle.
    let node = TypeId(m.types.len());
    let child = TypeId(node.0 + 1);
    m.types.push(Type::Adt {
        name: "test::Node".into(),
        arguments: vec![],
        variants: vec![
            Variant {
                name: "Empty".into(),
                fields: vec![],
            },
            Variant {
                name: "Link".into(),
                fields: vec![child, array],
            },
        ],
    });
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "test::RcNode".into(),
        },
        arguments: vec![node],
    });
    assert_eq!(rc, child);
    let callbacks = m.owned_payload_functions(node).unwrap();
    let rc_pair = m.intern_type(Type::Tuple(vec![rc, rc]));
    let read_pair = m.intern_type(Type::Tuple(vec![rc, node]));
    let fields = m.intern_type(Type::Tuple(vec![rc, array]));
    let array_pair = m.intern_type(Type::Tuple(vec![array, int]));
    let new = m
        .owned_array_intrinsic(ArrayIntrinsic::New, array, int)
        .unwrap();
    let set = m
        .owned_array_intrinsic(ArrayIntrinsic::Set, array, int)
        .unwrap();
    let get = m
        .owned_array_intrinsic(ArrayIntrinsic::Get, array, int)
        .unwrap();
    let free = m
        .owned_array_intrinsic(ArrayIntrinsic::Free, array, int)
        .unwrap();
    let len = m.constant(Constant::I32(2));
    let zero = m.constant(Constant::I32(0));
    let answer = m.constant(Constant::I32(37));
    let entry = function(&mut m, "main", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, entry).unwrap();
    let block = b.block(&[], origin()).unwrap();
    let empty = append(
        &mut b,
        block,
        node,
        Operation::Variant {
            variant: 0,
            fields: vec![],
        },
    );
    let child = append(
        &mut b,
        block,
        rc,
        Operation::RcNew {
            payload: empty,
            clone: callbacks.clone,
            drop: callbacks.drop,
        },
    );
    let len = append(&mut b, block, int, Operation::Constant(len));
    let zero = append(&mut b, block, int, Operation::Constant(zero));
    let answer = append(&mut b, block, int, Operation::Constant(answer));
    let array_value = append(
        &mut b,
        block,
        array,
        Operation::Intrinsic {
            intrinsic: new,
            arguments: vec![len],
        },
    );
    let array_value = append(
        &mut b,
        block,
        array,
        Operation::Intrinsic {
            intrinsic: set,
            arguments: vec![array_value, zero, answer],
        },
    );
    let link = append(
        &mut b,
        block,
        node,
        Operation::Variant {
            variant: 1,
            fields: vec![child, array_value],
        },
    );
    let root = append(
        &mut b,
        block,
        rc,
        Operation::RcNew {
            payload: link,
            clone: callbacks.clone,
            drop: callbacks.drop,
        },
    );
    let pair = append(&mut b, block, rc_pair, Operation::RcShare(root));
    let first = append(
        &mut b,
        block,
        rc,
        Operation::Project {
            aggregate: pair,
            field: 0,
        },
    );
    let last = append(
        &mut b,
        block,
        rc,
        Operation::Project {
            aggregate: pair,
            field: 1,
        },
    );
    let read = append(
        &mut b,
        block,
        read_pair,
        Operation::RcRead {
            value: first,
            clone: callbacks.clone,
        },
    );
    let first = append(
        &mut b,
        block,
        rc,
        Operation::Project {
            aggregate: read,
            field: 0,
        },
    );
    let cloned = append(
        &mut b,
        block,
        node,
        Operation::Project {
            aggregate: read,
            field: 1,
        },
    );
    let unpacked = append(
        &mut b,
        block,
        fields,
        Operation::VariantUnpack {
            value: cloned,
            variant: 1,
        },
    );
    let copied_child = append(
        &mut b,
        block,
        rc,
        Operation::Project {
            aggregate: unpacked,
            field: 0,
        },
    );
    let copied_array = append(
        &mut b,
        block,
        array,
        Operation::Project {
            aggregate: unpacked,
            field: 1,
        },
    );
    append(
        &mut b,
        block,
        unit,
        Operation::RcRelease {
            value: copied_child,
            drop: callbacks.drop,
        },
    );
    // Mutation of the read's independent array must not change the parent payload.
    let copied_array = append(
        &mut b,
        block,
        array,
        Operation::Intrinsic {
            intrinsic: set,
            arguments: vec![copied_array, zero, zero],
        },
    );
    append(
        &mut b,
        block,
        unit,
        Operation::Intrinsic {
            intrinsic: free,
            arguments: vec![copied_array],
        },
    );
    append(
        &mut b,
        block,
        unit,
        Operation::RcRelease {
            value: first,
            drop: callbacks.drop,
        },
    );
    let read = append(
        &mut b,
        block,
        read_pair,
        Operation::RcRead {
            value: last,
            clone: callbacks.clone,
        },
    );
    let last = append(
        &mut b,
        block,
        rc,
        Operation::Project {
            aggregate: read,
            field: 0,
        },
    );
    let cloned = append(
        &mut b,
        block,
        node,
        Operation::Project {
            aggregate: read,
            field: 1,
        },
    );
    let unpacked = append(
        &mut b,
        block,
        fields,
        Operation::VariantUnpack {
            value: cloned,
            variant: 1,
        },
    );
    let copied_child = append(
        &mut b,
        block,
        rc,
        Operation::Project {
            aggregate: unpacked,
            field: 0,
        },
    );
    let copied_array = append(
        &mut b,
        block,
        array,
        Operation::Project {
            aggregate: unpacked,
            field: 1,
        },
    );
    append(
        &mut b,
        block,
        unit,
        Operation::RcRelease {
            value: copied_child,
            drop: callbacks.drop,
        },
    );
    let read = append(
        &mut b,
        block,
        array_pair,
        Operation::Intrinsic {
            intrinsic: get,
            arguments: vec![copied_array, zero],
        },
    );
    let copied_array = append(
        &mut b,
        block,
        array,
        Operation::Project {
            aggregate: read,
            field: 0,
        },
    );
    let result = append(
        &mut b,
        block,
        int,
        Operation::Project {
            aggregate: read,
            field: 1,
        },
    );
    append(
        &mut b,
        block,
        unit,
        Operation::Intrinsic {
            intrinsic: free,
            arguments: vec![copied_array],
        },
    );
    append(
        &mut b,
        block,
        unit,
        Operation::RcRelease {
            value: last,
            drop: callbacks.drop,
        },
    );
    b.terminate(block, ret(result)).unwrap();
    (m, entry)
}

#[test]
fn recursive_rc_reads_clone_arrays_and_retain_children_until_final_release() {
    let (m, entry) = recursive_rc_module();
    verify_owned(&m).unwrap();
    assert_eq!(run(&m, entry), 37);
    // The legacy Copy-payload factory is still restricted.
    let mut copy = m.clone();
    let rc = copy.functions[entry.0].blocks[0]
        .instructions
        .iter()
        .find_map(|i| matches!(i.operation, Operation::RcNew { .. }).then_some(i.result.ty))
        .unwrap();
    assert!(copy.owned_rc_intrinsic(RcIntrinsic::New, rc).is_none());
}

#[test]
fn recursive_rc_rejects_wrong_callbacks_duplicate_owners_and_view_escapes() {
    let (m, entry) = recursive_rc_module();
    for change in 0..5 {
        let mut bad = m.clone();
        let block = &mut bad.functions[entry.0].blocks[0];
        match change {
            0 => {
                for i in &mut block.instructions {
                    if let Operation::RcRead { clone, .. } = &mut i.operation {
                        *clone = entry;
                        break;
                    }
                }
            }
            1 => {
                for i in &mut block.instructions {
                    if let Operation::RcRelease { drop, .. } = &mut i.operation {
                        *drop = entry;
                        break;
                    }
                }
            }
            2 => {
                for i in &mut block.instructions {
                    if let Operation::RcNew { drop, .. } = &mut i.operation {
                        *drop = FunctionId(usize::MAX);
                        break;
                    }
                }
            }
            3 => {
                let root = block
                    .instructions
                    .iter()
                    .find_map(|i| match i.operation {
                        Operation::RcShare(v) => Some(v),
                        _ => None,
                    })
                    .unwrap();
                for i in &mut block.instructions {
                    if let Operation::RcRead { value, .. } = &mut i.operation {
                        *value = root;
                        break;
                    }
                }
                assert!(verify(&bad).is_ok());
            }
            _ => {
                let clone = bad
                    .functions
                    .iter_mut()
                    .find(|f| f.name.starts_with("@owned.clone"))
                    .unwrap();
                clone.signature.result = clone.signature.parameters[0];
            }
        }
        assert!(verify_owned(&bad).is_err());
        if let Ok(verified) = verify(&bad) {
            assert!(compile_core_ir_to_elf(&verified, entry).is_err());
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn recursive_rc_measures_shell_array_cleanup_and_allocation_failures() {
    let _execution = ELF_EXECUTION.lock().unwrap();
    let (m, entry) = recursive_rc_module();
    let dir = std::env::temp_dir().join(format!("neco-rc-recursive-trace-{}", std::process::id()));
    fs::create_dir(&dir).unwrap();
    let path = dir.join("program");
    fs::write(
        &path,
        compile_core_ir_to_elf(&verify(&m).unwrap(), entry).unwrap(),
    )
    .unwrap();
    use std::os::unix::fs::PermissionsExt;
    fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();
    for fail in 0..=9 {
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
                "\"exit\": 37",
                "\"allocations\": 9",
                "\"frees\": 9",
                "\"live\": 0",
            ] {
                assert!(out.contains(expected), "{out}");
            }
        } else {
            assert!(out.contains("\"signal\": 4"), "{out}");
        }
    }
    let output = Command::new("python3")
        .arg(
            std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("../../tests/testcases/owned-memory/trace-rc-counts.py"),
        )
        .arg(&path)
        .output()
        .unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let out = String::from_utf8(output.stdout).unwrap();
    for expected in [
        "\"exit\": 37",
        "\"allocations\": 9",
        "\"frees\": 9",
        "\"initializes\": 2",
        "\"retains\": 3",
        "\"releases\": 5",
    ] {
        assert!(out.contains(expected), "{out}");
    }
    fs::remove_dir_all(dir).unwrap();
}
