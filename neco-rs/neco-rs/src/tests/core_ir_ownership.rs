use crate::core_ir::*;

fn o() -> Origin {
    Origin::generated("owned fixture")
}

fn ret(value: ValueId) -> Terminator {
    Terminator::Return {
        value,
        end_regions: vec![],
    }
}

#[test]
fn leak_box_arrays_keep_linear_owner_and_typed_copy_elements() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let handle = m.intern_type(Type::LeakBox { payload: int });
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![handle],
    });
    assert_eq!(m.ownership(array), Ownership::Linear);
    let get = m
        .owned_array_intrinsic(ArrayIntrinsic::Get, array, int)
        .unwrap();
    let prefix = m
        .owned_array_intrinsic(ArrayIntrinsic::PrefixCheck, array, int)
        .unwrap();
    let result = m.intern_type(Type::Tuple(vec![array, handle]));
    assert_eq!(m.intrinsics[get.0].signature.result, result);
    verify_owned(&m).unwrap();
    let mut bad = m.clone();
    bad.intrinsics[prefix.0].effects.may_trap = false;
    // Contract integrity is enforced even at the ordinary type/SSA boundary.
    assert!(verify(&bad).is_err());
    assert!(verify_owned(&bad).is_err());
    let f = m.function(
        "copy elements",
        Signature {
            parameters: vec![array, handle],
            result: array,
        },
        Target::Cpu,
    );
    let set = m
        .owned_array_intrinsic(ArrayIntrinsic::Set, array, int)
        .unwrap();
    let zero = m.constant(Constant::I32(0));
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[array, handle], o()).unwrap();
    let p = b.parameters(entry).unwrap();
    let index = b
        .append(entry, int, Operation::Constant(zero), o())
        .unwrap();
    let a = b
        .append(
            entry,
            array,
            Operation::Intrinsic {
                intrinsic: set,
                arguments: vec![p[0], index, p[1]],
            },
            o(),
        )
        .unwrap();
    let a = b
        .append(
            entry,
            array,
            Operation::Intrinsic {
                intrinsic: set,
                arguments: vec![a, index, p[1]],
            },
            o(),
        )
        .unwrap();
    b.terminate(entry, ret(a)).unwrap();
    verify_owned(&m).unwrap();
    // The element can be reused, the original owner cannot.
    let mut bad = m;
    if let Operation::Intrinsic { arguments, .. } =
        &mut bad.functions[0].blocks[0].instructions[2].operation
    {
        arguments[0] = p[0];
    }
    verify(&bad).unwrap();
    assert!(verify_owned(&bad).is_err());
    assert!(crate::compile_core_ir_to_elf(&verify(&bad).unwrap(), f).is_err());
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn recursive_owning_payload_callbacks_preserve_nested_descriptor_masks() {
    use std::os::unix::fs::PermissionsExt;
    let mut m = Module {
        heap_syscall_failure: HeapSyscallFailure::Exit(101),
        ..Module::default()
    };
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc { name: "Rc".into() },
        arguments: vec![int],
    });
    let alias = m.process_result(rc);
    let source = TypeId(m.types.len());
    m.types.push(Type::Struct {
        name: "@pending.link".into(),
        fields: vec![],
    });
    let source_rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc { name: "Rc".into() },
        arguments: vec![source],
    });
    let variants = |head, tail| {
        vec![
            Variant {
                name: "end".into(),
                fields: vec![],
            },
            Variant {
                name: "node".into(),
                fields: vec![head, tail],
            },
        ]
    };
    m.types[source.0] = Type::Adt {
        name: "Link".into(),
        arguments: vec![],
        variants: variants(rc, source_rc),
    };
    let graph = TypeId(m.types.len());
    m.types.push(Type::OwnedAdt {
        payload: source,
        variants: vec![],
    });
    let graph_rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc { name: "Rc".into() },
        arguments: vec![graph],
    });
    m.types[graph.0] = Type::OwnedAdt {
        payload: source,
        variants: variants(alias, graph_rc),
    };
    let callbacks = m.owned_payload_functions(graph).unwrap();
    let copied = m.functions[callbacks.clone.0].signature.result;
    assert!(m.payload_clone_matches(graph, copied));
    assert!(
        !m.payload_clone_matches(graph, source),
        "retaining a nested Rc must retain its actual child graph"
    );
    assert_eq!(
        m.cloned_payload_type(graph),
        copied,
        "finite clone graph must be reused"
    );
    let plain = m.owned_payload_functions(source).unwrap();
    let scalar = m.owned_payload_functions(int).unwrap();
    let pair = m.intern_type(Type::Tuple(vec![graph_rc, copied]));
    let children = m.intern_type(Type::Tuple(vec![rc, graph_rc]));
    let read_head = m.intern_type(Type::Tuple(vec![rc, int]));
    let constant = m.constant(Constant::I32(37));
    let f = m.function(
        "recursive_parent",
        Signature {
            parameters: vec![],
            result: int,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[], o()).unwrap();
    let mut emit = |ty, operation| b.append(entry, ty, operation, o()).unwrap();
    let number = emit(int, Operation::Constant(constant));
    let head = emit(
        rc,
        Operation::RcNew {
            payload: number,
            clone: scalar.clone,
            drop: scalar.drop,
        },
    );
    let head = emit(alias, Operation::ProcessBind(head));
    let process_head = head;
    let nil = emit(
        graph,
        Operation::Variant {
            variant: 0,
            fields: vec![],
        },
    );
    let tail = emit(
        graph_rc,
        Operation::RcNew {
            payload: nil,
            clone: callbacks.clone,
            drop: callbacks.drop,
        },
    );
    let node = emit(
        graph,
        Operation::Variant {
            variant: 1,
            fields: vec![head, tail],
        },
    );
    let owner = emit(
        graph_rc,
        Operation::RcNew {
            payload: node,
            clone: callbacks.clone,
            drop: callbacks.drop,
        },
    );
    let read = emit(
        pair,
        Operation::RcRead {
            value: owner,
            clone: callbacks.clone,
        },
    );
    let owner = emit(
        graph_rc,
        Operation::Project {
            aggregate: read,
            field: 0,
        },
    );
    let cloned = emit(
        copied,
        Operation::Project {
            aggregate: read,
            field: 1,
        },
    );
    emit(
        unit,
        Operation::RcRelease {
            value: owner,
            drop: callbacks.drop,
        },
    );
    let unpacked = emit(
        children,
        Operation::VariantUnpack {
            value: cloned,
            variant: 1,
        },
    );
    let head = emit(
        rc,
        Operation::Project {
            aggregate: unpacked,
            field: 0,
        },
    );
    let tail = emit(
        graph_rc,
        Operation::Project {
            aggregate: unpacked,
            field: 1,
        },
    );
    let read = emit(
        read_head,
        Operation::RcRead {
            value: head,
            clone: scalar.clone,
        },
    );
    let head = emit(
        rc,
        Operation::Project {
            aggregate: read,
            field: 0,
        },
    );
    let number = emit(
        int,
        Operation::Project {
            aggregate: read,
            field: 1,
        },
    );
    emit(
        unit,
        Operation::RcRelease {
            value: head,
            drop: scalar.drop,
        },
    );
    emit(
        unit,
        Operation::RcRelease {
            value: tail,
            drop: callbacks.drop,
        },
    );
    emit(
        unit,
        Operation::ProcessRcRelease {
            value: process_head,
            drop: scalar.drop,
        },
    );
    b.terminate(entry, ret(number)).unwrap();
    verify_owned(&m).unwrap();
    let mut bad = m.clone();
    let Operation::RcRead { value, .. } = bad.functions[f.0].blocks[0].instructions[7].operation
    else {
        panic!()
    };
    bad.functions[f.0].blocks[0].instructions[7].operation = Operation::RcRead {
        value,
        clone: plain.clone,
    };
    assert!(
        verify(&bad).is_err(),
        "source identity alone cannot validate a recursive clone callback"
    );
    let bytes = crate::compile_core_ir_to_elf(&verify(&m).unwrap(), f).unwrap();
    let path = std::env::temp_dir().join(format!(
        "neco-recursive-parent-core-{}-{}.elf",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::write(&path, bytes).unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    assert_eq!(crate::run_output(&path).unwrap(), 37);
    let tracer = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../tests/testcases/owned-memory");
    let counts = std::process::Command::new("python3")
        .arg(tracer.join("trace-rc-counts.py"))
        .arg(&path)
        .output()
        .unwrap();
    assert!(counts.status.success(), "{counts:?}");
    let counts = String::from_utf8(counts.stdout).unwrap();
    eprintln!("RECURSIVE PARENT CORE COUNTS {counts}");
    for (field, value) in [
        ("exit", 37),
        ("allocations", 6),
        ("frees", 6),
        ("initializes", 3),
        ("retains", 2),
        ("releases", 5),
    ] {
        assert!(
            counts.contains(&format!("\"{field}\": {value}")),
            "{counts}"
        );
    }
    for fail in 1..=6 {
        let output = std::process::Command::new("python3")
            .arg(tracer.join("trace.py"))
            .arg(&path)
            .arg(fail.to_string())
            .arg((fail - 1).to_string())
            .output()
            .unwrap();
        assert!(output.status.success(), "failure site {fail}: {output:?}");
        let record = String::from_utf8(output.stdout).unwrap();
        assert!(record.contains("\"exit\": 101"), "{record}");
    }
    std::fs::remove_file(path).unwrap();
}
