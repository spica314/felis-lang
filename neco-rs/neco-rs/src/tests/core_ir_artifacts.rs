use crate::core_ir::*;

fn origin() -> Origin {
    Origin::generated("test")
}

fn ret(value: ValueId) -> Terminator {
    Terminator::Return {
        value,
        end_regions: vec![],
    }
}

fn edge(block: BlockId, arguments: Vec<ValueId>) -> Edge {
    Edge {
        block,
        arguments,
        end_regions: vec![],
    }
}

fn append(b: &mut FunctionBuilder<'_>, block: BlockId, ty: TypeId, op: Operation) -> ValueId {
    b.append(block, ty, op, origin()).unwrap()
}


fn identity() -> (Module, FunctionId, BlockId, ValueId) {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let f = m.function(
        "identity",
        Signature {
            parameters: vec![int],
            result: int,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[int], origin()).unwrap();
    let v = b.parameters(entry).unwrap()[0];
    b.terminate(entry, ret(v)).unwrap();
    (m, f, entry, v)
}

fn local_loop() -> Module {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let boolean = m.intern_type(Type::Bool);
    let unit = m.intern_type(Type::Unit);
    let reference = m.intern_type(Type::Ref {
        pointee: int,
        access: Access::ReadWrite,
        space: AddressSpace::CpuLocal,
    });
    let c = m.constant(Constant::I32(1));
    let f = m.function(
        "local_loop",
        Signature {
            parameters: vec![boolean],
            result: int,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[boolean], origin()).unwrap();
    let cond = b.parameters(entry).unwrap()[0];
    let header = b.block(&[], origin()).unwrap();
    let exit = b.block(&[int], origin()).unwrap();
    let region = b.region(int, origin());
    b.terminate(entry, Terminator::Br(edge(header, vec![])))
        .unwrap();
    let v = append(&mut b, header, int, Operation::Constant(c));
    let r = append(
        &mut b,
        header,
        reference,
        Operation::LocalAllocInit { region, initial: v },
    );
    append(
        &mut b,
        header,
        unit,
        Operation::Store {
            reference: r,
            value: v,
        },
    );
    let loaded = append(&mut b, header, int, Operation::Load(r));
    b.terminate(
        header,
        Terminator::CondBr {
            condition: cond,
            yes: Edge {
                end_regions: vec![region],
                ..edge(header, vec![])
            },
            no: Edge {
                end_regions: vec![region],
                ..edge(exit, vec![loaded])
            },
        },
    )
    .unwrap();
    let v = b.parameters(exit).unwrap()[0];
    b.terminate(exit, ret(v)).unwrap();
    m
}

fn intrinsic_module() -> Module {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![int],
    });
    let get = m.intrinsic(Intrinsic {
        namespace: Namespace::Array,
        name: "get.i32".into(),
        signature: Signature {
            parameters: vec![array, int],
            result: int,
        },
        targets: vec![Target::Cpu],
        effects: Effects {
            reads_memory: true,
            ..Effects::default()
        },
        constraints: vec![Constraint::ArrayElement {
            array: 0,
            element: int,
        }],
    });
    let abort = m.intrinsic(Intrinsic {
        namespace: Namespace::LinuxIo,
        name: "exit".into(),
        signature: Signature {
            parameters: vec![int],
            result: unit,
        },
        targets: vec![Target::Cpu],
        effects: Effects {
            external: true,
            non_returning: true,
            ..Effects::default()
        },
        constraints: vec![],
    });
    let f = m.function(
        "intrinsics",
        Signature {
            parameters: vec![array, int],
            result: unit,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[array, int], origin()).unwrap();
    let args = b.parameters(entry).unwrap();
    let v = append(
        &mut b,
        entry,
        int,
        Operation::Intrinsic {
            intrinsic: get,
            arguments: args,
        },
    );
    b.terminate(
        entry,
        Terminator::NonReturning {
            intrinsic: abort,
            arguments: vec![v],
            end_regions: vec![],
        },
    )
    .unwrap();
    m
}

#[test]
fn verifier_diagnostics_and_artifacts_preserve_refactor_boundaries() {
    let (base, function, block, value) = identity();
    let mut cases = Vec::new();

    let mut bad = base.clone();
    bad.functions[0].blocks[0].terminator = Some(ret(ValueId {
        function,
        index: 999,
    }));
    cases.push(("id", bad, ErrorKind::Id));

    let mut bad = base.clone();
    bad.types.push(Type::I32);
    cases.push(("type", bad, ErrorKind::Type));

    let mut bad = base.clone();
    let forward = ValueId { function, index: 1 };
    bad.functions[0].blocks[0].instructions.push(Instruction {
        result: Value {
            id: forward,
            ty: TypeId(0),
        },
        operation: Operation::Binary {
            op: BinaryOp::Add,
            lhs: forward,
            rhs: value,
        },
        origin: Origin {
            source: Some(SourceLocation {
                file: "diagnostic.fe".into(),
                line: 7,
                column: 11,
            }),
            operation: "forward addition".into(),
        },
    });
    cases.push(("dominance", bad, ErrorKind::Dominance));

    let mut bad = base.clone();
    bad.functions[0].blocks[0].terminator = None;
    // A later operation failure must not displace missing-terminator reporting.
    let first = verify(&bad).unwrap_err();
    bad.functions[0].blocks[0].instructions.push(Instruction {
        result: Value {
            id: ValueId { function, index: 1 },
            ty: TypeId(0),
        },
        operation: Operation::Load(value),
        origin: Origin::generated("later malformed load"),
    });
    assert_eq!(verify(&bad).unwrap_err(), first);
    cases.push(("control-flow-first-error", bad, ErrorKind::ControlFlow));

    let mut bad = base.clone();
    bad.functions[0].signature.result = bad.intern_type(Type::Unit);
    cases.push(("signature", bad, ErrorKind::Signature));

    let mut bad = base.clone();
    bad.types[0] = Type::StaticBytes;
    bad.functions[0].target = Target::Ptx;
    cases.push(("target", bad, ErrorKind::Target));

    let mut bad = intrinsic_module();
    bad.intrinsics[0].effects.non_returning = true;
    cases.push(("intrinsic", bad, ErrorKind::Intrinsic));

    let mut bad = local_loop();
    let Some(Terminator::CondBr { yes, .. }) = &mut bad.functions[0].blocks[1].terminator else {
        unreachable!()
    };
    yes.end_regions.clear();
    cases.push(("region", bad, ErrorKind::Region));

    let mut bad = Module::default();
    let int = bad.intern_type(Type::I32);
    let callbacks = bad.owned_payload_functions(int).unwrap();
    let rc = bad.intern_type(Type::Resource {
        kind: ResourceKind::Rc { name: "Rc".into() },
        arguments: vec![int],
    });
    let constructor = bad.function(
        "wrong clone callback",
        Signature {
            parameters: vec![int],
            result: rc,
        },
        Target::Cpu,
    );
    let mut builder = FunctionBuilder::new(&mut bad, constructor).unwrap();
    let entry = builder.block(&[int], origin()).unwrap();
    let payload = builder.parameters(entry).unwrap()[0];
    let result = append(
        &mut builder,
        entry,
        rc,
        Operation::RcNew {
            payload,
            clone: callbacks.drop,
            drop: callbacks.drop,
        },
    );
    builder.terminate(entry, ret(result)).unwrap();
    cases.push(("callback", bad, ErrorKind::Type));

    // The same test can capture the original and extracted implementations.
    // Debug includes every public diagnostic field; Display covers presentation.
    let snapshot = std::env::var_os("FELIS_VERIFIER_SNAPSHOT").map(std::path::PathBuf::from);
    if let Some(dir) = &snapshot {
        std::fs::create_dir_all(dir).unwrap();
    }
    for (name, module, kind) in cases {
        let diagnostic = verify(&module).unwrap_err();
        assert_eq!(diagnostic.kind, kind, "{name}: {diagnostic}");
        if name == "dominance" {
            assert_eq!(diagnostic.function, Some(function));
            assert_eq!(diagnostic.block, Some(block));
            assert_eq!(diagnostic.instruction, Some(0));
            assert_eq!(
                diagnostic
                    .origin
                    .as_ref()
                    .unwrap()
                    .source
                    .as_ref()
                    .unwrap()
                    .line,
                7
            );
        }
        if name == "callback" {
            assert_eq!(
                diagnostic.message,
                "Rc constructor clone callback signature"
            );
        }
        if let Some(dir) = &snapshot {
            std::fs::write(
                dir.join(format!("{name}.diagnostic")),
                format!("{diagnostic:?}\n{diagnostic}\n"),
            )
            .unwrap();
        }
    }

    let mut module = Module::default();
    let int = module.intern_type(Type::I32);
    let constant = module.constant(Constant::I32(42));
    let entry = module.function(
        "snapshot entry",
        Signature {
            parameters: vec![],
            result: int,
        },
        Target::Cpu,
    );
    let mut builder = FunctionBuilder::new(&mut module, entry).unwrap();
    let block = builder.block(&[], origin()).unwrap();
    let result = append(&mut builder, block, int, Operation::Constant(constant));
    builder.terminate(block, ret(result)).unwrap();
    let verified = verify(&module).unwrap();
    verify_owned(&module).unwrap();
    let bytes = crate::compile_core_ir_to_elf(&verified, entry).unwrap();
    assert_eq!(
        bytes,
        crate::compile_core_ir_to_elf(&verified, entry).unwrap()
    );
    if let Some(dir) = &snapshot {
        std::fs::write(dir.join("valid.dump"), verified.dump()).unwrap();
        std::fs::write(dir.join("valid.elf"), bytes).unwrap();
    }
}
