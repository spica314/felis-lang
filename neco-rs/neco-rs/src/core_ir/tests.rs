use super::*;

fn origin() -> Origin {
    Origin::generated("test")
}
fn edge(block: BlockId, arguments: Vec<ValueId>) -> Edge {
    Edge {
        block,
        arguments,
        end_regions: vec![],
    }
}
fn ret(value: ValueId) -> Terminator {
    Terminator::Return {
        value,
        end_regions: vec![],
    }
}
fn append(b: &mut FunctionBuilder<'_>, block: BlockId, ty: TypeId, op: Operation) -> ValueId {
    b.append(block, ty, op, origin()).unwrap()
}
fn fail(m: &Module, kind: ErrorKind) -> Diagnostic {
    let e = verify(m).unwrap_err();
    assert_eq!(e.kind, kind, "{e}");
    e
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
#[test]
fn verified_boundary_and_stable_dump() {
    let (m, _, _, _) = identity();
    fn backend_input(m: VerifiedModule<'_>) -> String {
        m.dump()
    }
    let dump = backend_input(verify(&m).unwrap());
    assert_eq!(dump, verify(&m.clone()).unwrap().dump());
    assert_eq!(
        dump,
        "type t0 = I32\nfn @0 \"identity\" [TypeId(0)] -> t0 [Cpu, X86Sse] entry=b0 {\nb0(%0: t0):\n  return %0 end []\n}\n"
    );
}
#[test]
fn swap_loop_calls_and_aggregate_values() {
    let (mut m, identity, _, _) = identity();
    let int = TypeId(0);
    let boolean = m.intern_type(Type::Bool);
    let tuple = m.intern_type(Type::Tuple(vec![int]));
    let nested = m.intern_type(Type::Tuple(vec![tuple, int]));
    let empty = m.intern_type(Type::Struct {
        name: "Empty".into(),
        fields: vec![],
    });
    let structure = m.intern_type(Type::Struct {
        name: "State".into(),
        fields: vec![nested, empty],
    });
    let zero = m.constant(Constant::I32(0));
    let one = m.constant(Constant::I32(1));
    let f = m.function(
        "swap",
        Signature {
            parameters: vec![int],
            result: int,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[int], origin()).unwrap();
    let n = b.parameters(entry).unwrap()[0];
    let header = b.block(&[int, int, int], origin()).unwrap();
    let state = b.parameters(header).unwrap();
    let step = b.block(&[], origin()).unwrap();
    let exit = b.block(&[int], origin()).unwrap();
    let zero = append(&mut b, entry, int, Operation::Constant(zero));
    let one = append(&mut b, entry, int, Operation::Constant(one));
    b.terminate(entry, Terminator::Br(edge(header, vec![zero, zero, one])))
        .unwrap();
    let done = append(
        &mut b,
        header,
        boolean,
        Operation::Compare {
            op: Comparison::Eq,
            lhs: state[0],
            rhs: n,
        },
    );
    b.terminate(
        header,
        Terminator::CondBr {
            condition: done,
            yes: edge(exit, vec![state[1]]),
            no: edge(step, vec![]),
        },
    )
    .unwrap();
    let next = append(
        &mut b,
        step,
        int,
        Operation::Binary {
            op: BinaryOp::Add,
            lhs: state[0],
            rhs: one,
        },
    );
    b.terminate(
        step,
        Terminator::Br(edge(header, vec![next, state[2], state[1]])),
    )
    .unwrap();
    let result = b.parameters(exit).unwrap()[0];
    let call = append(
        &mut b,
        exit,
        int,
        Operation::Call {
            function: identity,
            arguments: vec![result],
        },
    );
    let t = append(&mut b, exit, tuple, Operation::Aggregate(vec![call]));
    let t = append(&mut b, exit, nested, Operation::Aggregate(vec![t, call]));
    let e = append(&mut b, exit, empty, Operation::Aggregate(vec![]));
    let s = append(&mut b, exit, structure, Operation::Aggregate(vec![t, e]));
    let t = append(
        &mut b,
        exit,
        nested,
        Operation::Project {
            aggregate: s,
            field: 0,
        },
    );
    let v = append(
        &mut b,
        exit,
        int,
        Operation::Project {
            aggregate: t,
            field: 1,
        },
    );
    b.terminate(exit, ret(v)).unwrap();
    let dump = verify(&m).unwrap().dump();
    assert!(dump.contains("br b1(%8, %3, %2)"), "{dump}");
    assert!(dump.contains("call @0"));
}
#[test]
fn rejects_bad_ids_definitions_and_control_flow_without_panicking() {
    let (m, f, entry, v) = identity();
    let mut bad = m.clone();
    bad.functions[0].blocks[0].terminator = None;
    let e = fail(&bad, ErrorKind::ControlFlow);
    assert_eq!(e.block, Some(entry));
    assert!(e.origin.is_some());
    let mut bad = m.clone();
    bad.functions[0].blocks[0].parameters[0].ty = TypeId(999);
    fail(&bad, ErrorKind::Signature);
    for value in [
        ValueId {
            function: f,
            index: 999,
        },
        ValueId {
            function: FunctionId(1),
            index: v.index,
        },
    ] {
        let mut bad = m.clone();
        bad.functions[0].blocks[0].terminator = Some(ret(value));
        fail(&bad, ErrorKind::Id);
    }
    let mut bad = m.clone();
    bad.functions[0].blocks[0].parameters.push(Value {
        id: v,
        ty: TypeId(0),
    });
    bad.functions[0].signature.parameters.push(TypeId(0));
    fail(&bad, ErrorKind::Definition);
    let mut bad = m.clone();
    bad.functions[0].blocks[0].terminator = Some(Terminator::Br(edge(entry, vec![v])));
    fail(&bad, ErrorKind::ControlFlow);
    let mut bad = m.clone();
    bad.functions[0].blocks[0].terminator = Some(Terminator::Br(edge(
        BlockId {
            function: FunctionId(1),
            index: 0,
        },
        vec![v],
    )));
    fail(&bad, ErrorKind::Id);
    let mut bad = m.clone();
    let extra = bad.functions[0].blocks[0].clone();
    bad.functions[0].blocks.push(extra);
    bad.functions[0].blocks[1].parameters.clear();
    fail(&bad, ErrorKind::ControlFlow);
    let mut bad = m.clone();
    bad.functions[0].signature.result = bad.intern_type(Type::Unit);
    fail(&bad, ErrorKind::Signature);
}
#[test]
fn rejects_forward_use_and_reports_instruction_source() {
    let (mut m, f, _, v) = identity();
    let src = Origin {
        source: Some(SourceLocation {
            file: "test.fe".into(),
            line: 2,
            column: 3,
        }),
        operation: "addition".into(),
    };
    m.functions[0].blocks[0].instructions.push(Instruction {
        result: Value {
            id: ValueId {
                function: f,
                index: 1,
            },
            ty: TypeId(0),
        },
        operation: Operation::Binary {
            op: BinaryOp::Add,
            lhs: ValueId {
                function: f,
                index: 2,
            },
            rhs: v,
        },
        origin: src.clone(),
    });
    m.functions[0].blocks[0].instructions.push(Instruction {
        result: Value {
            id: ValueId {
                function: f,
                index: 2,
            },
            ty: TypeId(0),
        },
        operation: Operation::Convert(v),
        origin: origin(),
    });
    let e = fail(&m, ErrorKind::Dominance);
    assert_eq!(e.instruction, Some(0));
    assert_eq!(e.origin, Some(src));
}
fn diamond() -> (Module, ValueId) {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let boolean = m.intern_type(Type::Bool);
    let c = m.constant(Constant::I32(1));
    let f = m.function(
        "diamond",
        Signature {
            parameters: vec![boolean],
            result: int,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[boolean], origin()).unwrap();
    let cond = b.parameters(entry).unwrap()[0];
    let left = b.block(&[], origin()).unwrap();
    let right = b.block(&[], origin()).unwrap();
    let join = b.block(&[int], origin()).unwrap();
    b.terminate(
        entry,
        Terminator::CondBr {
            condition: cond,
            yes: edge(left, vec![]),
            no: edge(right, vec![]),
        },
    )
    .unwrap();
    let l = append(&mut b, left, int, Operation::Constant(c));
    let r = append(&mut b, right, int, Operation::Constant(c));
    b.terminate(left, Terminator::Br(edge(join, vec![l])))
        .unwrap();
    b.terminate(right, Terminator::Br(edge(join, vec![r])))
        .unwrap();
    let v = b.parameters(join).unwrap()[0];
    b.terminate(join, ret(v)).unwrap();
    (m, l)
}
#[test]
fn dominance_and_edge_signatures() {
    let (m, l) = diamond();
    verify(&m).unwrap();
    let mut bad = m.clone();
    bad.functions[0].blocks[3].terminator = Some(ret(l));
    fail(&bad, ErrorKind::Dominance);
    for args in [vec![], vec![m.functions[0].blocks[0].parameters[0].id]] {
        let mut bad = m.clone();
        if let Some(Terminator::Br(e)) = &mut bad.functions[0].blocks[1].terminator {
            e.arguments = args;
        }
        fail(&bad, ErrorKind::Signature);
    }
}
#[test]
fn calls_and_nominal_types_are_checked() {
    let (mut m, f, _, v) = identity();
    let int = TypeId(0);
    m.functions[0].blocks[0].instructions.push(Instruction {
        result: Value {
            id: ValueId {
                function: f,
                index: 1,
            },
            ty: int,
        },
        operation: Operation::Call {
            function: f,
            arguments: vec![v],
        },
        origin: origin(),
    });
    verify(&m).unwrap();
    let mut bad = m.clone();
    bad.functions[0].blocks[0].instructions[0].operation = Operation::Call {
        function: f,
        arguments: vec![],
    };
    fail(&bad, ErrorKind::Signature);
    let mut bad = m.clone();
    bad.functions[0].blocks[0].instructions[0].operation = Operation::Call {
        function: FunctionId(99),
        arguments: vec![v],
    };
    fail(&bad, ErrorKind::Id);
    let a = m.intern_type(Type::Struct {
        name: "A".into(),
        fields: vec![],
    });
    let b = m.intern_type(Type::Struct {
        name: "B".into(),
        fields: vec![],
    });
    assert_ne!(a, b);
    let unit = m.intern_type(Type::Unit);
    assert_ne!(a, unit);
    m.functions[0].signature.result = b;
    m.functions[0].blocks[0].instructions[0].result.ty = a;
    m.functions[0].blocks[0].instructions[0].operation = Operation::Aggregate(vec![]);
    m.functions[0].blocks[0].terminator = Some(ret(ValueId {
        function: f,
        index: 1,
    }));
    fail(&m, ErrorKind::Signature);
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
#[test]
fn local_lifetime_and_memory_effects() {
    let m = local_loop();
    verify(&m).unwrap();
    let alloc = &m.functions[0].blocks[1].instructions[1].operation;
    assert!(alloc.effects(&m).allocates);
    assert!(alloc.effects(&m).writes_memory);
    let mut bad = m.clone();
    if let Some(Terminator::CondBr { yes, .. }) = &mut bad.functions[0].blocks[1].terminator {
        yes.end_regions.clear();
    }
    fail(&bad, ErrorKind::Region);
    let mut bad = m.clone();
    if let Type::Ref { access, .. } = &mut bad.types[3] {
        *access = Access::ReadOnly;
    }
    fail(&bad, ErrorKind::Type);
    let mut bad = m.clone();
    if let Type::Ref { space, .. } = &mut bad.types[3] {
        *space = AddressSpace::PtxGlobal;
    }
    fail(&bad, ErrorKind::Target);
    let mut bad = m.clone();
    if let Operation::LocalAllocInit { region, .. } =
        &mut bad.functions[0].blocks[1].instructions[1].operation
    {
        region.function = FunctionId(99);
    }
    fail(&bad, ErrorKind::Region);
    let mut bad = m.clone();
    if let Some(Terminator::CondBr { no, .. }) = &mut bad.functions[0].blocks[1].terminator {
        no.end_regions.push(no.end_regions[0]);
    }
    fail(&bad, ErrorKind::Region);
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
fn intrinsic_declarations_calls_and_nonreturning_boundary() {
    let m = intrinsic_module();
    let dump = verify(&m).unwrap().dump();
    assert!(dump.contains("noreturn #1"));
    assert!(dump.contains("Array::\"get.i32\""));
    let mut bad = m.clone();
    bad.intrinsics[0].constraints = vec![Constraint::ArrayElement {
        array: 0,
        element: TypeId(1),
    }];
    fail(&bad, ErrorKind::Intrinsic);
    let mut bad = m.clone();
    bad.intrinsics[0].constraints = vec![Constraint::Reference {
        parameter: 0,
        access: Access::ReadWrite,
        space: AddressSpace::CpuHeap,
    }];
    fail(&bad, ErrorKind::Intrinsic);
    let mut bad = m.clone();
    bad.intrinsics[0].effects.non_returning = true;
    fail(&bad, ErrorKind::Intrinsic);
    let mut bad = m.clone();
    bad.intrinsics[1].effects.non_returning = false;
    fail(&bad, ErrorKind::Intrinsic);
    let mut bad = m.clone();
    if let Operation::Intrinsic { intrinsic, .. } =
        &mut bad.functions[0].blocks[0].instructions[0].operation
    {
        *intrinsic = IntrinsicId(99);
    }
    fail(&bad, ErrorKind::Intrinsic);
    let mut bad = m.clone();
    bad.intrinsics[0].targets = vec![Target::Ptx];
    fail(&bad, ErrorKind::Target);
    let mut bad = m.clone();
    if let Operation::Intrinsic { arguments, .. } =
        &mut bad.functions[0].blocks[0].instructions[0].operation
    {
        arguments.pop();
    }
    fail(&bad, ErrorKind::Signature);
}
#[test]
fn ptx_device_references_and_numeric_table() {
    let mut m = Module::default();
    let float = m.intern_type(Type::F32);
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let r = m.intern_type(Type::Ref {
        pointee: float,
        access: Access::ReadWrite,
        space: AddressSpace::PtxGlobal,
    });
    let bits = m.constant(Constant::F32Bits(0x80000000));
    let f = m.function(
        "device",
        Signature {
            parameters: vec![r],
            result: unit,
        },
        Target::Ptx,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[r], origin()).unwrap();
    let r = b.parameters(entry).unwrap()[0];
    let v = append(&mut b, entry, float, Operation::Constant(bits));
    let v = append(
        &mut b,
        entry,
        float,
        Operation::Binary {
            op: BinaryOp::Add,
            lhs: v,
            rhs: v,
        },
    );
    append(&mut b, entry, int, Operation::Convert(v));
    let u = append(
        &mut b,
        entry,
        unit,
        Operation::Store {
            reference: r,
            value: v,
        },
    );
    b.terminate(entry, ret(u)).unwrap();
    assert!(verify(&m).unwrap().dump().contains("f32.bits 0x80000000"));
    let mut bad = m.clone();
    if let Operation::Binary { op, .. } = &mut bad.functions[0].blocks[0].instructions[1].operation
    {
        *op = BinaryOp::Xor;
    }
    fail(&bad, ErrorKind::Type);
    assert!(!BinaryOp::Rem.allows(&Type::I64, Target::Ptx));
    assert!(BinaryOp::Rem.allows(&Type::I64, Target::Cpu));
    assert!(!conversion_allowed(&Type::F32, &Type::I64, Target::Ptx));
    assert!(!comparison_allowed(&Type::U8, Target::Ptx));
}
#[test]
fn builder_refuses_foreign_blocks_and_closed_blocks() {
    let (mut m, f, entry, v) = identity();
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    assert!(b.terminate(entry, ret(v)).is_err());
    assert!(
        b.append(entry, TypeId(0), Operation::Load(v), origin())
            .is_err()
    );
    assert!(
        b.parameters(BlockId {
            function: FunctionId(99),
            index: 0
        })
        .is_err()
    );
}
#[test]
fn malformed_types_and_constants_are_diagnostics() {
    let (m, _, _, _) = identity();
    let mut bad = m.clone();
    bad.types.push(Type::Tuple(vec![TypeId(99)]));
    fail(&bad, ErrorKind::Id);
    let mut bad = m.clone();
    bad.types.push(Type::Tuple(vec![TypeId(1)]));
    fail(&bad, ErrorKind::Type);
    let mut bad = m.clone();
    bad.types.push(Type::I32);
    fail(&bad, ErrorKind::Type);
    let mut bad = m.clone();
    bad.types.push(Type::Resource {
        kind: ResourceKind::PathBuf,
        arguments: vec![TypeId(0)],
    });
    fail(&bad, ErrorKind::Type);
}

#[test]
fn checks_constant_projection_and_result_types() {
    let (mut m, f, _, _) = identity();
    let c = m.constant(Constant::Bool(false));
    let result = Value {
        id: ValueId {
            function: f,
            index: 1,
        },
        ty: TypeId(0),
    };
    m.functions[0].blocks[0].instructions.push(Instruction {
        result,
        operation: Operation::Constant(c),
        origin: origin(),
    });
    fail(&m, ErrorKind::Type);
    m.functions[0].blocks[0].instructions[0].operation = Operation::Constant(ConstantId(999));
    fail(&m, ErrorKind::Id);
    m.functions[0].blocks[0].instructions[0].operation = Operation::Project {
        aggregate: ValueId {
            function: f,
            index: 0,
        },
        field: 99,
    };
    fail(&m, ErrorKind::Type);
    let empty = m.intern_type(Type::Tuple(vec![]));
    m.functions[0].blocks[0].parameters[0].ty = empty;
    m.functions[0].signature.parameters[0] = empty;
    fail(&m, ErrorKind::Type);
}

#[test]
fn local_regions_must_end_at_exit_and_cannot_be_used_after_end() {
    let mut m = local_loop();
    let r = m.functions[0].blocks[1].instructions[1].result.id;
    let int = TypeId(0);
    // The exit is reached after the local region ended, despite ordinary SSA dominance.
    m.functions[0].blocks[2].instructions.push(Instruction {
        result: Value {
            id: ValueId {
                function: r.function,
                index: 20,
            },
            ty: int,
        },
        operation: Operation::Load(r),
        origin: origin(),
    });
    fail(&m, ErrorKind::Region);
    let mut m = local_loop();
    if let Some(Terminator::CondBr { no, .. }) = &mut m.functions[0].blocks[1].terminator {
        no.end_regions.clear();
    }
    fail(&m, ErrorKind::Region);
    let region = RegionId {
        function: FunctionId(0),
        index: 0,
    };
    if let Some(Terminator::Return { end_regions, .. }) = &mut m.functions[0].blocks[2].terminator {
        end_regions.push(region);
    }
    verify(&m).unwrap();
    let extra = m.functions[0].regions[0].clone();
    m.functions[0].regions.push(extra);
    fail(&m, ErrorKind::Region);
}

#[test]
fn reference_constraints_and_intrinsic_target_are_enforced() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let r = m.intern_type(Type::Ref {
        pointee: int,
        access: Access::ReadOnly,
        space: AddressSpace::CpuHeap,
    });
    let get = m.intrinsic(Intrinsic {
        namespace: Namespace::Array,
        name: "read".into(),
        signature: Signature {
            parameters: vec![r],
            result: int,
        },
        targets: vec![Target::Cpu],
        effects: Effects {
            reads_memory: true,
            ..Effects::default()
        },
        constraints: vec![Constraint::Reference {
            parameter: 0,
            access: Access::ReadOnly,
            space: AddressSpace::CpuHeap,
        }],
    });
    verify(&m).unwrap();
    m.intrinsics[0].constraints[0] = Constraint::Reference {
        parameter: 0,
        access: Access::ReadWrite,
        space: AddressSpace::CpuHeap,
    };
    fail(&m, ErrorKind::Intrinsic);
    m.intrinsics.clear();
    let get2 = m.intrinsic(Intrinsic {
        namespace: Namespace::Ptx,
        name: "tid.x".into(),
        signature: Signature {
            parameters: vec![],
            result: int,
        },
        targets: vec![Target::Ptx],
        effects: Effects::default(),
        constraints: vec![],
    });
    assert_eq!(get, get2);
    let f = m.function(
        "wrong_target",
        Signature {
            parameters: vec![],
            result: int,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[], origin()).unwrap();
    let v = append(
        &mut b,
        entry,
        int,
        Operation::Intrinsic {
            intrinsic: get2,
            arguments: vec![],
        },
    );
    b.terminate(entry, ret(v)).unwrap();
    fail(&m, ErrorKind::Target);
    m.functions[0].target = Target::Ptx;
    verify(&m).unwrap();
    let duplicate = m.intrinsics[0].clone();
    m.intrinsics.push(duplicate);
    fail(&m, ErrorKind::Intrinsic);
}

#[test]
fn cross_target_calls_and_non_bool_conditions_are_rejected() {
    let (mut m, f, _, v) = identity();
    let callee = m.function(
        "ptx",
        Signature {
            parameters: vec![TypeId(0)],
            result: TypeId(0),
        },
        Target::Ptx,
    );
    let mut b = FunctionBuilder::new(&mut m, callee).unwrap();
    let entry = b.block(&[TypeId(0)], origin()).unwrap();
    let p = b.parameters(entry).unwrap()[0];
    b.terminate(entry, ret(p)).unwrap();
    m.functions[0].blocks[0].instructions.push(Instruction {
        result: Value {
            id: ValueId {
                function: f,
                index: 1,
            },
            ty: TypeId(0),
        },
        operation: Operation::Call {
            function: callee,
            arguments: vec![v],
        },
        origin: origin(),
    });
    fail(&m, ErrorKind::Target);
    let (mut m, _) = diamond();
    m.functions[0].signature.parameters[0] = TypeId(0);
    m.functions[0].blocks[0].parameters[0].ty = TypeId(0);
    fail(&m, ErrorKind::Type);
}
