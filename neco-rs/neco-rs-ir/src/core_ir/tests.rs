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
fn verifier_rejects_unreachable_block_before_dominance_checks() {
    let (mut m, f, _, value) = identity();
    m.functions[f.0].blocks.push(Block {
        parameters: vec![],
        instructions: vec![],
        terminator: Some(ret(value)),
        origin: origin(),
    });
    let error = fail(&m, ErrorKind::ControlFlow);
    assert_eq!(error.message, "unreachable block");
    assert_eq!(
        error.block,
        Some(BlockId {
            function: f,
            index: 1
        })
    );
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
    let get2 = m.intrinsic(ptx::declaration("tid_x", vec![], int).unwrap());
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

#[test]
fn bitcast_type_target_and_dump_contract() {
    for (from, to, target, allowed) in [
        (Type::I32, Type::F32, Target::Cpu, true),
        (Type::F32, Type::I32, Target::Cpu, true),
        (Type::I32, Type::F32, Target::Ptx, true),
        (Type::F32, Type::I32, Target::Ptx, true),
        (Type::I64, Type::F32, Target::Cpu, false),
        (Type::I32, Type::I32, Target::Cpu, false),
        (Type::Bool, Type::F32, Target::Cpu, false),
        (Type::F32, Type::U8, Target::Cpu, false),
    ] {
        let mut m = Module::default();
        let input = m.intern_type(from);
        let output = m.intern_type(to);
        let f = m.function(
            "bitcast",
            Signature {
                parameters: vec![input],
                result: output,
            },
            target,
        );
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let e = b.block(&[input], origin()).unwrap();
        let v = b.parameters(e).unwrap()[0];
        let op = Operation::Bitcast(v);
        assert_eq!(op.operands(), vec![v]);
        let result = append(&mut b, e, output, op);
        b.terminate(e, ret(result)).unwrap();
        if allowed {
            let verified = verify_owned(&m).unwrap();
            assert!(verified.dump().contains("bitcast %0"));
            assert_eq!(
                m.functions[f.0].blocks[e.index].instructions[0]
                    .operation
                    .effects(&m),
                Effects::default()
            );
        } else {
            fail(&m, ErrorKind::Type);
        }
    }
}

#[test]
fn i64_bit_operations_verify_on_both_targets_without_relaxing_types() {
    for target in [Target::Cpu, Target::Ptx] {
        for op in [BinaryOp::Xor, BinaryOp::Shl, BinaryOp::Shr] {
            let mut m = Module::default();
            let int = m.intern_type(Type::I64);
            let narrow = m.intern_type(Type::I32);
            let f = m.function(
                "bits",
                Signature {
                    parameters: vec![int, int],
                    result: int,
                },
                target,
            );
            let mut b = FunctionBuilder::new(&mut m, f).unwrap();
            let entry = b.block(&[int, int], origin()).unwrap();
            let args = b.parameters(entry).unwrap().to_vec();
            let result = append(
                &mut b,
                entry,
                int,
                Operation::Binary {
                    op,
                    lhs: args[0],
                    rhs: args[1],
                },
            );
            b.terminate(entry, ret(result)).unwrap();
            verify(&m).unwrap();
            verify_owned(&m).unwrap();
            let mut bad = m.clone();
            bad.functions[0].blocks[0].parameters[1].ty = narrow;
            bad.functions[0].signature.parameters[1] = narrow;
            fail(&bad, ErrorKind::Type);
            for ty in [Type::F32, Type::U8, Type::Bool] {
                let mut bad = m.clone();
                bad.types[int.0] = ty;
                fail(&bad, ErrorKind::Type);
            }
        }
    }
}

#[test]
fn unsigned_ir_types_constants_profiles_and_operand_identity() {
    for target in [Target::Cpu, Target::Ptx] {
        for (unsigned, signed, constant) in [
            (Type::U32, Type::I32, Constant::U32(u32::MAX)),
            (Type::U64, Type::I64, Constant::U64(u64::MAX)),
        ] {
            assert_eq!(constant.ty(), unsigned);
            for op in [
                BinaryOp::Add,
                BinaryOp::Sub,
                BinaryOp::Mul,
                BinaryOp::Div,
                BinaryOp::Rem,
                BinaryOp::Xor,
                BinaryOp::Shl,
                BinaryOp::Shr,
            ] {
                assert!(op.allows(&unsigned, target));
            }
            assert!(comparison_allowed(&unsigned, target));
            assert!(!conversion_allowed(&unsigned, &Type::F32, target));
            assert!(!conversion_allowed(&Type::F32, &unsigned, target));
            let mut m = Module::default();
            let u = m.intern_type(unsigned);
            let i = m.intern_type(signed);
            let k = m.constant(constant);
            let f = m.function(
                "unsigned",
                Signature {
                    parameters: vec![u, i],
                    result: u,
                },
                target,
            );
            let mut b = FunctionBuilder::new(&mut m, f).unwrap();
            let entry = b.block(&[u, i], origin()).unwrap();
            let args = b.parameters(entry).unwrap().to_vec();
            let v = append(&mut b, entry, u, Operation::Constant(k));
            let result = append(
                &mut b,
                entry,
                u,
                Operation::Binary {
                    op: BinaryOp::Add,
                    lhs: args[0],
                    rhs: v,
                },
            );
            b.terminate(entry, ret(result)).unwrap();
            verify(&m).unwrap();
            assert!(
                Operation::Binary {
                    op: BinaryOp::Div,
                    lhs: args[0],
                    rhs: v
                }
                .effects(&m)
                .may_trap
            );
            assert!(
                Operation::Binary {
                    op: BinaryOp::Rem,
                    lhs: args[0],
                    rhs: v
                }
                .effects(&m)
                .may_trap
            );
            m.functions[f.0].blocks[entry.index].instructions[1].operation = Operation::Binary {
                op: BinaryOp::Add,
                lhs: args[0],
                rhs: args[1],
            };
            assert!(verify(&m).is_err());
        }
    }
}

#[test]
fn ptx_mma_rejects_forged_signatures_and_effects() {
    for opcode in ["mma_bf16", "mma_f16"] {
        check_mma_contract(opcode);
    }
}

fn check_mma_contract(opcode: &str) {
    let mut m = Module::default();
    let u = m.intern_type(Type::U32);
    let f = m.intern_type(Type::F32);
    let a = m.intern_type(Type::Tuple(vec![u; 4]));
    let b = m.intern_type(Type::Tuple(vec![u; 2]));
    let c = m.intern_type(Type::Tuple(vec![f; 4]));
    m.intrinsic(ptx::declaration(opcode, vec![a, b, c], c).unwrap());
    verify(&m).unwrap();
    let mut forged = m.clone();
    forged.intrinsics[0].effects.external = false;
    fail(&forged, ErrorKind::Intrinsic);
    for (parameters, result) in [(vec![a, b], c), (vec![b, a, c], c), (vec![a, b, c], a)] {
        let mut forged = Module {
            types: m.types.clone(),
            ..Module::default()
        };
        forged.intrinsic(ptx::declaration(opcode, parameters, result).unwrap());
        fail(&forged, ErrorKind::Intrinsic);
    }
}

#[test]
fn ptx_mma_forged_cfg_participation_and_reconvergence() {
    for opcode in ["mma_bf16", "mma_f16"] {
        check_mma_participation(opcode);
    }
}

fn check_mma_participation(opcode: &str) {
    let mut m = Module::default();
    let u = m.intern_type(Type::U32);
    let float = m.intern_type(Type::F32);
    let int = m.intern_type(Type::I32);
    let boolean = m.intern_type(Type::Bool);
    let a = m.intern_type(Type::Tuple(vec![u; 4]));
    let b = m.intern_type(Type::Tuple(vec![u; 2]));
    let c = m.intern_type(Type::Tuple(vec![float; 4]));
    let mma = m.intrinsic(ptx::declaration(opcode, vec![a, b, c], c).unwrap());
    let lane = m.intrinsic(ptx::declaration("lane_id", vec![], int).unwrap());
    let zero = m.constant(Constant::I32(0));
    let f = m.function(
        "collective",
        Signature {
            parameters: vec![a, b, c, boolean],
            result: c,
        },
        Target::Ptx,
    );
    let mut builder = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = builder.block(&[a, b, c, boolean], origin()).unwrap();
    let args = builder.parameters(entry).unwrap();
    let yes = builder.block(&[], origin()).unwrap();
    let no = builder.block(&[], origin()).unwrap();
    let join = builder.block(&[], origin()).unwrap();
    let lane = append(
        &mut builder,
        entry,
        int,
        Operation::Intrinsic {
            intrinsic: lane,
            arguments: vec![],
        },
    );
    let zero = append(&mut builder, entry, int, Operation::Constant(zero));
    let varying = append(
        &mut builder,
        entry,
        boolean,
        Operation::Compare {
            op: Comparison::Eq,
            lhs: lane,
            rhs: zero,
        },
    );
    builder
        .terminate(
            entry,
            Terminator::CondBr {
                condition: args[3],
                yes: edge(yes, vec![]),
                no: edge(no, vec![]),
            },
        )
        .unwrap();
    append(
        &mut builder,
        yes,
        c,
        Operation::Intrinsic {
            intrinsic: mma,
            arguments: args[..3].to_vec(),
        },
    );
    builder
        .terminate(yes, Terminator::Br(edge(join, vec![])))
        .unwrap();
    builder
        .terminate(no, Terminator::Br(edge(join, vec![])))
        .unwrap();
    builder.terminate(join, ret(args[2])).unwrap();
    verify(&m).unwrap(); // Uniform branch: all lanes take the same arm.
    let Terminator::CondBr { condition, .. } = m.functions[f.0].blocks[entry.index]
        .terminator
        .as_mut()
        .unwrap()
    else {
        panic!()
    };
    *condition = varying;
    fail(&m, ErrorKind::ControlFlow); // Forged valid types do not prove participation.
    let mma = m.functions[f.0].blocks[yes.index].instructions.remove(0);
    m.functions[f.0].blocks[join.index].instructions.push(mma);
    verify(&m).unwrap(); // Collective after finite reconvergence.
    let mut trap = m.clone();
    trap.functions[f.0].blocks[no.index].terminator = Some(Terminator::Trap {
        end_regions: vec![],
    });
    fail(&trap, ErrorKind::ControlFlow);
    let mut cycle = m.clone();
    cycle.functions[f.0].blocks[no.index].terminator = Some(Terminator::Br(edge(no, vec![])));
    fail(&cycle, ErrorKind::ControlFlow);
    // A malformed callee is diagnosed structurally before interprocedural analysis.
    let mut bad = m.clone();
    bad.functions[f.0].blocks[no.index].terminator = Some(Terminator::Br(edge(
        BlockId {
            function: f,
            index: 999,
        },
        vec![],
    )));
    assert!(verify(&bad).is_err());
}

#[test]
fn ptx_shared_intrinsic_effects_types_and_space_are_canonical() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let float = m.intern_type(Type::F32);
    let unit = m.intern_type(Type::Unit);
    let shared = m.intern_type(Type::Resource {
        kind: ResourceKind::SharedView,
        arguments: vec![int],
    });
    let global = m.intern_type(Type::Resource {
        kind: ResourceKind::DeviceView,
        arguments: vec![int],
    });
    let pair = m.intern_type(Type::Tuple(vec![shared, int]));
    for (name, parameters, result) in [
        ("shared_i32", vec![int], shared),
        ("shared_get", vec![shared, int], pair),
        ("shared_set", vec![shared, int, int], shared),
        ("shared_end", vec![shared], unit),
        ("block_barrier", vec![unit], unit),
    ] {
        let d = ptx::declaration(name, parameters, result).unwrap();
        assert_eq!(ptx::decode(&m, &d), Some(name));
        if name == "block_barrier" {
            assert!(d.effects.external && d.effects.reads_memory && d.effects.writes_memory);
        }
        if name == "shared_set" {
            assert!(d.effects.writes_memory);
        }
        if name == "shared_get" {
            assert!(d.effects.reads_memory);
        }
        let id = m.intrinsic(d);
        verify(&m).unwrap();
        let mut forged = m.clone();
        forged.intrinsics[id.0].effects = Effects::default();
        fail(&forged, ErrorKind::Intrinsic);
    }
    for (name, parameters, result) in [
        ("device_set", vec![shared, int, int], shared),
        ("shared_set", vec![global, int, int], global),
        ("shared_set", vec![shared, int, float], shared),
        ("shared_f32", vec![int], shared),
        ("block_barrier", vec![int], unit),
        ("block_barrier", vec![], unit),
    ] {
        let d = ptx::declaration(name, parameters, result).unwrap();
        assert_eq!(ptx::decode(&m, &d), None, "{name}");
    }
    let mut bad = m.clone();
    bad.intern_type(Type::Resource {
        kind: ResourceKind::SharedView,
        arguments: vec![global],
    });
    fail(&bad, ErrorKind::Type);
}

#[test]
fn ptx_barrier_raw_ir_checks_block_participation() {
    for (register, accepted) in [
        ("tid_x", false),
        ("lane_id", false),
        ("ctaid_x", true),
        ("ntid_x", true),
    ] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let boolean = m.intern_type(Type::Bool);
        let unit = m.intern_type(Type::Unit);
        let register = m.intrinsic(ptx::declaration(register, vec![], int).unwrap());
        let barrier = m.intrinsic(ptx::declaration("block_barrier", vec![unit], unit).unwrap());
        let zero = m.constant(Constant::I32(0));
        let nothing = m.constant(Constant::Unit);
        let f = m.function(
            "barrier",
            Signature {
                parameters: vec![],
                result: unit,
            },
            Target::Ptx,
        );
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let entry = b.block(&[], origin()).unwrap();
        let yes = b.block(&[], origin()).unwrap();
        let no = b.block(&[], origin()).unwrap();
        let join = b.block(&[], origin()).unwrap();
        let thread = append(
            &mut b,
            entry,
            int,
            Operation::Intrinsic {
                intrinsic: register,
                arguments: vec![],
            },
        );
        let zero = append(&mut b, entry, int, Operation::Constant(zero));
        let nothing = append(&mut b, entry, unit, Operation::Constant(nothing));
        let cond = append(
            &mut b,
            entry,
            boolean,
            Operation::Compare {
                op: Comparison::Eq,
                lhs: thread,
                rhs: zero,
            },
        );
        b.terminate(
            entry,
            Terminator::CondBr {
                condition: cond,
                yes: edge(yes, vec![]),
                no: edge(no, vec![]),
            },
        )
        .unwrap();
        append(
            &mut b,
            yes,
            unit,
            Operation::Intrinsic {
                intrinsic: barrier,
                arguments: vec![nothing],
            },
        );
        b.terminate(yes, Terminator::Br(edge(join, vec![])))
            .unwrap();
        b.terminate(no, Terminator::Br(edge(join, vec![]))).unwrap();
        b.terminate(join, ret(nothing)).unwrap();
        if accepted {
            verify(&m).unwrap();
        } else {
            fail(&m, ErrorKind::ControlFlow);
        }
    }
}

#[test]
fn ptx_shared_rejects_raw_entry_reexecution() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let view = m.intern_type(Type::Resource {
        kind: ResourceKind::SharedView,
        arguments: vec![int],
    });
    let alloc = m.intrinsic(ptx::declaration("shared_i32", vec![int], view).unwrap());
    let end = m.intrinsic(ptx::declaration("shared_end", vec![view], unit).unwrap());
    let length = m.constant(Constant::I32(64));
    let f = m.function(
        "bad_entry",
        Signature {
            parameters: vec![],
            result: unit,
        },
        Target::Ptx,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[], origin()).unwrap();
    let len = append(&mut b, entry, int, Operation::Constant(length));
    let s = append(
        &mut b,
        entry,
        view,
        Operation::Intrinsic {
            intrinsic: alloc,
            arguments: vec![len],
        },
    );
    append(
        &mut b,
        entry,
        unit,
        Operation::Intrinsic {
            intrinsic: end,
            arguments: vec![s],
        },
    );
    b.terminate(entry, Terminator::Br(edge(entry, vec![])))
        .unwrap();
    let error = verify(&m).unwrap_err();
    assert_eq!(error.kind, ErrorKind::ControlFlow);
    assert!(error.message.contains("branch to entry"), "{error}");
}

#[test]
fn builtin_never_core_boundary_rejects_values_and_returning_callees() {
    let (mut m, returning, _, _) = identity();
    let never = m.intern_type(Type::Never);
    let int = m.intern_type(Type::I32);
    let caller = m.function(
        "terminal",
        Signature {
            parameters: vec![int],
            result: never,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, caller).unwrap();
    let entry = b.block(&[int], origin()).unwrap();
    let value = b.parameters(entry).unwrap()[0];
    b.terminate(
        entry,
        Terminator::CallNever {
            function: returning,
            arguments: vec![value],
            end_regions: vec![],
        },
    )
    .unwrap();
    assert!(verify(&m).unwrap_err().to_string().contains("never result"));
    m.functions[returning.0].signature.result = never;
    assert!(
        verify(&m)
            .unwrap_err()
            .to_string()
            .contains("return type mismatch")
    );
    m.functions[returning.0].blocks[0].terminator = Some(Terminator::Trap {
        end_regions: vec![],
    });
    verify(&m).unwrap();
    verify_owned(&m).unwrap();
    let mut invalid = m.clone();
    invalid.functions[returning.0].blocks[0].parameters[0].ty = never;
    invalid.functions[returning.0].signature.parameters[0] = never;
    assert!(
        verify(&invalid)
            .unwrap_err()
            .to_string()
            .contains("never has no SSA value")
    );
}
