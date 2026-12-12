use super::*;
fn o() -> Origin {
    Origin::generated("owned fixture")
}
fn ret(v: ValueId) -> Terminator {
    Terminator::Return {
        value: v,
        end_regions: vec![],
    }
}
fn basic() -> Module {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![int],
    });
    let new = m
        .owned_array_intrinsic(ArrayIntrinsic::New, array, int)
        .unwrap();
    let free = m
        .owned_array_intrinsic(ArrayIntrinsic::Free, array, int)
        .unwrap();
    let one = m.constant(Constant::I32(1));
    let f = m.function(
        "owned",
        Signature {
            parameters: vec![],
            result: unit,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[], o()).unwrap();
    let n = b.append(entry, int, Operation::Constant(one), o()).unwrap();
    let a = b
        .append(
            entry,
            array,
            Operation::Intrinsic {
                intrinsic: new,
                arguments: vec![n],
            },
            o(),
        )
        .unwrap();
    let u = b
        .append(
            entry,
            unit,
            Operation::Intrinsic {
                intrinsic: free,
                arguments: vec![a],
            },
            o(),
        )
        .unwrap();
    b.terminate(entry, ret(u)).unwrap();
    m
}
#[test]
fn owned_ir_metadata_and_double_consumption() {
    let m = basic();
    verify_owned(&m).unwrap();
    assert!(m.intrinsics[0].effects.allocates);
    assert!(m.intrinsics[1].effects.frees);
    assert!(!m.intrinsics[0].effects.external);
    let mut bad = m.clone();
    bad.intrinsics[0].effects.may_trap = false;
    assert_eq!(verify_owned(&bad).unwrap_err().kind, ErrorKind::Ownership);
    let mut bad = m.clone();
    let mut second = bad.functions[0].blocks[0].instructions[2].clone();
    second.result.id.index = 3;
    bad.functions[0].blocks[0].instructions.push(second);
    assert!(verify(&bad).is_ok());
    assert_eq!(verify_owned(&bad).unwrap_err().kind, ErrorKind::Ownership);
    let mut bad = m;
    bad.functions[0].blocks[0].instructions[2].operation = Operation::Constant(ConstantId(1));
    bad.constants.push(Constant::Unit);
    assert!(verify(&bad).is_ok());
    assert!(verify_owned(&bad).is_err());
}
#[test]
fn owned_ir_atomic_decomposition_and_exclusive_edges() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let boolean = m.intern_type(Type::Bool);
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::Array { length: 1 },
        arguments: vec![int],
    });
    let pair = m.intern_type(Type::Tuple(vec![array, array]));
    let f = m.function(
        "choose",
        Signature {
            parameters: vec![pair, boolean],
            result: pair,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[pair, boolean], o()).unwrap();
    let yes = b.block(&[array, array], o()).unwrap();
    let no = b.block(&[array, array], o()).unwrap();
    let p = b.parameters(entry).unwrap();
    let a = b
        .append(
            entry,
            array,
            Operation::Project {
                aggregate: p[0],
                field: 0,
            },
            o(),
        )
        .unwrap();
    let c = b
        .append(
            entry,
            array,
            Operation::Project {
                aggregate: p[0],
                field: 1,
            },
            o(),
        )
        .unwrap();
    b.terminate(
        entry,
        Terminator::CondBr {
            condition: p[1],
            yes: Edge {
                block: yes,
                arguments: vec![a, c],
                end_regions: vec![],
            },
            no: Edge {
                block: no,
                arguments: vec![c, a],
                end_regions: vec![],
            },
        },
    )
    .unwrap();
    for block in [yes, no] {
        let args = b.parameters(block).unwrap();
        let value = b
            .append(block, pair, Operation::Aggregate(args), o())
            .unwrap();
        b.terminate(block, ret(value)).unwrap();
    }
    verify_owned(&m).unwrap();
    let mut bad = m.clone();
    if let Some(Terminator::CondBr { yes, .. }) = &mut bad.functions[0].blocks[0].terminator {
        yes.arguments[1] = a;
    }
    assert!(verify(&bad).is_ok());
    assert!(verify_owned(&bad).is_err());
    let mut bad = m;
    bad.functions[0].blocks[0].instructions.swap(0, 1);
    assert!(verify(&bad).is_ok());
    assert!(verify_owned(&bad).is_err());
}
#[test]
fn owned_ir_loop_transfers() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let boolean = m.intern_type(Type::Bool);
    let a = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![int],
    });
    let f = m.function(
        "loop",
        Signature {
            parameters: vec![a, boolean],
            result: a,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[a, boolean], o()).unwrap();
    let head = b.block(&[a, boolean], o()).unwrap();
    let exit = b.block(&[a], o()).unwrap();
    let p = b.parameters(entry).unwrap();
    b.terminate(
        entry,
        Terminator::Br(Edge {
            block: head,
            arguments: p,
            end_regions: vec![],
        }),
    )
    .unwrap();
    let p = b.parameters(head).unwrap();
    b.terminate(
        head,
        Terminator::CondBr {
            condition: p[1],
            yes: Edge {
                block: head,
                arguments: p.clone(),
                end_regions: vec![],
            },
            no: Edge {
                block: exit,
                arguments: vec![p[0]],
                end_regions: vec![],
            },
        },
    )
    .unwrap();
    let p = b.parameters(exit).unwrap();
    b.terminate(exit, ret(p[0])).unwrap();
    verify_owned(&m).unwrap();
}

#[test]
fn leak_box_nominal_copy_payload_and_contract_boundaries() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let a = m.intern_type(Type::Struct {
        name: "pkg::A".into(),
        fields: vec![int],
    });
    let z = m.intern_type(Type::Struct {
        name: "pkg::B".into(),
        fields: vec![int],
    });
    let handle = m.intern_type(Type::LeakBox { payload: a });
    let other = m.intern_type(Type::LeakBox { payload: z });
    assert_ne!(handle, other);
    assert_eq!(m.ownership(handle), Ownership::Copy);
    let new = m.leak_box_intrinsic(LeakBoxIntrinsic::New, handle).unwrap();
    let read = m
        .leak_box_intrinsic(LeakBoxIntrinsic::Read, handle)
        .unwrap();
    assert_eq!(
        new,
        m.leak_box_intrinsic(LeakBoxIntrinsic::New, handle).unwrap()
    );
    assert_eq!(
        m.intrinsic_ownership(read),
        Some((vec![Ownership::Copy], Ownership::Copy))
    );
    verify(&m).unwrap();
    verify_owned(&m).unwrap();
    for alteration in 0..5 {
        let mut bad = m.clone();
        let d = &mut bad.intrinsics[new.0];
        match alteration {
            0 => d.signature.parameters[0] = z,
            1 => d.effects.allocates = false,
            2 => d.targets.push(Target::Ptx),
            3 => d.name = format!("new.t0{}", handle.0),
            _ => d.signature.result = other,
        }
        assert!(verify(&bad).is_err());
        assert!(verify_owned(&bad).is_err());
    }
    // Handle recursion has finite storage and retains the payload identity.
    let recursive = Module {
        types: vec![
            Type::Struct {
                name: "pkg::Node".into(),
                fields: vec![TypeId(1)],
            },
            Type::LeakBox { payload: TypeId(0) },
        ],
        ..Module::default()
    };
    verify_owned(&recursive).unwrap();
}

#[test]
fn leak_box_rejects_linear_or_reference_payloads_and_ptx() {
    for reference in [false, true] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let bad = m.intern_type(if reference {
            Type::Ref {
                pointee: int,
                access: Access::ReadOnly,
                space: AddressSpace::CpuLocal,
            }
        } else {
            Type::Resource {
                kind: ResourceKind::ArrayVl,
                arguments: vec![int],
            }
        });
        let nested = m.intern_type(Type::Tuple(vec![bad]));
        let handle = m.intern_type(Type::LeakBox { payload: nested });
        assert!(
            m.leak_box_intrinsic(LeakBoxIntrinsic::New, handle)
                .is_none()
        );
        assert!(verify(&m).is_err());
        assert!(verify_owned(&m).is_err());
    }
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let handle = m.intern_type(Type::LeakBox { payload: int });
    let f = m.function(
        "ptx",
        Signature {
            parameters: vec![handle],
            result: handle,
        },
        Target::Ptx,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let block = b.block(&[handle], o()).unwrap();
    let p = b.parameters(block).unwrap();
    b.terminate(block, ret(p[0])).unwrap();
    assert_eq!(verify(&m).unwrap_err().kind, ErrorKind::Target);
}

#[test]
fn explicit_rc_contracts_keep_payload_identity_and_linear_handles() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let payload = m.intern_type(Type::Struct {
        name: "pkg::Payload".into(),
        fields: vec![int],
    });
    let other = m.intern_type(Type::Struct {
        name: "pkg::Other".into(),
        fields: vec![int],
    });
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc { name: "Rc".into() },
        arguments: vec![payload],
    });
    let new = m.owned_rc_intrinsic(RcIntrinsic::New, rc).unwrap();
    let share = m.owned_rc_intrinsic(RcIntrinsic::Share, rc).unwrap();
    let read = m.owned_rc_intrinsic(RcIntrinsic::Read, rc).unwrap();
    let release = m.owned_rc_intrinsic(RcIntrinsic::Release, rc).unwrap();
    assert_eq!(m.owned_rc_intrinsic(RcIntrinsic::New, rc), Some(new));
    assert_eq!(m.ownership(rc), Ownership::Linear);
    assert_eq!(m.intrinsics[new.0].signature.parameters, vec![payload]);
    let read_ty = m.intern_type(Type::Tuple(vec![rc, payload]));
    assert_eq!(m.intrinsics[read.0].signature.result, read_ty);
    assert_eq!(
        m.intrinsic_ownership(share),
        Some((vec![Ownership::Linear], Ownership::Linear))
    );
    verify_owned(&m).unwrap();
    for alteration in 0..6 {
        let mut bad = m.clone();
        let d = &mut bad.intrinsics[new.0];
        match alteration {
            0 => d.signature.parameters[0] = other,
            1 => d.effects.allocates = false,
            2 => d.targets.push(Target::Ptx),
            3 => d.name = format!("owned.new.t0{}", rc.0),
            4 => d.constraints.push(Constraint::ArrayElement {
                array: 0,
                element: payload,
            }),
            _ => d.signature.result = payload,
        }
        assert!(verify(&bad).is_err());
        assert!(verify_owned(&bad).is_err());
    }
    let unit = m.intern_type(Type::Unit);
    let f = m.function(
        "duplicate release",
        Signature {
            parameters: vec![rc],
            result: unit,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let block = b.block(&[rc], o()).unwrap();
    let p = b.parameters(block).unwrap()[0];
    let first = b
        .append(
            block,
            unit,
            Operation::Intrinsic {
                intrinsic: release,
                arguments: vec![p],
            },
            o(),
        )
        .unwrap();
    b.append(
        block,
        unit,
        Operation::Intrinsic {
            intrinsic: release,
            arguments: vec![p],
        },
        o(),
    )
    .unwrap();
    b.terminate(block, ret(first)).unwrap();
    verify(&m).unwrap();
    assert!(verify_owned(&m).is_err());
}

#[test]
fn explicit_rc_rejects_noncopy_reference_and_untyped_payload_contracts() {
    for form in 0..4 {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let bad = m.intern_type(match form {
            0 => Type::Ref {
                pointee: int,
                access: Access::ReadOnly,
                space: AddressSpace::CpuLocal,
            },
            1 => Type::Resource {
                kind: ResourceKind::ArrayVl,
                arguments: vec![int],
            },
            _ => Type::Unit,
        });
        let nested = m.intern_type(Type::Tuple(vec![bad]));
        let rc = m.intern_type(Type::Resource {
            kind: ResourceKind::Rc { name: "Rc".into() },
            arguments: if form == 2 {
                vec![]
            } else if form == 3 {
                vec![int, int]
            } else {
                vec![nested]
            },
        });
        for op in [
            RcIntrinsic::New,
            RcIntrinsic::Share,
            RcIntrinsic::Read,
            RcIntrinsic::Release,
        ] {
            assert!(m.owned_rc_intrinsic(op, rc).is_none());
        }
    }
}

#[test]
fn process_aliases_preserve_unique_owner_verification_and_typed_contracts() {
    let mut m = basic();
    let array = m.intrinsics[0].signature.result;
    let alias = m.process_result(array);
    assert_eq!(m.ownership(array), Ownership::Linear);
    assert_eq!(m.ownership(alias), Ownership::Copy);
    let block = &mut m.functions[0].blocks[0];
    let owner = block.instructions[1].result.id;
    let alias_value = ValueId {
        function: FunctionId(0),
        index: 3,
    };
    block.instructions.insert(
        2,
        Instruction {
            result: Value {
                id: alias_value,
                ty: alias,
            },
            operation: Operation::ProcessBind(owner),
            origin: o(),
        },
    );
    block.instructions[3].operation = Operation::ProcessArray {
        intrinsic: IntrinsicId(1),
        arguments: vec![alias_value],
    };
    let mut repeated = block.instructions[3].clone();
    repeated.result.id.index = 4;
    block.instructions.push(repeated);
    verify_owned(&m).unwrap();
    assert!(verify_owned(&basic()).is_ok());
    let mut bad = m.clone();
    bad.functions[0].blocks[0].instructions[3].operation = Operation::Intrinsic {
        intrinsic: IntrinsicId(1),
        arguments: vec![alias_value],
    };
    assert!(
        verify(&bad).is_err(),
        "a process descriptor is not a unique owner"
    );
    let mut bad = m.clone();
    let mut twice = bad.functions[0].blocks[0].instructions[2].clone();
    twice.result.id.index = 5;
    bad.functions[0].blocks[0].instructions.insert(3, twice);
    assert!(verify(&bad).is_ok());
    assert!(
        verify_owned(&bad).is_err(),
        "process bind consumes its unique owner exactly once"
    );
    let mut bad = m.clone();
    bad.functions[0].target = Target::Ptx;
    assert!(verify(&bad).is_err());
    let mut bad = m;
    bad.intrinsics[1].effects.frees = false;
    assert!(
        verify_owned(&bad).is_err(),
        "alias calls keep registered intrinsic effects"
    );
}

#[test]
fn process_alias_projection_cannot_recreate_unique_owners() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![int],
    });
    let pair = m.intern_type(Type::Tuple(vec![array, int]));
    let alias_pair = m.process_result(pair);
    let alias_array = m.process_result(array);
    let f = m.function(
        "project",
        Signature {
            parameters: vec![alias_pair],
            result: alias_array,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[alias_pair], o()).unwrap();
    let parameter = b.parameters(entry).unwrap()[0];
    let result = b
        .append(
            entry,
            alias_array,
            Operation::ProcessProject {
                aggregate: parameter,
                field: 0,
            },
            o(),
        )
        .unwrap();
    b.terminate(entry, ret(result)).unwrap();
    verify_owned(&m).unwrap();
    let mut bad = m.clone();
    bad.functions[0].signature.result = array;
    bad.functions[0].blocks[0].instructions[0].result.ty = array;
    assert!(verify(&bad).is_err());
    let mut bad = m.clone();
    bad.functions[0].blocks[0].instructions[0].operation = Operation::Project {
        aggregate: parameter,
        field: 0,
    };
    assert!(verify(&bad).is_err());
    let mut bad = m;
    bad.functions[0].blocks[0].instructions[0].operation = Operation::ProcessProject {
        aggregate: parameter,
        field: 9,
    };
    assert!(verify(&bad).is_err());
}

#[test]
fn malformed_process_alias_types_return_diagnostics() {
    let mut m = Module::default();
    m.types.push(Type::ProcessAlias { payload: TypeId(1) });
    m.types.push(Type::Tuple(vec![TypeId(1)]));
    assert!(verify(&m).is_err());
    m.types[1] = Type::Tuple(vec![TypeId(99)]);
    assert!(verify(&m).is_err());
    m.types[1] = Type::I32;
    assert!(verify(&m).is_err());
}

#[test]
fn process_array_clone_keeps_the_fresh_body_linear() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![int],
    });
    let alias = m.process_result(array);
    let clone = m
        .owned_array_intrinsic(ArrayIntrinsic::Clone, array, int)
        .unwrap();
    let free = m
        .owned_array_intrinsic(ArrayIntrinsic::Free, array, int)
        .unwrap();
    let result = m.process_array_result(clone, &[alias]).unwrap();
    assert_eq!(
        m.types[result.0],
        Type::ProcessShape {
            payload: m.intrinsics[clone.0].signature.result,
            fields: vec![alias, array]
        }
    );
    assert_eq!(m.ownership(result), Ownership::Linear);
    let f = m.function(
        "clone",
        Signature {
            parameters: vec![alias],
            result: unit,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[alias], o()).unwrap();
    let parameter = b.parameters(entry).unwrap()[0];
    let pair = b
        .append(
            entry,
            result,
            Operation::ProcessArray {
                intrinsic: clone,
                arguments: vec![parameter],
            },
            o(),
        )
        .unwrap();
    let original = b
        .append(
            entry,
            alias,
            Operation::ProcessProject {
                aggregate: pair,
                field: 0,
            },
            o(),
        )
        .unwrap();
    let fresh = b
        .append(
            entry,
            array,
            Operation::ProcessProject {
                aggregate: pair,
                field: 1,
            },
            o(),
        )
        .unwrap();
    b.append(
        entry,
        unit,
        Operation::ProcessArray {
            intrinsic: free,
            arguments: vec![original],
        },
        o(),
    )
    .unwrap();
    let done = b
        .append(
            entry,
            unit,
            Operation::Intrinsic {
                intrinsic: free,
                arguments: vec![fresh],
            },
            o(),
        )
        .unwrap();
    b.terminate(entry, ret(done)).unwrap();
    verify_owned(&m).unwrap();
    let mut bad = m.clone();
    let mut repeated = bad.functions[0].blocks[0].instructions[4].clone();
    repeated.result.id.index = 6;
    bad.functions[0].blocks[0].instructions.push(repeated);
    assert!(verify(&bad).is_ok());
    assert!(
        verify_owned(&bad).is_err(),
        "the fresh clone cannot be freed twice"
    );
    let mut bad = m;
    let original_pair = bad.intrinsics[clone.0].signature.result;
    let forged = bad.process_result(original_pair);
    bad.functions[0].blocks[0].instructions[0].result.ty = forged;
    assert!(
        verify(&bad).is_err(),
        "a fresh clone cannot be reclassified as a descriptor alias"
    );
}

#[test]
fn process_io_keeps_the_descriptor_on_read_errors_and_rejects_owner_forgery() {
    let mut m = Module::default();
    let byte = m.intern_type(Type::U8);
    let int = m.intern_type(Type::I32);
    let fd = m.intern_type(Type::FileDescriptor);
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![byte],
    });
    let alias = m.process_result(array);
    let read = m
        .owned_io_intrinsic(IoIntrinsic::Read, Some(array))
        .unwrap();
    let result = m.process_io_result(read, &[fd, alias, int]).unwrap();
    assert_eq!(
        m.types[result.0],
        Type::ProcessShape {
            payload: m.intrinsics[read.0].signature.result,
            fields: vec![fd, alias, int]
        }
    );
    let f = m.function(
        "read",
        Signature {
            parameters: vec![fd, alias, int],
            result,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[fd, alias, int], o()).unwrap();
    let arguments = b.parameters(entry).unwrap();
    let read_value = b
        .append(
            entry,
            result,
            Operation::ProcessIo {
                intrinsic: read,
                arguments: arguments.clone(),
            },
            o(),
        )
        .unwrap();
    b.terminate(entry, ret(read_value)).unwrap();
    verify_owned(&m).unwrap();
    let effect = m.functions[0].blocks[0].instructions[0]
        .operation
        .effects(&m);
    assert!(effect.external && effect.writes_memory && !effect.allocates);
    let mut bad = m.clone();
    let forged = bad.intrinsics[read.0].signature.result;
    bad.functions[0].signature.result = forged;
    bad.functions[0].blocks[0].instructions[0].result.ty = forged;
    assert!(
        verify(&bad).is_err(),
        "reading cannot create another unique buffer owner"
    );
    let mut bad = m;
    bad.functions[0].blocks[0].instructions[0].operation = Operation::ProcessArray {
        intrinsic: read,
        arguments,
    };
    assert!(
        verify(&bad).is_err(),
        "array and IO contracts retain their namespace identity"
    );
}

#[test]
fn process_factories_reject_malformed_declaration_arities() {
    let mut m = Module::default();
    let byte = m.intern_type(Type::U8);
    let int = m.intern_type(Type::I32);
    let fd = m.intern_type(Type::FileDescriptor);
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![byte],
    });
    let alias = m.process_result(array);
    let copy = m
        .owned_array_intrinsic(ArrayIntrinsic::CopyRange, array, int)
        .unwrap();
    m.intrinsics[copy.0].signature.parameters.truncate(1);
    assert!(m.process_array_result(copy, &[alias]).is_none());
    let read = m
        .owned_io_intrinsic(IoIntrinsic::Read, Some(array))
        .unwrap();
    m.intrinsics[read.0].signature.parameters.truncate(2);
    assert!(m.process_io_result(read, &[fd, alias, int]).is_none());
}

#[test]
fn process_field_graph_preserves_fresh_owners_and_atomic_decomposition() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![int],
    });
    let alias = m.process_result(array);
    let pair = m.intern_type(Type::Tuple(vec![array, array]));
    let shape = m.intern_type(Type::ProcessShape {
        payload: pair,
        fields: vec![alias, array],
    });
    assert_eq!(m.ownership(shape), Ownership::Linear);
    let free = m
        .owned_array_intrinsic(ArrayIntrinsic::Free, array, int)
        .unwrap();
    let f = m.function(
        "mixed",
        Signature {
            parameters: vec![alias, array],
            result: unit,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[alias, array], o()).unwrap();
    let args = b.parameters(entry).unwrap().to_vec();
    let mixed = b
        .append(entry, shape, Operation::ProcessAggregate(args.clone()), o())
        .unwrap();
    let a = b
        .append(
            entry,
            alias,
            Operation::ProcessProject {
                aggregate: mixed,
                field: 0,
            },
            o(),
        )
        .unwrap();
    let fresh = b
        .append(
            entry,
            array,
            Operation::ProcessProject {
                aggregate: mixed,
                field: 1,
            },
            o(),
        )
        .unwrap();
    b.append(
        entry,
        unit,
        Operation::ProcessArray {
            intrinsic: free,
            arguments: vec![a],
        },
        o(),
    )
    .unwrap();
    let result = b
        .append(
            entry,
            unit,
            Operation::Intrinsic {
                intrinsic: free,
                arguments: vec![fresh],
            },
            o(),
        )
        .unwrap();
    b.terminate(entry, ret(result)).unwrap();
    verify_owned(&m).unwrap();
    let mut bad = m.clone();
    bad.functions[0].blocks[0].instructions[2].result.ty = alias;
    assert!(
        verify(&bad).is_err(),
        "fresh owner cannot become a descriptor by projection"
    );
    let mut bad = m.clone();
    bad.functions[0].blocks[0].instructions[1].result.ty = array;
    assert!(
        verify(&bad).is_err(),
        "descriptor cannot become a unique owner"
    );
    let mut bad = m.clone();
    bad.functions[0].blocks[0].instructions.swap(1, 2);
    assert!(verify(&bad).is_ok());
    assert!(
        verify_owned(&bad).is_err(),
        "linear field graph still needs complete ordered projections"
    );
    let mut bad = m;
    let mut duplicate = bad.functions[0].blocks[0].instructions[4].clone();
    duplicate.result.id.index = 7;
    bad.functions[0].blocks[0].instructions.push(duplicate);
    assert!(verify(&bad).is_ok());
    assert!(
        verify_owned(&bad).is_err(),
        "fresh sibling cannot be consumed twice"
    );
}

#[test]
fn process_rc_contracts_reject_owner_forgery_and_wrong_callbacks() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "Rc i32".into(),
        },
        arguments: vec![int],
    });
    let alias = m.process_result(rc);
    assert_eq!(m.ownership(rc), Ownership::Linear);
    assert_eq!(m.ownership(alias), Ownership::Copy);
    let callbacks = m.owned_payload_functions(int).unwrap();
    let pair = m.intern_type(Type::Tuple(vec![rc, rc]));
    let shared = m.process_shape(pair, vec![alias, rc]);
    let f = m.function(
        "shared",
        Signature {
            parameters: vec![alias],
            result: shared,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[alias], o()).unwrap();
    let value = b.parameters(entry).unwrap()[0];
    let result = b
        .append(entry, shared, Operation::ProcessRcShare(value), o())
        .unwrap();
    b.terminate(entry, ret(result)).unwrap();
    verify_owned(&m).unwrap();
    let mut bad = m.clone();
    bad.functions[f.0].signature.result = pair;
    bad.functions[f.0].blocks[0].instructions[0].result.ty = pair;
    assert!(
        verify(&bad).is_err(),
        "original descriptor cannot become a fresh share"
    );
    let read_pair = m.intern_type(Type::Tuple(vec![rc, int]));
    let read_result = m.process_shape(read_pair, vec![alias, int]);
    m.functions[f.0].signature.result = read_result;
    m.functions[f.0].blocks[0].instructions[0].result.ty = read_result;
    m.functions[f.0].blocks[0].instructions[0].operation = Operation::ProcessRcRead {
        value,
        clone: callbacks.clone,
    };
    verify_owned(&m).unwrap();
    let mut bad = m.clone();
    bad.functions[f.0].blocks[0].instructions[0].operation = Operation::ProcessRcRead {
        value,
        clone: callbacks.drop,
    };
    assert!(
        verify(&bad).is_err(),
        "read must validate its clone callback"
    );
    let mut bad = m.clone();
    let forged = bad.process_shape(read_pair, vec![rc, int]);
    bad.functions[f.0].signature.result = forged;
    bad.functions[f.0].blocks[0].instructions[0].result.ty = forged;
    assert!(
        verify(&bad).is_err(),
        "read cannot forge a unique original Rc"
    );
    let mut bad = m;
    bad.process_shape(TypeId(usize::MAX), vec![]);
    assert!(
        verify(&bad).is_err(),
        "invalid field graph must yield a diagnostic"
    );
}

#[test]
fn owning_payload_graphs_reject_narrowing_and_erased_callbacks() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc { name: "Rc".into() },
        arguments: vec![int],
    });
    let alias = m.process_result(rc);
    let parent = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc { name: "Rc".into() },
        arguments: vec![rc],
    });
    let graph = m.rc_payload_graph(parent, alias).unwrap();
    assert_eq!(m.source_identity(graph), parent);
    assert_eq!(m.ownership(graph), Ownership::Linear);
    let functions = m.owned_payload_functions(alias).unwrap();
    assert_eq!(m.functions[functions.clone.0].signature.result, rc);
    verify_owned(&m).unwrap();
    let f = m.function(
        "widen",
        Signature {
            parameters: vec![parent],
            result: graph,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let entry = b.block(&[parent], o()).unwrap();
    let value = b.parameters(entry).unwrap()[0];
    let result = b
        .append(entry, graph, Operation::WidenPayload(value), o())
        .unwrap();
    b.terminate(entry, ret(result)).unwrap();
    verify_owned(&m).unwrap();
    let mut bad = m.clone();
    bad.functions[f.0].signature = Signature {
        parameters: vec![graph],
        result: parent,
    };
    bad.functions[f.0].blocks[0].parameters[0].ty = graph;
    bad.functions[f.0].blocks[0].instructions[0].result.ty = parent;
    assert!(
        verify(&bad).is_err(),
        "descriptor payload cannot become a unique child by retyping its parent"
    );
    let mut bad = m.clone();
    bad.functions[functions.clone.0].signature.result = alias;
    bad.functions[functions.clone.0].blocks[0].instructions[0]
        .result
        .ty = alias;
    assert!(
        verify(&bad).is_err(),
        "a real retain must return an ordinary owner"
    );
    let plain = m.owned_payload_functions(rc).unwrap();
    let construct = m.function(
        "construct",
        Signature {
            parameters: vec![alias],
            result: graph,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, construct).unwrap();
    let entry = b.block(&[alias], o()).unwrap();
    let payload = b.parameters(entry).unwrap()[0];
    let result = b
        .append(
            entry,
            graph,
            Operation::RcNew {
                payload,
                clone: functions.clone,
                drop: functions.drop,
            },
            o(),
        )
        .unwrap();
    b.terminate(entry, ret(result)).unwrap();
    verify_owned(&m).unwrap();
    let mut bad_clone = m.clone();
    if let Operation::RcNew { clone, .. } =
        &mut bad_clone.functions[construct.0].blocks[0].instructions[0].operation
    {
        *clone = plain.clone;
    }
    assert!(
        verify(&bad_clone)
            .unwrap_err()
            .message
            .contains("constructor clone callback")
    );
    assert!(verify_owned(&bad_clone).is_err());
    let mut bad = m.clone();
    bad.functions[construct.0].blocks[0].instructions[0].operation = Operation::RcNew {
        payload,
        clone: plain.clone,
        drop: plain.drop,
    };
    assert!(
        verify(&bad).is_err(),
        "same erased identity is insufficient for an actual-payload drop callback"
    );
    let adt = m.intern_type(Type::Adt {
        name: "Bag".into(),
        arguments: vec![],
        variants: vec![Variant {
            name: "bag".into(),
            fields: vec![rc, rc],
        }],
    });
    let adt_graph = m.adt_payload_graph(adt, 0, vec![alias, rc]).unwrap();
    assert_eq!(m.ownership(adt_graph), Ownership::Linear);
    let callbacks = m.owned_payload_functions(adt_graph).unwrap();
    assert_eq!(m.functions[callbacks.clone.0].signature.result, adt);
    verify_owned(&m).unwrap();
    let mut bad = m.clone();
    let Type::OwnedAdt { variants, .. } = &mut bad.types[adt_graph.0] else {
        panic!()
    };
    variants[0].fields[0] = int;
    assert!(
        verify(&bad).is_err(),
        "each owning variant retains its nominal field identity"
    );
    let mut bad = m;
    let Type::OwnedAdt { variants, .. } = &mut bad.types[adt_graph.0] else {
        panic!()
    };
    variants[0].name = "different".into();
    assert!(
        verify(&bad).is_err(),
        "variant identity cannot change with its ownership mask"
    );
}

#[test]
fn process_cuda_transfer_keeps_host_alias_and_device_owner() {
    for op in [CudaIntrinsic::ToDevice, CudaIntrinsic::FromDevice] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let host = m.intern_type(Type::Resource {
            kind: ResourceKind::ArrayVl,
            arguments: vec![int],
        });
        let device = m.intern_type(Type::Resource {
            kind: ResourceKind::ArrayVlPtx,
            arguments: vec![int],
        });
        let alias = m.process_result(host);
        let intrinsic = m
            .owned_cuda_intrinsic(op, Some(device), Some(host))
            .unwrap();
        let args = if op == CudaIntrinsic::ToDevice {
            vec![alias, device, int]
        } else {
            vec![device, alias, int]
        };
        let result = m.process_cuda_result(intrinsic, &args).unwrap();
        assert_eq!(m.ownership(alias), Ownership::Copy);
        assert_eq!(m.ownership(device), Ownership::Linear);
        assert_eq!(m.ownership(result), Ownership::Linear);
        let f = m.function(
            "transfer",
            Signature {
                parameters: args.clone(),
                result,
            },
            Target::Cpu,
        );
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let block = b.block(&args, o()).unwrap();
        let arguments = b.parameters(block).unwrap();
        let output = b
            .append(
                block,
                result,
                Operation::ProcessCuda {
                    intrinsic,
                    arguments: arguments.clone(),
                },
                o(),
            )
            .unwrap();
        b.terminate(block, ret(output)).unwrap();
        verify(&m).unwrap();
        verify_owned(&m).unwrap();
        assert_eq!(
            m.functions[0].blocks[0].instructions[0]
                .operation
                .effects(&m),
            op.effects()
        );
        let mut bad = m.clone();
        let erased = bad.intrinsics[intrinsic.0].signature.result;
        bad.functions[0].signature.result = erased;
        bad.functions[0].blocks[0].instructions[0].result.ty = erased;
        assert!(
            verify(&bad).is_err(),
            "host alias cannot become another unique owner"
        );
        let mut device_graph = m.clone();
        let device_alias = device_graph.process_result(device);
        let mut bad_args = args.clone();
        bad_args[if op == CudaIntrinsic::ToDevice { 1 } else { 0 }] = device_alias;
        assert!(
            device_graph
                .process_cuda_result(intrinsic, &bad_args)
                .is_none(),
            "device aliases need their own dedicated contract"
        );
        let mut bad = m.clone();
        bad.functions[0].blocks[0].instructions[0].operation = Operation::ProcessIo {
            intrinsic,
            arguments,
        };
        assert!(
            verify(&bad).is_err(),
            "CUDA keeps its own namespace contract"
        );
        let mut bad = m;
        bad.intrinsics[intrinsic.0].signature.result = int;
        assert!(
            bad.process_cuda_result(intrinsic, &args).is_none(),
            "malformed result is rejected without indexing it"
        );
    }
}

#[test]
fn rc_array_contracts_validate_sharing_and_release_callbacks() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc { name: "Rc".into() },
        arguments: vec![int],
    });
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![rc],
    });
    for op in [
        ArrayIntrinsic::Get,
        ArrayIntrinsic::Clone,
        ArrayIntrinsic::CopyRange,
    ] {
        assert!(m.owned_array_intrinsic(op, array, int).is_none());
    }
    for op in [
        ArrayIntrinsic::New,
        ArrayIntrinsic::ShareGet,
        ArrayIntrinsic::ShareClone,
        ArrayIntrinsic::Set,
        ArrayIntrinsic::Resize,
        ArrayIntrinsic::Free,
        ArrayIntrinsic::PrefixCheck,
    ] {
        assert!(m.owned_array_intrinsic(op, array, int).is_some());
    }
    verify(&m).unwrap();
    verify_owned(&m).unwrap();
    let alias_array = m.intern_type(Type::ProcessAlias { payload: array });
    let alias_rc = m.intern_type(Type::ProcessAlias { payload: rc });
    let set = m
        .owned_array_intrinsic(ArrayIntrinsic::Set, array, int)
        .unwrap();
    assert!(
        m.process_array_result(set, &[alias_array, int, rc])
            .is_some()
    );
    assert!(
        m.process_array_result(set, &[alias_array, int, alias_rc])
            .is_none()
    );
    assert!(
        m.process_array_result(set, &[array, int, alias_rc])
            .is_none()
    );
    let mut bad = m.clone();
    bad.array_element_drops.clear();
    assert!(
        verify(&bad)
            .unwrap_err()
            .message
            .contains("missing Rc array release callback")
    );
    let wrong = m.function(
        "wrong-release",
        Signature {
            parameters: vec![int],
            result: unit,
        },
        Target::Cpu,
    );
    m.array_element_drops.insert(rc, wrong);
    assert!(
        verify(&m)
            .unwrap_err()
            .message
            .contains("array release callback signature")
    );
    let scalar_array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![int],
    });
    assert!(
        m.owned_array_intrinsic(ArrayIntrinsic::ShareGet, scalar_array, int)
            .is_none()
    );
    assert!(
        m.owned_array_intrinsic(ArrayIntrinsic::ShareClone, scalar_array, int)
            .is_none()
    );
}

#[test]
fn rc_storage_preserves_root_ownership_identity_and_callback_abi() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let leaf = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "Leaf".into(),
        },
        arguments: vec![int],
    });
    let alias = m.process_result(leaf);
    let parent = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "Parent".into(),
        },
        arguments: vec![leaf],
    });
    let graph = m.rc_payload_graph(parent, alias).unwrap();
    let raw_alias = m.process_result(graph);
    let foreign = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "Other".into(),
        },
        arguments: vec![leaf],
    });
    assert!(m.rc_storage_compatible(graph, parent));
    assert!(!m.rc_storage_compatible(raw_alias, parent));
    assert!(!m.rc_storage_compatible(graph, foreign));
    let f = m.function(
        "storage",
        Signature {
            parameters: vec![graph],
            result: parent,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let block = b.block(&[graph], o()).unwrap();
    let input = b.parameters(block).unwrap()[0];
    let output = b
        .append(block, parent, Operation::RcStorage(input), o())
        .unwrap();
    b.terminate(block, ret(output)).unwrap();
    verify(&m).unwrap();
    verify_owned(&m).unwrap();
    for invalid in [raw_alias, foreign] {
        let mut bad = m.clone();
        bad.functions[f.0].signature.parameters[0] = invalid;
        bad.functions[f.0].blocks[0].parameters[0].ty = invalid;
        assert!(verify(&bad).unwrap_err().message.contains("Rc storage"));
        assert!(verify_owned(&bad).is_err());
    }
    let pair = m.intern_type(Type::Tuple(vec![parent, parent]));
    let duplicate = m.function(
        "duplicate",
        Signature {
            parameters: vec![graph],
            result: pair,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, duplicate).unwrap();
    let block = b.block(&[graph], o()).unwrap();
    let input = b.parameters(block).unwrap()[0];
    let a = b
        .append(block, parent, Operation::RcStorage(input), o())
        .unwrap();
    let z = b
        .append(block, parent, Operation::RcStorage(input), o())
        .unwrap();
    let output = b
        .append(block, pair, Operation::Aggregate(vec![a, z]), o())
        .unwrap();
    b.terminate(block, ret(output)).unwrap();
    verify(&m).unwrap();
    assert!(
        verify_owned(&m).is_err(),
        "storage conversion must consume its input exactly once"
    );
}

#[test]
fn rc_descriptors_reject_transitive_external_callback_effects() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "Scalar".into(),
        },
        arguments: vec![int],
    });
    let functions = m.owned_payload_functions(int).unwrap();
    let constructor = m.function(
        "construct",
        Signature {
            parameters: vec![int],
            result: rc,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, constructor).unwrap();
    let block = b.block(&[int], o()).unwrap();
    let payload = b.parameters(block).unwrap()[0];
    let value = b
        .append(
            block,
            rc,
            Operation::RcNew {
                payload,
                clone: functions.clone,
                drop: functions.drop,
            },
            o(),
        )
        .unwrap();
    b.terminate(block, ret(value)).unwrap();
    verify_owned(&m).unwrap();
    let args = m.owned_io_intrinsic(IoIntrinsic::ArgCount, None).unwrap();
    let unit = m.intern_type(Type::Unit);
    let unit_constant = m.constant(Constant::Unit);
    let external = m.function(
        "external",
        Signature {
            parameters: vec![],
            result: int,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, external).unwrap();
    let block = b.block(&[], o()).unwrap();
    let argument = b
        .append(block, unit, Operation::Constant(unit_constant), o())
        .unwrap();
    let value = b
        .append(
            block,
            int,
            Operation::Intrinsic {
                intrinsic: args,
                arguments: vec![argument],
            },
            o(),
        )
        .unwrap();
    b.terminate(block, ret(value)).unwrap();
    for callback in [functions.clone, functions.drop] {
        let mut bad = m.clone();
        let definition = &mut bad.functions[callback.0];
        let index = definition
            .blocks
            .iter()
            .flat_map(|block| {
                block
                    .parameters
                    .iter()
                    .map(|p| p.id.index)
                    .chain(block.instructions.iter().map(|i| i.result.id.index))
            })
            .max()
            .unwrap()
            + 1;
        definition.blocks[0].instructions.insert(
            0,
            Instruction {
                result: Value {
                    id: ValueId {
                        function: callback,
                        index,
                    },
                    ty: int,
                },
                operation: Operation::Call {
                    function: external,
                    arguments: vec![],
                },
                origin: o(),
            },
        );
        assert!(verify(&bad).unwrap_err().message.contains("external IO"));
        assert!(verify_owned(&bad).is_err());
    }
    // A type-correct array callback also cannot perform IO before releasing Rc.
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![rc],
    });
    m.owned_array_intrinsic(ArrayIntrinsic::Free, array, int)
        .unwrap();
    let drop = m.array_element_drops[&rc];
    let definition = &mut m.functions[drop.0];
    let index = definition.blocks[0]
        .instructions
        .iter()
        .map(|i| i.result.id.index)
        .max()
        .unwrap()
        + 1;
    definition.blocks[0].instructions.insert(
        0,
        Instruction {
            result: Value {
                id: ValueId {
                    function: drop,
                    index,
                },
                ty: int,
            },
            operation: Operation::Call {
                function: external,
                arguments: vec![],
            },
            origin: o(),
        },
    );
    let error = verify(&m).unwrap_err();
    assert_eq!(error.kind, ErrorKind::Intrinsic);
    assert!(error.message.contains("external IO"));
    assert!(verify_owned(&m).is_err());
}

#[test]
fn rc_alternative_verifier_rejects_forged_identity_and_recursive_descriptors() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "Choice".into(),
        },
        arguments: vec![int],
    });
    let choice = m.intern_type(Type::RcAlternative {
        payload: rc,
        handles: vec![rc],
    });
    assert_eq!(m.ownership(choice), Ownership::Linear);
    assert_eq!(m.source_identity(choice), rc);
    verify(&m).unwrap();
    for invalid in [
        Type::RcAlternative {
            payload: choice,
            handles: vec![rc],
        },
        Type::RcAlternative {
            payload: rc,
            handles: vec![choice],
        },
        Type::RcAlternative {
            payload: rc,
            handles: vec![],
        },
        Type::RcAlternative {
            payload: rc,
            handles: vec![rc, rc],
        },
        Type::RcAlternative {
            payload: rc,
            handles: vec![int],
        },
        Type::RcAlternative {
            payload: rc,
            handles: vec![TypeId(usize::MAX)],
        },
    ] {
        let mut broken = m.clone();
        broken.types[choice.0] = invalid;
        assert!(verify(&broken).is_err());
    }
}

#[test]
fn rc_alternative_moves_and_case_embeddings_do_not_forge_owners() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "ChoiceMove".into(),
        },
        arguments: vec![int],
    });
    let choice = m.intern_type(Type::RcAlternative {
        payload: rc,
        handles: vec![rc],
    });
    let f = m.function(
        "remap",
        Signature {
            parameters: vec![choice],
            result: choice,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let block = b.block(&[choice], o()).unwrap();
    let value = b.parameters(block).unwrap()[0];
    let remapped = b
        .append(
            block,
            choice,
            Operation::RcAlternativeRemap {
                value,
                cases: vec![0],
            },
            o(),
        )
        .unwrap();
    b.terminate(block, ret(remapped)).unwrap();
    verify(&m).unwrap();
    verify_owned(&m).unwrap();
    for cases in [vec![], vec![1], vec![usize::MAX]] {
        let mut broken = m.clone();
        let Operation::RcAlternativeRemap { cases: mapping, .. } =
            &mut broken.functions[f.0].blocks[0].instructions[0].operation
        else {
            unreachable!()
        };
        *mapping = cases;
        assert!(verify(&broken).is_err());
    }
    let f = m.function(
        "duplicate_release",
        Signature {
            parameters: vec![choice],
            result: unit,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let block = b.block(&[choice], o()).unwrap();
    let value = b.parameters(block).unwrap()[0];
    b.append(block, unit, Operation::RcAlternativeRelease(value), o())
        .unwrap();
    let result = b
        .append(block, unit, Operation::RcAlternativeRelease(value), o())
        .unwrap();
    b.terminate(block, ret(result)).unwrap();
    verify(&m).unwrap();
    assert!(verify_owned(&m).is_err());
}

#[test]
fn rc_case_graph_equivalence_checks_masks_after_recursive_edges() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let rc_int = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "CaseInt".into(),
        },
        arguments: vec![int],
    });
    let alias = m.intern_type(Type::ProcessAlias { payload: rc_int });
    let source = m.intern_type(Type::Adt {
        name: "CaseChain".into(),
        arguments: vec![],
        variants: vec![],
    });
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "CaseRoot".into(),
        },
        arguments: vec![source],
    });
    let variants = |child, right| {
        vec![
            Variant {
                name: "end".into(),
                fields: vec![],
            },
            Variant {
                name: "node".into(),
                fields: vec![child, right],
            },
        ]
    };
    m.types[source.0] = Type::Adt {
        name: "CaseChain".into(),
        arguments: vec![],
        variants: variants(rc, rc_int),
    };
    let a = TypeId(m.types.len());
    m.types.push(Type::OwnedAdt {
        payload: source,
        variants: vec![],
    });
    let b = TypeId(m.types.len());
    m.types.push(Type::OwnedAdt {
        payload: source,
        variants: vec![],
    });
    let rc_a = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "CaseRoot".into(),
        },
        arguments: vec![a],
    });
    let rc_b = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "CaseRoot".into(),
        },
        arguments: vec![b],
    });
    let choice_a = m.intern_type(Type::RcAlternative {
        payload: rc,
        handles: vec![rc, rc_a],
    });
    let choice_b = m.intern_type(Type::RcAlternative {
        payload: rc,
        handles: vec![rc, rc_b],
    });
    m.types[a.0] = Type::OwnedAdt {
        payload: source,
        variants: variants(choice_a, alias),
    };
    m.types[b.0] = Type::OwnedAdt {
        payload: source,
        variants: variants(choice_b, alias),
    };
    verify(&m).unwrap();
    assert!(m.payload_widening(rc_a, rc_b) && m.payload_widening(rc_b, rc_a));
    m.types[b.0] = Type::OwnedAdt {
        payload: source,
        variants: variants(choice_b, rc_int),
    };
    verify(&m).unwrap();
    assert!(
        !m.payload_widening(rc_a, rc_b),
        "a cycle cannot prove the following alias-to-owner edge"
    );
}
