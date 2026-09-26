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
