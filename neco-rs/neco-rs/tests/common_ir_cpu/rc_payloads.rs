use super::*;

#[test]
fn payload_callbacks_preserve_nested_copy_variants_leakboxes_and_empty_offsets() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let float = m.intern_type(Type::F32);
    let empty = m.intern_type(Type::Struct {
        name: "test::EmptyOffset".into(),
        fields: vec![],
    });
    let adt = m.intern_type(Type::Adt {
        name: "test::CopyFloat".into(),
        arguments: vec![float],
        variants: vec![
            Variant {
                name: "None".into(),
                fields: vec![],
            },
            Variant {
                name: "Some".into(),
                fields: vec![unit, float, empty],
            },
        ],
    });
    let leak = m.intern_type(Type::LeakBox { payload: adt });
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![int],
    });
    let payload = m.intern_type(Type::Struct {
        name: "test::MixedPayload".into(),
        fields: vec![unit, empty, adt, array, leak],
    });
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "test::MixedRc".into(),
        },
        arguments: vec![payload],
    });
    let callbacks = m.owned_payload_functions(payload).unwrap();
    let read_pair = m.intern_type(Type::Tuple(vec![rc, payload]));
    let adt_fields = m.intern_type(Type::Tuple(vec![unit, float, empty]));
    let new = m
        .owned_array_intrinsic(ArrayIntrinsic::New, array, int)
        .unwrap();
    let free = m
        .owned_array_intrinsic(ArrayIntrinsic::Free, array, int)
        .unwrap();
    let leak_new = m.leak_box_intrinsic(LeakBoxIntrinsic::New, leak).unwrap();
    let leak_read = m.leak_box_intrinsic(LeakBoxIntrinsic::Read, leak).unwrap();
    let unit_c = m.constant(Constant::Unit);
    let zero = m.constant(Constant::I32(0));
    let bits = m.constant(Constant::F32Bits(0x7f80_0025));
    let expected = m.constant(Constant::I32(0x7f80_0025));
    let boolean = m.intern_type(Type::Bool);
    let success = m.constant(Constant::I32(37));
    let entry = function(&mut m, "main", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, entry).unwrap();
    let block = b.block(&[], origin()).unwrap();
    let ok = b.block(&[], origin()).unwrap();
    let bad = b.block(&[], origin()).unwrap();
    let u = append(&mut b, block, unit, Operation::Constant(unit_c));
    let e = append(&mut b, block, empty, Operation::Aggregate(vec![]));
    let f = append(&mut b, block, float, Operation::Constant(bits));
    let a = append(
        &mut b,
        block,
        adt,
        Operation::Variant {
            variant: 1,
            fields: vec![u, f, e],
        },
    );
    let l = append(
        &mut b,
        block,
        leak,
        Operation::Intrinsic {
            intrinsic: leak_new,
            arguments: vec![a],
        },
    );
    let z = append(&mut b, block, int, Operation::Constant(zero));
    let arr = append(
        &mut b,
        block,
        array,
        Operation::Intrinsic {
            intrinsic: new,
            arguments: vec![z],
        },
    );
    let p = append(
        &mut b,
        block,
        payload,
        Operation::Aggregate(vec![u, e, a, arr, l]),
    );
    let r = append(
        &mut b,
        block,
        rc,
        Operation::RcNew {
            payload: p,
            clone: callbacks.clone,
            drop: callbacks.drop,
        },
    );
    let p = append(
        &mut b,
        block,
        read_pair,
        Operation::RcRead {
            value: r,
            clone: callbacks.clone,
        },
    );
    let r = append(
        &mut b,
        block,
        rc,
        Operation::Project {
            aggregate: p,
            field: 0,
        },
    );
    let p = append(
        &mut b,
        block,
        payload,
        Operation::Project {
            aggregate: p,
            field: 1,
        },
    );
    let mut values = vec![];
    for (field, ty) in [unit, empty, adt, array, leak].into_iter().enumerate() {
        values.push(append(
            &mut b,
            block,
            ty,
            Operation::Project {
                aggregate: p,
                field,
            },
        ));
    }
    append(
        &mut b,
        block,
        unit,
        Operation::Intrinsic {
            intrinsic: free,
            arguments: vec![values[3]],
        },
    );
    append(
        &mut b,
        block,
        unit,
        Operation::RcRelease {
            value: r,
            drop: callbacks.drop,
        },
    );
    // Copy variant and LeakBox remain readable after the owned parent is freed.
    let boxed = append(
        &mut b,
        block,
        adt,
        Operation::Intrinsic {
            intrinsic: leak_read,
            arguments: vec![values[4]],
        },
    );
    let mut comparisons = vec![];
    let expected = append(&mut b, block, int, Operation::Constant(expected));
    for v in [values[2], boxed] {
        let fields = append(
            &mut b,
            block,
            adt_fields,
            Operation::VariantUnpack {
                value: v,
                variant: 1,
            },
        );
        let f = append(
            &mut b,
            block,
            float,
            Operation::Project {
                aggregate: fields,
                field: 1,
            },
        );
        let bits = append(&mut b, block, int, Operation::Bitcast(f));
        comparisons.push(append(
            &mut b,
            block,
            boolean,
            Operation::Compare {
                op: Comparison::Eq,
                lhs: bits,
                rhs: expected,
            },
        ));
    }
    let check_second = b.block(&[], origin()).unwrap();
    b.terminate(
        block,
        Terminator::CondBr {
            condition: comparisons[0],
            yes: edge(check_second, vec![]),
            no: edge(bad, vec![]),
        },
    )
    .unwrap();
    b.terminate(
        check_second,
        Terminator::CondBr {
            condition: comparisons[1],
            yes: edge(ok, vec![]),
            no: edge(bad, vec![]),
        },
    )
    .unwrap();
    let result = append(&mut b, ok, int, Operation::Constant(success));
    b.terminate(ok, ret(result)).unwrap();
    b.terminate(
        bad,
        Terminator::Trap {
            end_regions: vec![],
        },
    )
    .unwrap();
    verify_owned(&m).unwrap();
    assert_eq!(run(&m, entry), 37);
}

#[test]
fn recursive_nominal_shell_payloads_clone_and_drop_through_function_ids() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let node = TypeId(m.types.len());
    m.types.push(Type::Adt {
        name: "test::DirectList".into(),
        arguments: vec![],
        variants: vec![
            Variant {
                name: "Nil".into(),
                fields: vec![],
            },
            Variant {
                name: "Cons".into(),
                fields: vec![int, node],
            },
        ],
    });
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "test::RcList".into(),
        },
        arguments: vec![node],
    });
    let functions = m.owned_payload_functions(node).unwrap();
    let pair = m.intern_type(Type::Tuple(vec![rc, node]));
    let fields = m.intern_type(Type::Tuple(vec![int, node]));
    let c = m.constant(Constant::I32(37));
    let entry = function(&mut m, "main", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, entry).unwrap();
    let block = b.block(&[], origin()).unwrap();
    let nil = append(
        &mut b,
        block,
        node,
        Operation::Variant {
            variant: 0,
            fields: vec![],
        },
    );
    let v = append(&mut b, block, int, Operation::Constant(c));
    let cons = append(
        &mut b,
        block,
        node,
        Operation::Variant {
            variant: 1,
            fields: vec![v, nil],
        },
    );
    let r = append(
        &mut b,
        block,
        rc,
        Operation::RcNew {
            payload: cons,
            clone: functions.clone,
            drop: functions.drop,
        },
    );
    let p = append(
        &mut b,
        block,
        pair,
        Operation::RcRead {
            value: r,
            clone: functions.clone,
        },
    );
    let r = append(
        &mut b,
        block,
        rc,
        Operation::Project {
            aggregate: p,
            field: 0,
        },
    );
    let cloned = append(
        &mut b,
        block,
        node,
        Operation::Project {
            aggregate: p,
            field: 1,
        },
    );
    let p = append(
        &mut b,
        block,
        fields,
        Operation::VariantUnpack {
            value: cloned,
            variant: 1,
        },
    );
    let result = append(
        &mut b,
        block,
        int,
        Operation::Project {
            aggregate: p,
            field: 0,
        },
    );
    let child = append(
        &mut b,
        block,
        node,
        Operation::Project {
            aggregate: p,
            field: 1,
        },
    );
    append(
        &mut b,
        block,
        unit,
        Operation::Call {
            function: functions.drop,
            arguments: vec![child],
        },
    );
    append(
        &mut b,
        block,
        unit,
        Operation::RcRelease {
            value: r,
            drop: functions.drop,
        },
    );
    b.terminate(block, ret(result)).unwrap();
    verify_owned(&m).unwrap();
    assert_eq!(run(&m, entry), 37);
}

/// A borrowed child never releases the process owner; cloning acquires a share.
fn rc_alternative_module() -> (Module, FunctionId) {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "test::Choice".into(),
        },
        arguments: vec![int],
    });
    let alias = m.intern_type(Type::ProcessAlias { payload: rc });
    let choice = m.intern_type(Type::RcAlternative {
        payload: rc,
        handles: vec![rc],
    });
    let callbacks = m.owned_payload_functions(int).unwrap();
    let choice_callbacks = m.owned_payload_functions(choice).unwrap();
    let parent = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "test::ChoiceParent".into(),
        },
        arguments: vec![choice],
    });
    let read = m.intern_type(Type::Tuple(vec![parent, rc]));
    let pair = m.intern_type(Type::Tuple(vec![choice, choice]));
    let constant = m.constant(Constant::I32(37));
    let entry = function(&mut m, "main", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, entry).unwrap();
    let block = b.block(&[], origin()).unwrap();
    let value = append(&mut b, block, int, Operation::Constant(constant));
    let seed = append(
        &mut b,
        block,
        rc,
        Operation::RcNew {
            payload: value,
            clone: callbacks.clone,
            drop: callbacks.drop,
        },
    );
    let seed = append(&mut b, block, alias, Operation::ProcessBind(seed));
    let borrowed = append(&mut b, block, choice, Operation::RcAlternative(seed));
    let root = append(
        &mut b,
        block,
        parent,
        Operation::RcNew {
            payload: borrowed,
            clone: choice_callbacks.clone,
            drop: choice_callbacks.drop,
        },
    );
    let read = append(
        &mut b,
        block,
        read,
        Operation::RcRead {
            value: root,
            clone: choice_callbacks.clone,
        },
    );
    let root = append(
        &mut b,
        block,
        parent,
        Operation::Project {
            aggregate: read,
            field: 0,
        },
    );
    let cloned = append(
        &mut b,
        block,
        rc,
        Operation::Project {
            aggregate: read,
            field: 1,
        },
    );
    append(
        &mut b,
        block,
        unit,
        Operation::RcRelease {
            value: root,
            drop: choice_callbacks.drop,
        },
    );
    let cloned = append(&mut b, block, choice, Operation::RcAlternative(cloned));
    let pair = append(&mut b, block, pair, Operation::RcShare(cloned));
    let shares = [0, 1].map(|field| {
        append(
            &mut b,
            block,
            choice,
            Operation::Project {
                aggregate: pair,
                field,
            },
        )
    });
    for value in shares {
        append(&mut b, block, unit, Operation::RcAlternativeRelease(value));
    }
    let owned = append(
        &mut b,
        block,
        rc,
        Operation::RcNew {
            payload: value,
            clone: callbacks.clone,
            drop: callbacks.drop,
        },
    );
    let owned = append(&mut b, block, choice, Operation::RcAlternative(owned));
    append(&mut b, block, unit, Operation::RcAlternativeRelease(owned));
    append(
        &mut b,
        block,
        unit,
        Operation::ProcessRcRelease {
            value: seed,
            drop: callbacks.drop,
        },
    );
    b.terminate(block, ret(value)).unwrap();
    (m, entry)
}

#[test]
fn rc_alternatives_preserve_borrowed_children_and_owned_shares() {
    let (m, entry) = rc_alternative_module();
    verify_owned(&m).unwrap();
    assert_eq!(run_status(&m, entry).code(), Some(37));
}
