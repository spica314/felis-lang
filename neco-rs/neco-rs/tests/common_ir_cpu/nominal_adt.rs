use super::*;

fn nominal_adt_module(selected: usize, unpack: usize, linear: bool) -> (Module, FunctionId) {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let empty = m.intern_type(Type::Struct {
        name: "test::Empty".into(),
        fields: vec![],
    });
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![int],
    });
    let field = if linear { array } else { int };
    let adt = m.intern_type(Type::Adt {
        name: "test::Choice".into(),
        arguments: vec![field],
        variants: vec![
            Variant {
                name: "Nothing".into(),
                fields: vec![],
            },
            Variant {
                name: "Some".into(),
                fields: vec![field, empty],
            },
        ],
    });
    let fields = m.intern_type(Type::Tuple(if unpack == 0 {
        vec![]
    } else {
        vec![field, empty]
    }));
    let tagged = m.intern_type(Type::Tuple(vec![adt, int]));
    let length = m.constant(Constant::I32(2));
    let answer = m.constant(Constant::I32(37));
    let new = m
        .owned_array_intrinsic(ArrayIntrinsic::New, array, int)
        .unwrap();
    let free = m
        .owned_array_intrinsic(ArrayIntrinsic::Free, array, int)
        .unwrap();
    let identity = function(&mut m, "identity", vec![adt], adt);
    {
        let mut b = FunctionBuilder::new(&mut m, identity).unwrap();
        let block = b.block(&[adt], origin()).unwrap();
        let value = b.parameters(block).unwrap()[0];
        b.terminate(block, ret(value)).unwrap();
    }
    let entry = function(&mut m, "main", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, entry).unwrap();
    let block = b.block(&[], origin()).unwrap();
    let values = if selected == 0 {
        vec![]
    } else {
        let input = if linear {
            let len = append(&mut b, block, int, Operation::Constant(length));
            append(
                &mut b,
                block,
                array,
                Operation::Intrinsic {
                    intrinsic: new,
                    arguments: vec![len],
                },
            )
        } else {
            append(&mut b, block, int, Operation::Constant(answer))
        };
        let empty = append(&mut b, block, empty, Operation::Aggregate(vec![]));
        vec![input, empty]
    };
    let v = append(
        &mut b,
        block,
        adt,
        Operation::Variant {
            variant: selected,
            fields: values,
        },
    );
    let v = append(
        &mut b,
        block,
        adt,
        Operation::Call {
            function: identity,
            arguments: vec![v],
        },
    );
    let pair = append(&mut b, block, tagged, Operation::VariantTag(v));
    let v = append(
        &mut b,
        block,
        adt,
        Operation::Project {
            aggregate: pair,
            field: 0,
        },
    );
    let tag = append(
        &mut b,
        block,
        int,
        Operation::Project {
            aggregate: pair,
            field: 1,
        },
    );
    let payload = append(
        &mut b,
        block,
        fields,
        Operation::VariantUnpack {
            value: v,
            variant: unpack,
        },
    );
    let result = if unpack == 0 {
        tag
    } else {
        let value = append(
            &mut b,
            block,
            field,
            Operation::Project {
                aggregate: payload,
                field: 0,
            },
        );
        append(
            &mut b,
            block,
            empty,
            Operation::Project {
                aggregate: payload,
                field: 1,
            },
        );
        if linear {
            append(
                &mut b,
                block,
                unit,
                Operation::Intrinsic {
                    intrinsic: free,
                    arguments: vec![value],
                },
            );
            tag
        } else {
            value
        }
    };
    b.terminate(block, ret(result)).unwrap();
    (m, entry)
}

#[test]
fn nominal_adt_variants_calls_and_complete_owner_decomposition() {
    for linear in [false, true] {
        for selected in [0, 1] {
            let (m, entry) = nominal_adt_module(selected, selected, linear);
            verify_owned(&m).unwrap();
            assert_eq!(
                run(&m, entry),
                if selected == 1 && !linear {
                    37
                } else {
                    selected as i32
                }
            );
        }
    }
}

#[test]
fn nominal_adt_wrong_variant_traps_before_field_transfer() {
    use std::os::unix::process::ExitStatusExt;
    for linear in [false, true] {
        for (selected, unpack) in [(0, 1), (1, 0)] {
            let (m, entry) = nominal_adt_module(selected, unpack, linear);
            assert_eq!(run_status(&m, entry).signal(), Some(4));
        }
    }
}
