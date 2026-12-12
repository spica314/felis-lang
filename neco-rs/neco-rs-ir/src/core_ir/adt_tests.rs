use super::*;

fn adt(m: &mut Module, name: &str, arguments: Vec<TypeId>, fields: Vec<TypeId>) -> TypeId {
    m.intern_type(Type::Adt {
        name: name.into(),
        arguments,
        variants: vec![Variant {
            name: "Some".into(),
            fields,
        }],
    })
}

#[test]
fn nominal_identity_includes_concrete_arguments_and_variant_layout() {
    let mut m = Module::default();
    let i32 = m.intern_type(Type::I32);
    let i64 = m.intern_type(Type::I64);
    let a = adt(&mut m, "pkg::Option", vec![i32], vec![i32]);
    let b = adt(&mut m, "pkg::Option", vec![i64], vec![i64]);
    let c = adt(&mut m, "other::Option", vec![i32], vec![i32]);
    assert_ne!(a, b);
    assert_ne!(a, c);
    verify(&m).unwrap();
    adt(&mut m, "pkg::Option", vec![i32], vec![i64]);
    assert_eq!(verify(&m).unwrap_err().kind, ErrorKind::Type);
}

#[test]
fn variant_fields_determine_copy_or_linear_and_payload_safety() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let copy = adt(&mut m, "pkg::Copy", vec![], vec![int]);
    let boxed = m.intern_type(Type::LeakBox { payload: copy });
    assert_eq!(m.ownership(copy), Ownership::Copy);
    assert!(m.leak_box_intrinsic(LeakBoxIntrinsic::New, boxed).is_some());
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![int],
    });
    let owned = adt(&mut m, "pkg::Owned", vec![], vec![array]);
    assert_eq!(m.ownership(owned), Ownership::Linear);
    let rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc { name: "Rc".into() },
        arguments: vec![owned],
    });
    assert!(m.owned_rc_intrinsic(RcIntrinsic::New, rc).is_none());
    let copy_rc = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "pkg::CopyRc".into(),
        },
        arguments: vec![copy],
    });
    for op in [
        RcIntrinsic::New,
        RcIntrinsic::Share,
        RcIntrinsic::Read,
        RcIntrinsic::Release,
    ] {
        assert!(m.owned_rc_intrinsic(op, copy_rc).is_some());
    }
    verify_owned(&m).unwrap();
    let invalid = m.intern_type(Type::LeakBox { payload: owned });
    assert!(
        m.leak_box_intrinsic(LeakBoxIntrinsic::New, invalid)
            .is_none()
    );
    assert_eq!(verify(&m).unwrap_err().kind, ErrorKind::Type);
}

#[test]
fn inline_cycles_rejected_and_handle_recursion_preserved() {
    let mut m = Module::default();
    m.intern_type(Type::Struct {
        name: "pkg::Cycle".into(),
        fields: vec![TypeId(0)],
    });
    assert_eq!(verify(&m).unwrap_err().kind, ErrorKind::Type);
    m.types.clear();
    adt(&mut m, "pkg::Node", vec![], vec![TypeId(1)]);
    m.intern_type(Type::LeakBox { payload: TypeId(0) });
    verify(&m).unwrap();
    assert_eq!(m.ownership(TypeId(0)), Ownership::Copy);
}

#[test]
fn malformed_variant_declarations_rejected() {
    for variants in [
        vec![],
        vec![Variant {
            name: "".into(),
            fields: vec![],
        }],
        vec![
            Variant {
                name: "Same".into(),
                fields: vec![]
            };
            2
        ],
        vec![Variant {
            name: "Unknown".into(),
            fields: vec![TypeId(999)],
        }],
    ] {
        let mut m = Module::default();
        m.intern_type(Type::Adt {
            name: "pkg::Bad".into(),
            arguments: vec![],
            variants,
        });
        assert!(verify(&m).is_err());
    }
}

#[test]
fn payload_views_cannot_escape_or_enter_storage() {
    for storage in [0, 1, 2, 3, 4] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let view = m.intern_type(Type::PayloadView { payload: int });
        match storage {
            0 => {
                m.intern_type(Type::Tuple(vec![view]));
            }
            1 => {
                m.intern_type(Type::LeakBox { payload: view });
            }
            2 => {
                m.intern_type(Type::PayloadView { payload: view });
            }
            3 => {
                m.intern_type(Type::Ref {
                    pointee: view,
                    access: Access::ReadOnly,
                    space: AddressSpace::CpuLocal,
                });
            }
            _ => {
                let f = m.function(
                    "escape",
                    Signature {
                        parameters: vec![view],
                        result: view,
                    },
                    Target::Cpu,
                );
                let mut b = FunctionBuilder::new(&mut m, f).unwrap();
                let entry = b.block(&[view], Origin::generated("test")).unwrap();
                let v = b.parameters(entry).unwrap()[0];
                b.terminate(
                    entry,
                    Terminator::Return {
                        value: v,
                        end_regions: vec![],
                    },
                )
                .unwrap();
            }
        }
        assert!(verify(&m).is_err());
        assert!(verify_owned(&m).is_err());
    }
}

#[test]
fn unsupported_payload_generation_is_transactional() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let reference = m.intern_type(Type::Ref {
        pointee: int,
        access: Access::ReadOnly,
        space: AddressSpace::CpuLocal,
    });
    let before = format!("{m:?}");
    assert!(m.owned_payload_functions(reference).is_err());
    assert_eq!(format!("{m:?}"), before);
}

#[test]
fn variant_peek_checks_complete_copy_payload_and_owner_return() {
    for (linear, wrong_owner, wrong_fields, variant, target) in [
        (false, false, false, 0, Target::Cpu),
        (true, false, false, 0, Target::Cpu),
        (false, true, false, 0, Target::Cpu),
        (false, false, true, 0, Target::Cpu),
        (false, false, false, 1, Target::Cpu),
        (false, false, false, 0, Target::Ptx),
    ] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let field = if linear {
            m.intern_type(Type::Resource {
                kind: ResourceKind::ArrayVl,
                arguments: vec![int],
            })
        } else {
            int
        };
        let nominal = adt(&mut m, "Peek", vec![], vec![field]);
        let fields = m.intern_type(Type::Tuple(if wrong_fields { vec![] } else { vec![field] }));
        let result = m.intern_type(Type::Tuple(vec![
            if wrong_owner { int } else { nominal },
            fields,
        ]));
        let f = m.function(
            "peek",
            Signature {
                parameters: vec![nominal],
                result,
            },
            target,
        );
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let entry = b.block(&[nominal], Origin::generated("test")).unwrap();
        let value = b.parameters(entry).unwrap()[0];
        let value = b
            .append(
                entry,
                result,
                Operation::VariantPeek { value, variant },
                Origin::generated("test"),
            )
            .unwrap();
        b.terminate(
            entry,
            Terminator::Return {
                value,
                end_regions: vec![],
            },
        )
        .unwrap();
        let valid =
            !linear && !wrong_owner && !wrong_fields && variant == 0 && target == Target::Cpu;
        assert_eq!(verify(&m).is_ok(), valid);
        assert_eq!(verify_owned(&m).is_ok(), valid);
    }
}

#[test]
fn nested_tag_checks_product_paths_and_owner_return() {
    for (path, wrong_owner, target, valid) in [
        (
            vec![VariantProjection {
                variant: None,
                field: 0,
            }],
            false,
            Target::Cpu,
            true,
        ),
        (
            vec![VariantProjection {
                variant: None,
                field: 1,
            }],
            false,
            Target::Cpu,
            false,
        ),
        (
            vec![VariantProjection {
                variant: Some(0),
                field: 0,
            }],
            false,
            Target::Cpu,
            false,
        ),
        (
            vec![VariantProjection {
                variant: None,
                field: 0,
            }],
            true,
            Target::Cpu,
            false,
        ),
        (
            vec![VariantProjection {
                variant: None,
                field: 0,
            }],
            false,
            Target::Ptx,
            false,
        ),
    ] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let nominal = adt(&mut m, "Tag", vec![], vec![int]);
        let root = m.intern_type(Type::Tuple(vec![nominal]));
        let result = m.intern_type(Type::Tuple(vec![
            if wrong_owner { nominal } else { root },
            int,
        ]));
        let f = m.function(
            "tag",
            Signature {
                parameters: vec![root],
                result,
            },
            target,
        );
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let entry = b.block(&[root], Origin::generated("test")).unwrap();
        let value = b.parameters(entry).unwrap()[0];
        let value = b
            .append(
                entry,
                result,
                Operation::VariantTagAt { value, path },
                Origin::generated("test"),
            )
            .unwrap();
        b.terminate(
            entry,
            Terminator::Return {
                value,
                end_regions: vec![],
            },
        )
        .unwrap();
        assert_eq!(verify(&m).is_ok(), valid);
        assert_eq!(verify_owned(&m).is_ok(), valid);
    }
}

#[test]
fn copy_projection_checks_path_field_ownership_target_and_exact_root() {
    for (field, wrong_owner, wrong_result, target, valid) in [
        (0, false, false, Target::Cpu, true),
        (1, false, false, Target::Cpu, false),
        (2, false, false, Target::Cpu, false),
        (0, true, false, Target::Cpu, false),
        (0, false, true, Target::Cpu, false),
        (0, false, false, Target::Ptx, false),
    ] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let array = m.intern_type(Type::Resource {
            kind: ResourceKind::ArrayVl,
            arguments: vec![int],
        });
        let nominal = adt(&mut m, "Mixed", vec![], vec![int, array]);
        let selected = if field == 1 { array } else { int };
        let result = m.intern_type(Type::Tuple(vec![
            if wrong_owner { int } else { nominal },
            if wrong_result { nominal } else { selected },
        ]));
        let f = m.function(
            "inspect",
            Signature {
                parameters: vec![nominal],
                result,
            },
            target,
        );
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let entry = b.block(&[nominal], Origin::generated("test")).unwrap();
        let root = b.parameters(entry).unwrap()[0];
        let value = b
            .append(
                entry,
                result,
                Operation::CopyAt {
                    value: root,
                    path: vec![VariantProjection {
                        variant: Some(0),
                        field,
                    }],
                },
                Origin::generated("test"),
            )
            .unwrap();
        b.terminate(
            entry,
            Terminator::Return {
                value,
                end_regions: vec![],
            },
        )
        .unwrap();
        assert_eq!(verify(&m).is_ok(), valid);
        assert_eq!(verify_owned(&m).is_ok(), valid);
    }
}
