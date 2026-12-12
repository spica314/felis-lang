use super::*;

#[test]
fn subnormal_arithmetic_preserves_cpu_bits() {
    for (op, lhs, rhs, expected) in [
        (BinaryOp::Add, 1, 1, 2),
        (BinaryOp::Sub, 0x0080_0000, 0x007f_ffff, 1),
        (BinaryOp::Mul, 1, 0x3f80_0000, 1),
        (BinaryOp::Div, 2, 0x4000_0000, 1),
    ] {
        let mut m = Module::default();
        let float = m.intern_type(Type::F32);
        let int = m.intern_type(Type::I32);
        let boolean = m.intern_type(Type::Bool);
        let lhs = m.constant(Constant::F32Bits(lhs));
        let rhs = m.constant(Constant::F32Bits(rhs));
        let expected = m.constant(Constant::I32(expected));
        let zero = m.constant(Constant::I32(0));
        let one = m.constant(Constant::I32(1));
        let f = function(&mut m, "subnormal", vec![], int);
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let e = b.block(&[], origin()).unwrap();
        let pass = b.block(&[], origin()).unwrap();
        let fail = b.block(&[], origin()).unwrap();
        let lhs = append(&mut b, e, float, Operation::Constant(lhs));
        let rhs = append(&mut b, e, float, Operation::Constant(rhs));
        let value = append(&mut b, e, float, Operation::Binary { op, lhs, rhs });
        let bits = append(&mut b, e, int, Operation::Bitcast(value));
        let expected = append(&mut b, e, int, Operation::Constant(expected));
        let ok = append(
            &mut b,
            e,
            boolean,
            Operation::Compare {
                op: Comparison::Eq,
                lhs: bits,
                rhs: expected,
            },
        );
        b.terminate(
            e,
            Terminator::CondBr {
                condition: ok,
                yes: edge(pass, vec![]),
                no: edge(fail, vec![]),
            },
        )
        .unwrap();
        let zero = append(&mut b, pass, int, Operation::Constant(zero));
        let one = append(&mut b, fail, int, Operation::Constant(one));
        b.terminate(pass, ret(zero)).unwrap();
        b.terminate(fail, ret(one)).unwrap();
        assert_eq!(run(&m, f), 0, "{op:?}");
    }
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[test]
fn selected_integer_division_and_remainder_trap() {
    use std::os::unix::process::ExitStatusExt;
    for op in [BinaryOp::Div, BinaryOp::Rem] {
        for (a, z) in [
            (Constant::I32(1), Constant::I32(0)),
            (Constant::I32(i32::MIN), Constant::I32(-1)),
            (Constant::I64(1), Constant::I64(0)),
            (Constant::I64(i64::MIN), Constant::I64(-1)),
            (Constant::U8(1), Constant::U8(0)),
        ] {
            let mut m = Module::default();
            let ty = m.intern_type(a.ty());
            let int = m.intern_type(Type::I32);
            let a = m.constant(a);
            let z = m.constant(z);
            let f = function(&mut m, "trap", vec![], int);
            let mut b = FunctionBuilder::new(&mut m, f).unwrap();
            let e = b.block(&[], origin()).unwrap();
            let lhs = append(&mut b, e, ty, Operation::Constant(a));
            let rhs = append(&mut b, e, ty, Operation::Constant(z));
            let result = append(&mut b, e, ty, Operation::Binary { op, lhs, rhs });
            let result = if ty == int {
                result
            } else {
                append(&mut b, e, int, Operation::Convert(result))
            };
            b.terminate(e, ret(result)).unwrap();
            assert_eq!(run_status(&m, f).signal(), Some(8), "{op:?}, {ty:?}");
        }
    }
}

fn check_numeric(
    lhs: Constant,
    rhs: Option<Constant>,
    result: Constant,
    operation: impl FnOnce(ValueId, Option<ValueId>) -> Operation,
) {
    let case = format!("{lhs:?}, {rhs:?} -> {result:?}");
    let mut m = Module::default();
    let input_ty = m.intern_type(lhs.ty());
    let result_ty = m.intern_type(result.ty());
    let int = m.intern_type(Type::I32);
    let boolean = m.intern_type(Type::Bool);
    let lhs = m.constant(lhs);
    let rhs = rhs.map(|v| m.constant(v));
    let expected = m.constant(result);
    let zero = m.constant(Constant::I32(0));
    let one = m.constant(Constant::I32(1));
    let f = function(&mut m, "numeric", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let e = b.block(&[], origin()).unwrap();
    let pass = b.block(&[], origin()).unwrap();
    let fail = b.block(&[], origin()).unwrap();
    let lhs = append(&mut b, e, input_ty, Operation::Constant(lhs));
    let rhs = rhs.map(|id| append(&mut b, e, input_ty, Operation::Constant(id)));
    let actual = append(&mut b, e, result_ty, operation(lhs, rhs));
    let expected = append(&mut b, e, result_ty, Operation::Constant(expected));
    let ok = append(
        &mut b,
        e,
        boolean,
        Operation::Compare {
            op: Comparison::Eq,
            lhs: actual,
            rhs: expected,
        },
    );
    b.terminate(
        e,
        Terminator::CondBr {
            condition: ok,
            yes: edge(pass, vec![]),
            no: edge(fail, vec![]),
        },
    )
    .unwrap();
    let zero = append(&mut b, pass, int, Operation::Constant(zero));
    let one = append(&mut b, fail, int, Operation::Constant(one));
    b.terminate(pass, ret(zero)).unwrap();
    b.terminate(fail, ret(one)).unwrap();
    assert_eq!(run(&m, f), 0, "{case}");
}
#[test]
fn numeric_operations_conversions_and_boundaries() {
    use BinaryOp::*;
    for (op, a, z, expected) in [
        (Add, i32::MAX, 1, i32::MIN),
        (Sub, i32::MIN, 1, i32::MAX),
        (Mul, 1 << 30, 4, 0),
        (Div, -17, 3, -5),
        (Rem, -17, 3, -2),
        (Xor, -1, 0x5555, !0x5555),
        (Shl, 1, 33, 2),
        (Shl, 1, -1, i32::MIN),
        (Shl, 1, -32, 1),
        (Shr, -8, -1, 1),
        (Shr, -8, 1, 0x7fff_fffc),
    ] {
        check_numeric(
            Constant::I32(a),
            Some(Constant::I32(z)),
            Constant::I32(expected),
            |lhs, rhs| Operation::Binary {
                op,
                lhs,
                rhs: rhs.unwrap(),
            },
        );
    }
    for (op, a, z, expected) in [
        (Add, i64::MAX, 1, i64::MIN),
        (Sub, i64::MIN, 1, i64::MAX),
        (Mul, 1 << 62, 4, 0),
        (Div, -17, 3, -5),
        (Rem, -17, 3, -2),
        (Xor, i64::MIN, i64::MAX, -1),
        (Xor, 0x0123456789abcdef, 0, 0x0123456789abcdef),
        (Shl, 1, 63, i64::MIN),
        (Shl, 1, 64, 1),
        (Shl, 1, -1, i64::MIN),
        (Shr, -1, 1, i64::MAX),
        (Shr, i64::MIN, 63, 1),
        (Shr, i64::MIN, 128, i64::MIN),
    ] {
        check_numeric(
            Constant::I64(a),
            Some(Constant::I64(z)),
            Constant::I64(expected),
            |lhs, rhs| Operation::Binary {
                op,
                lhs,
                rhs: rhs.unwrap(),
            },
        );
    }
    for (op, a, z, expected) in [
        (Add, 255, 1, 0),
        (Sub, 0, 1, 255),
        (Mul, 128, 2, 0),
        (Div, 255, 2, 127),
        (Rem, 255, 2, 1),
    ] {
        check_numeric(
            Constant::U8(a),
            Some(Constant::U8(z)),
            Constant::U8(expected),
            |lhs, rhs| Operation::Binary {
                op,
                lhs,
                rhs: rhs.unwrap(),
            },
        );
    }
    for (op, a, z, expected) in [
        (Add, 1.25, 2.5, 3.75),
        (Sub, 1.25, 2.5, -1.25),
        (Mul, 1.25, 2.5, 3.125),
        (Div, 2.5, 1.25, 2.0),
    ] {
        check_numeric(
            Constant::F32Bits(f32::to_bits(a)),
            Some(Constant::F32Bits(f32::to_bits(z))),
            Constant::F32Bits(f32::to_bits(expected)),
            |lhs, rhs| Operation::Binary {
                op,
                lhs,
                rhs: rhs.unwrap(),
            },
        );
    }
    let pairs = [
        (Constant::I32(-257), Constant::I64(-257)),
        (Constant::I32(-257), Constant::U8(255)),
        (
            Constant::I32(-257),
            Constant::F32Bits((-257.0f32).to_bits()),
        ),
        (Constant::I64(0x1_0000_002a), Constant::I32(42)),
        (Constant::I64(0x1_0000_002a), Constant::U8(42)),
        (
            Constant::I64(-1024),
            Constant::F32Bits((-1024.0f32).to_bits()),
        ),
        (Constant::U8(255), Constant::I32(255)),
        (Constant::U8(255), Constant::I64(255)),
        (Constant::U8(255), Constant::F32Bits(255.0f32.to_bits())),
        (Constant::F32Bits((-42.75f32).to_bits()), Constant::I32(-42)),
        (Constant::F32Bits((-42.75f32).to_bits()), Constant::I64(-42)),
        (Constant::F32Bits(257.75f32.to_bits()), Constant::U8(1)),
        (
            Constant::F32Bits(f32::NAN.to_bits()),
            Constant::I32(i32::MIN),
        ),
        (
            Constant::F32Bits(f32::INFINITY.to_bits()),
            Constant::I64(i64::MIN),
        ),
    ];
    for (input, output) in pairs {
        check_numeric(input, None, output, |v, _| Operation::Convert(v));
    }
    check_numeric(
        Constant::F32Bits(9.0f32.to_bits()),
        None,
        Constant::F32Bits(3.0f32.to_bits()),
        |v, _| Operation::Sqrt(v),
    );
    // Signed zero can be observed by its reciprocal sign.
    check_numeric(
        Constant::F32Bits(1.0f32.to_bits()),
        Some(Constant::F32Bits((-0.0f32).to_bits())),
        Constant::F32Bits(f32::NEG_INFINITY.to_bits()),
        |lhs, rhs| Operation::Binary {
            op: Div,
            lhs,
            rhs: rhs.unwrap(),
        },
    );
}
#[test]
fn comparisons_keep_cpu_profile_including_unordered_nan() {
    // The existing CPU profile deliberately has unordered Eq/Le/Lt = true.
    for (a, z) in [
        (Constant::I32(-7), Constant::I32(2)),
        (Constant::I64(i64::MIN), Constant::I64(i64::MAX)),
        (Constant::U8(255), Constant::U8(1)),
        (
            Constant::F32Bits(f32::NAN.to_bits()),
            Constant::F32Bits(1.0f32.to_bits()),
        ),
        (
            Constant::F32Bits((-0.0f32).to_bits()),
            Constant::F32Bits(0.0f32.to_bits()),
        ),
    ] {
        for op in [
            Comparison::Eq,
            Comparison::Lt,
            Comparison::Le,
            Comparison::Gt,
            Comparison::Ge,
        ] {
            let expected = match (&a, &z) {
                (Constant::I32(a), Constant::I32(z)) => match op {
                    Comparison::Eq => a == z,
                    Comparison::Lt => a < z,
                    Comparison::Le => a <= z,
                    Comparison::Gt => a > z,
                    Comparison::Ge => a >= z,
                },
                (Constant::I64(a), Constant::I64(z)) => match op {
                    Comparison::Eq => a == z,
                    Comparison::Lt => a < z,
                    Comparison::Le => a <= z,
                    Comparison::Gt => a > z,
                    Comparison::Ge => a >= z,
                },
                (Constant::U8(a), Constant::U8(z)) => match op {
                    Comparison::Eq => a == z,
                    Comparison::Lt => a < z,
                    Comparison::Le => a <= z,
                    Comparison::Gt => a > z,
                    Comparison::Ge => a >= z,
                },
                (Constant::F32Bits(a), Constant::F32Bits(z)) => {
                    let a = f32::from_bits(*a);
                    let z = f32::from_bits(*z);
                    if a.is_nan() || z.is_nan() {
                        matches!(op, Comparison::Eq | Comparison::Lt | Comparison::Le)
                    } else {
                        match op {
                            Comparison::Eq => a == z,
                            Comparison::Lt => a < z,
                            Comparison::Le => a <= z,
                            Comparison::Gt => a > z,
                            Comparison::Ge => a >= z,
                        }
                    }
                }
                _ => unreachable!(),
            };
            let mut m = Module::default();
            let ty = m.intern_type(a.ty());
            let int = m.intern_type(Type::I32);
            let boolean = m.intern_type(Type::Bool);
            let a = m.constant(a.clone());
            let z = m.constant(z.clone());
            let yes = m.constant(Constant::I32(1));
            let no = m.constant(Constant::I32(0));
            let f = function(&mut m, "compare", vec![], int);
            let mut b = FunctionBuilder::new(&mut m, f).unwrap();
            let e = b.block(&[], origin()).unwrap();
            let pass = b.block(&[], origin()).unwrap();
            let fail = b.block(&[], origin()).unwrap();
            let a = append(&mut b, e, ty, Operation::Constant(a));
            let z = append(&mut b, e, ty, Operation::Constant(z));
            let condition = append(
                &mut b,
                e,
                boolean,
                Operation::Compare { op, lhs: a, rhs: z },
            );
            b.terminate(
                e,
                Terminator::CondBr {
                    condition,
                    yes: edge(pass, vec![]),
                    no: edge(fail, vec![]),
                },
            )
            .unwrap();
            let yes = append(&mut b, pass, int, Operation::Constant(yes));
            let no = append(&mut b, fail, int, Operation::Constant(no));
            b.terminate(pass, ret(yes)).unwrap();
            b.terminate(fail, ret(no)).unwrap();
            assert_eq!(run(&m, f), i32::from(expected), "{op:?}");
        }
    }
}
