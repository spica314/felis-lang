use super::*;

#[test]
fn unit_call_and_empty_local_region_have_no_abi_leaves() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let reference = m.intern_type(Type::Ref {
        pointee: unit,
        access: Access::ReadWrite,
        space: AddressSpace::CpuLocal,
    });
    let unit_constant = m.constant(Constant::Unit);
    let result = m.constant(Constant::I32(19));
    let helper = function(&mut m, "unit", vec![unit], unit);
    {
        let mut b = FunctionBuilder::new(&mut m, helper).unwrap();
        let e = b.block(&[unit], origin()).unwrap();
        let v = b.parameters(e).unwrap()[0];
        b.terminate(e, ret(v)).unwrap();
    }
    let main = function(&mut m, "main", vec![], int);
    {
        let mut b = FunctionBuilder::new(&mut m, main).unwrap();
        let e = b.block(&[], origin()).unwrap();
        let value = append(&mut b, e, unit, Operation::Constant(unit_constant));
        let region = b.region(unit, origin());
        let ptr = append(
            &mut b,
            e,
            reference,
            Operation::LocalAllocInit {
                region,
                initial: value,
            },
        );
        let value = append(&mut b, e, unit, Operation::Load(ptr));
        let value = append(
            &mut b,
            e,
            unit,
            Operation::Call {
                function: helper,
                arguments: vec![value],
            },
        );
        append(
            &mut b,
            e,
            unit,
            Operation::Store {
                reference: ptr,
                value,
            },
        );
        let result = append(&mut b, e, int, Operation::Constant(result));
        b.terminate(
            e,
            Terminator::Return {
                value: result,
                end_regions: vec![region],
            },
        )
        .unwrap();
    }
    assert_eq!(run(&m, main), 19);
}

#[test]
fn bitcasts_preserve_exact_bits_through_aggregate_calls_and_local_memory() {
    // Float comparison cannot detect signed zero or distinguish NaN payloads.
    for bits in [
        0,
        0x8000_0000,
        1,
        0x007f_ffff,
        0x0080_0000,
        0x3f80_0000,
        0x7f80_0000,
        0xff80_0000,
        0x7fc1_2345,
        0x7f81_2345,
        0xffc1_2345,
    ] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let float = m.intern_type(Type::F32);
        let boolean = m.intern_type(Type::Bool);
        let unit = m.intern_type(Type::Unit);
        let tuple = m.intern_type(Type::Tuple(vec![float, unit]));
        let reference = m.intern_type(Type::Ref {
            pointee: tuple,
            access: Access::ReadWrite,
            space: AddressSpace::CpuLocal,
        });
        let raw = m.constant(Constant::I32(bits as i32));
        let float_bits = m.constant(Constant::F32Bits(bits));
        let unit_const = m.constant(Constant::Unit);
        let zero = m.constant(Constant::I32(0));
        let one = m.constant(Constant::I32(1));
        let identity = function(&mut m, "tuple_identity", vec![tuple], tuple);
        let mut b = FunctionBuilder::new(&mut m, identity).unwrap();
        let e = b.block(&[tuple], origin()).unwrap();
        let param = b.parameters(e).unwrap()[0];
        b.terminate(e, ret(param)).unwrap();
        let f = function(&mut m, "bitcast", vec![], int);
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let e = b.block(&[], origin()).unwrap();
        let pass = b.block(&[], origin()).unwrap();
        let fail = b.block(&[], origin()).unwrap();
        let region = b.region(tuple, origin());
        let raw = append(&mut b, e, int, Operation::Constant(raw));
        let float_value = append(&mut b, e, float, Operation::Bitcast(raw));
        let unit_value = append(&mut b, e, unit, Operation::Constant(unit_const));
        let pair = append(
            &mut b,
            e,
            tuple,
            Operation::Aggregate(vec![float_value, unit_value]),
        );
        let local = append(
            &mut b,
            e,
            reference,
            Operation::LocalAllocInit {
                region,
                initial: pair,
            },
        );
        let snapshot = append(&mut b, e, tuple, Operation::Load(local));
        let called = append(
            &mut b,
            e,
            tuple,
            Operation::Call {
                function: identity,
                arguments: vec![snapshot],
            },
        );
        let projected = append(
            &mut b,
            e,
            float,
            Operation::Project {
                aggregate: called,
                field: 0,
            },
        );
        let actual = append(&mut b, e, int, Operation::Bitcast(projected));
        let ok = append(
            &mut b,
            e,
            boolean,
            Operation::Compare {
                op: Comparison::Eq,
                lhs: raw,
                rhs: actual,
            },
        );
        let literal = append(&mut b, e, float, Operation::Constant(float_bits));
        let literal_bits = append(&mut b, e, int, Operation::Bitcast(literal));
        let literal_ok = append(
            &mut b,
            e,
            boolean,
            Operation::Compare {
                op: Comparison::Eq,
                lhs: raw,
                rhs: literal_bits,
            },
        );
        let second = b.block(&[], origin()).unwrap();
        b.terminate(
            e,
            Terminator::CondBr {
                condition: ok,
                yes: edge(second, vec![]),
                no: edge(fail, vec![]),
            },
        )
        .unwrap();
        b.terminate(
            second,
            Terminator::CondBr {
                condition: literal_ok,
                yes: edge(pass, vec![]),
                no: edge(fail, vec![]),
            },
        )
        .unwrap();
        let zero = append(&mut b, pass, int, Operation::Constant(zero));
        let one = append(&mut b, fail, int, Operation::Constant(one));
        for (block, value) in [(pass, zero), (fail, one)] {
            b.terminate(
                block,
                Terminator::Return {
                    value,
                    end_regions: vec![region],
                },
            )
            .unwrap();
        }
        assert_eq!(run(&m, f), 0, "bits {bits:08x}");
    }
}

#[test]
fn recursive_calls_preserve_live_values_and_aggregate_abi() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let boolean = m.intern_type(Type::Bool);
    let unit = m.intern_type(Type::Unit);
    let empty = m.intern_type(Type::Struct {
        name: "pkg.Empty".into(),
        fields: vec![],
    });
    let tuple = m.intern_type(Type::Tuple(vec![int, unit, empty]));
    let state = m.intern_type(Type::Struct {
        name: "pkg.State".into(),
        fields: vec![tuple, int],
    });
    let zero = m.constant(Constant::I32(0));
    let one = m.constant(Constant::I32(1));
    let five = m.constant(Constant::I32(5));
    let unit_c = m.constant(Constant::Unit);
    let fac = function(&mut m, "factorial", vec![state], state);
    {
        let mut b = FunctionBuilder::new(&mut m, fac).unwrap();
        let entry = b.block(&[state], origin()).unwrap();
        let base = b.block(&[], origin()).unwrap();
        let recurse = b.block(&[], origin()).unwrap();
        let input = b.parameters(entry).unwrap()[0];
        let n = append(
            &mut b,
            entry,
            int,
            Operation::Project {
                aggregate: input,
                field: 1,
            },
        );
        let pair = append(
            &mut b,
            entry,
            tuple,
            Operation::Project {
                aggregate: input,
                field: 0,
            },
        );
        let zero = append(&mut b, entry, int, Operation::Constant(zero));
        let one = append(&mut b, entry, int, Operation::Constant(one));
        let done = append(
            &mut b,
            entry,
            boolean,
            Operation::Compare {
                op: Comparison::Eq,
                lhs: n,
                rhs: zero,
            },
        );
        b.terminate(
            entry,
            Terminator::CondBr {
                condition: done,
                yes: edge(base, vec![]),
                no: edge(recurse, vec![]),
            },
        )
        .unwrap();
        let result = append(&mut b, base, state, Operation::Aggregate(vec![pair, one]));
        b.terminate(base, ret(result)).unwrap();
        let next = append(
            &mut b,
            recurse,
            int,
            Operation::Binary {
                op: BinaryOp::Sub,
                lhs: n,
                rhs: one,
            },
        );
        let argument = append(
            &mut b,
            recurse,
            state,
            Operation::Aggregate(vec![pair, next]),
        );
        let result = append(
            &mut b,
            recurse,
            state,
            Operation::Call {
                function: fac,
                arguments: vec![argument],
            },
        );
        let previous = append(
            &mut b,
            recurse,
            int,
            Operation::Project {
                aggregate: result,
                field: 1,
            },
        );
        let product = append(
            &mut b,
            recurse,
            int,
            Operation::Binary {
                op: BinaryOp::Mul,
                lhs: n,
                rhs: previous,
            },
        );
        let result = append(
            &mut b,
            recurse,
            state,
            Operation::Aggregate(vec![pair, product]),
        );
        b.terminate(recurse, ret(result)).unwrap();
    }
    let main = function(&mut m, "main", vec![], int);
    {
        let mut b = FunctionBuilder::new(&mut m, main).unwrap();
        let entry = b.block(&[], origin()).unwrap();
        let unit = append(&mut b, entry, unit, Operation::Constant(unit_c));
        let empty = append(&mut b, entry, empty, Operation::Aggregate(vec![]));
        let five = append(&mut b, entry, int, Operation::Constant(five));
        let pair = append(
            &mut b,
            entry,
            tuple,
            Operation::Aggregate(vec![five, unit, empty]),
        );
        let argument = append(&mut b, entry, state, Operation::Aggregate(vec![pair, five]));
        let first = append(
            &mut b,
            entry,
            state,
            Operation::Call {
                function: fac,
                arguments: vec![argument],
            },
        );
        let second = append(
            &mut b,
            entry,
            state,
            Operation::Call {
                function: fac,
                arguments: vec![argument],
            },
        );
        let first = append(
            &mut b,
            entry,
            int,
            Operation::Project {
                aggregate: first,
                field: 1,
            },
        );
        let second = append(
            &mut b,
            entry,
            int,
            Operation::Project {
                aggregate: second,
                field: 1,
            },
        );
        let result = append(
            &mut b,
            entry,
            int,
            Operation::Binary {
                op: BinaryOp::Add,
                lhs: first,
                rhs: second,
            },
        );
        b.terminate(entry, ret(result)).unwrap();
    }
    assert_eq!(run(&m, main), 240);
}

#[test]
fn loads_are_snapshots_and_aggregate_regions_survive_calls() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let unit = m.intern_type(Type::Unit);
    let float = m.intern_type(Type::F32);
    let tuple = m.intern_type(Type::Tuple(vec![int, float]));
    let reference = m.intern_type(Type::Ref {
        pointee: tuple,
        access: Access::ReadWrite,
        space: AddressSpace::CpuLocal,
    });
    let one = m.constant(Constant::I32(1));
    let nine = m.constant(Constant::I32(9));
    let f32_one = m.constant(Constant::F32Bits(1.0f32.to_bits()));
    let helper = function(&mut m, "identity", vec![tuple], tuple);
    {
        let mut b = FunctionBuilder::new(&mut m, helper).unwrap();
        let e = b.block(&[tuple], origin()).unwrap();
        let v = b.parameters(e).unwrap()[0];
        b.terminate(e, ret(v)).unwrap();
    }
    let main = function(&mut m, "main", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, main).unwrap();
    let e = b.block(&[], origin()).unwrap();
    let one = append(&mut b, e, int, Operation::Constant(one));
    let nine = append(&mut b, e, int, Operation::Constant(nine));
    let fl = append(&mut b, e, float, Operation::Constant(f32_one));
    let initial = append(&mut b, e, tuple, Operation::Aggregate(vec![one, fl]));
    let region = b.region(tuple, origin());
    let ptr = append(
        &mut b,
        e,
        reference,
        Operation::LocalAllocInit { region, initial },
    );
    let old = append(&mut b, e, tuple, Operation::Load(ptr));
    let updated = append(&mut b, e, tuple, Operation::Aggregate(vec![nine, fl]));
    append(
        &mut b,
        e,
        unit,
        Operation::Store {
            reference: ptr,
            value: updated,
        },
    );
    let copy = append(
        &mut b,
        e,
        tuple,
        Operation::Call {
            function: helper,
            arguments: vec![old],
        },
    );
    let old = append(
        &mut b,
        e,
        int,
        Operation::Project {
            aggregate: copy,
            field: 0,
        },
    );
    let now = append(&mut b, e, tuple, Operation::Load(ptr));
    let now = append(
        &mut b,
        e,
        int,
        Operation::Project {
            aggregate: now,
            field: 0,
        },
    );
    let fl = append(
        &mut b,
        e,
        float,
        Operation::Project {
            aggregate: copy,
            field: 1,
        },
    );
    let fl = append(&mut b, e, int, Operation::Convert(fl));
    let sum = append(
        &mut b,
        e,
        int,
        Operation::Binary {
            op: BinaryOp::Add,
            lhs: old,
            rhs: now,
        },
    );
    let sum = append(
        &mut b,
        e,
        int,
        Operation::Binary {
            op: BinaryOp::Add,
            lhs: sum,
            rhs: fl,
        },
    );
    b.terminate(
        e,
        Terminator::Return {
            value: sum,
            end_regions: vec![region],
        },
    )
    .unwrap();
    assert_eq!(run(&m, main), 11);
}
