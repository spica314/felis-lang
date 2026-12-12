use super::*;

fn leak_array_fixture(mode: &str, index: i64) -> (Module, FunctionId) {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let wide = m.intern_type(Type::I64);
    let unit = m.intern_type(Type::Unit);
    let empty = m.intern_type(Type::Struct {
        name: "pkg::Empty".into(),
        fields: vec![],
    });
    let payload = m.intern_type(Type::Struct {
        name: "pkg::Payload".into(),
        fields: vec![int, empty],
    });
    let handle = m.intern_type(Type::LeakBox { payload });
    let array = m.intern_type(Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments: vec![handle],
    });
    let pair = m.intern_type(Type::Tuple(vec![array, handle]));
    let clone_pair = m.intern_type(Type::Tuple(vec![array, array]));
    let make = m.leak_box_intrinsic(LeakBoxIntrinsic::New, handle).unwrap();
    let read = m
        .leak_box_intrinsic(LeakBoxIntrinsic::Read, handle)
        .unwrap();
    let new = m
        .owned_array_intrinsic(ArrayIntrinsic::New, array, wide)
        .unwrap();
    let set = m
        .owned_array_intrinsic(ArrayIntrinsic::Set, array, wide)
        .unwrap();
    let get = m
        .owned_array_intrinsic(ArrayIntrinsic::Get, array, wide)
        .unwrap();
    let check = m
        .owned_array_intrinsic(ArrayIntrinsic::PrefixCheck, array, wide)
        .unwrap();
    let clone = m
        .owned_array_intrinsic(ArrayIntrinsic::Clone, array, wide)
        .unwrap();
    let resize = m
        .owned_array_intrinsic(ArrayIntrinsic::Resize, array, wide)
        .unwrap();
    let free = m
        .owned_array_intrinsic(ArrayIntrinsic::Free, array, wide)
        .unwrap();
    let zero = m.constant(Constant::I32(0));
    let two = m.constant(Constant::I32(2));
    let three = m.constant(Constant::I32(3));
    let one = m.constant(Constant::I64(1));
    let index = m.constant(Constant::I64(index));
    let val = m.constant(Constant::I32(42));
    let relay = function(&mut m, "typed handle call", vec![handle], handle);
    let mut b = FunctionBuilder::new(&mut m, relay).unwrap();
    let e = b.block(&[handle], origin()).unwrap();
    let p = b.parameters(e).unwrap();
    b.terminate(e, ret(p[0])).unwrap();
    let f = function(&mut m, "leak array", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let e = b.block(&[], origin()).unwrap();
    let zero = append(&mut b, e, int, Operation::Constant(zero));
    let two = append(&mut b, e, int, Operation::Constant(two));
    let three = append(&mut b, e, int, Operation::Constant(three));
    let one = append(&mut b, e, wide, Operation::Constant(one));
    let index = append(&mut b, e, wide, Operation::Constant(index));
    let v = append(&mut b, e, int, Operation::Constant(val));
    let empty = append(&mut b, e, empty, Operation::Aggregate(vec![]));
    let p = append(&mut b, e, payload, Operation::Aggregate(vec![v, empty]));
    let h = intrinsic(&mut b, e, handle, make, vec![p]);
    let h = append(
        &mut b,
        e,
        handle,
        Operation::Call {
            function: relay,
            arguments: vec![h],
        },
    );
    let a = intrinsic(&mut b, e, array, new, vec![two]);
    // An empty prefix is valid even when every slot is still zero.
    let a = intrinsic(&mut b, e, array, check, vec![a, zero]);
    let a = if mode == "empty" {
        a
    } else {
        intrinsic(&mut b, e, array, set, vec![a, one, h])
    };
    let a = if mode == "prefix" {
        intrinsic(&mut b, e, array, check, vec![a, two])
    } else if mode == "prefix_range" {
        intrinsic(&mut b, e, array, check, vec![a, three])
    } else {
        a
    };
    let p = intrinsic(&mut b, e, clone_pair, clone, vec![a]);
    let p = split(&mut b, e, p, &[array, array]);
    intrinsic(&mut b, e, unit, free, vec![p[0]]);
    let a = intrinsic(&mut b, e, array, resize, vec![p[1], three]);
    let p = intrinsic(&mut b, e, pair, get, vec![a, index]);
    let p = split(&mut b, e, p, &[array, handle]);
    intrinsic(&mut b, e, unit, free, vec![p[0]]);
    // Descriptor release, clone and resize never destroy a leaked payload.
    let p = intrinsic(&mut b, e, payload, read, vec![p[1]]);
    let v = append(
        &mut b,
        e,
        int,
        Operation::Project {
            aggregate: p,
            field: 0,
        },
    );
    b.terminate(e, ret(v)).unwrap();
    verify_owned(&m).unwrap();
    (m, f)
}

#[test]
fn leak_box_nominal_payload_survives_calls_and_array_release() {
    let (m, f) = leak_array_fixture("normal", 1);
    assert_eq!(run(&m, f), 42);
}

#[test]
fn leak_box_arrays_trap_on_empty_prefix_and_full_width_indices() {
    use std::os::unix::process::ExitStatusExt;
    for (mode, index) in [
        ("empty", 1),
        ("prefix", 1),
        ("prefix_range", 1),
        ("normal", -1),
        ("normal", 3),
        ("normal", 1i64 << 32),
        // Newly grown suffix slots are zero and must trap on get.
        ("normal", 2),
    ] {
        let (m, f) = leak_array_fixture(mode, index);
        assert_eq!(run_status(&m, f).signal(), Some(4), "{mode}, index {index}");
    }
}

#[test]
fn empty_leak_box_payload_and_local_copy_handle() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let empty = m.intern_type(Type::Struct {
        name: "Empty".into(),
        fields: vec![],
    });
    let handle = m.intern_type(Type::LeakBox { payload: empty });
    let reference = m.intern_type(Type::Ref {
        pointee: handle,
        access: Access::ReadWrite,
        space: AddressSpace::CpuLocal,
    });
    let new = m.leak_box_intrinsic(LeakBoxIntrinsic::New, handle).unwrap();
    let read = m
        .leak_box_intrinsic(LeakBoxIntrinsic::Read, handle)
        .unwrap();
    let ok = m.constant(Constant::I32(17));
    let f = function(&mut m, "empty leak and local", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let e = b.block(&[], origin()).unwrap();
    let region = b.region(handle, origin());
    let v = append(&mut b, e, empty, Operation::Aggregate(vec![]));
    let h = intrinsic(&mut b, e, handle, new, vec![v]);
    let p = append(
        &mut b,
        e,
        reference,
        Operation::LocalAllocInit { region, initial: h },
    );
    let h = append(&mut b, e, handle, Operation::Load(p));
    intrinsic(&mut b, e, empty, read, vec![h]);
    intrinsic(&mut b, e, empty, read, vec![h]);
    let v = append(&mut b, e, int, Operation::Constant(ok));
    b.terminate(
        e,
        Terminator::Return {
            value: v,
            end_regions: vec![region],
        },
    )
    .unwrap();
    verify_owned(&m).unwrap();
    assert_eq!(run(&m, f), 17);
}
