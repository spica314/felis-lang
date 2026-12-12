#[path = "common_ir_cpu/arrays.rs"]
mod arrays;
#[path = "common_ir_cpu/calls_and_memory.rs"]
mod calls_and_memory;
#[path = "common_ir_cpu/control_flow.rs"]
mod control_flow;
#[path = "common_ir_cpu/leak_box.rs"]
mod leak_box;
#[path = "common_ir_cpu/nominal_adt.rs"]
mod nominal_adt;
#[path = "common_ir_cpu/numeric.rs"]
mod numeric;
#[path = "common_ir_cpu/rc.rs"]
mod rc;
#[path = "common_ir_cpu/rc_payloads.rs"]
mod rc_payloads;
#[path = "common_ir_cpu/recursive_rc.rs"]
mod recursive_rc;

use neco_rs::{compile_core_ir_to_elf, core_ir::*};
use std::{
    fs,
    process::Command,
    sync::{
        Mutex,
        atomic::{AtomicUsize, Ordering},
    },
};

// A fork in another test can briefly inherit an open ELF writer before exec
// closes it. Serialize file creation and child launch to avoid ETXTBSY.
static ELF_EXECUTION: Mutex<()> = Mutex::new(());

fn origin() -> Origin {
    Origin::generated("CPU backend test")
}
fn append(b: &mut FunctionBuilder<'_>, block: BlockId, ty: TypeId, op: Operation) -> ValueId {
    b.append(block, ty, op, origin()).unwrap()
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
fn function(m: &mut Module, name: &str, parameters: Vec<TypeId>, result: TypeId) -> FunctionId {
    m.function(name, Signature { parameters, result }, Target::Cpu)
}
fn run_status(m: &Module, entry: FunctionId) -> std::process::ExitStatus {
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    let bytes = compile_core_ir_to_elf(&verify(m).unwrap(), entry).unwrap();
    // Repeated emission must be deterministic, independently of HashMap iteration.
    assert_eq!(
        bytes,
        compile_core_ir_to_elf(&verify(m).unwrap(), entry).unwrap()
    );
    let _execution = ELF_EXECUTION.lock().unwrap();
    let dir = std::env::temp_dir().join(format!(
        "neco-core-cpu-{}-{}",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::Relaxed)
    ));
    fs::create_dir(&dir).unwrap();
    let path = dir.join("program");
    fs::write(&path, bytes).unwrap();
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();
    }
    let mut command = if let Some(qemu) = std::env::var_os("NECO_RS_TEST_QEMU") {
        let mut command = Command::new(qemu);
        command.arg(&path);
        command
    } else {
        assert!(
            std::env::consts::OS == "linux" && std::env::consts::ARCH == "x86_64",
            "set NECO_RS_TEST_QEMU on this host"
        );
        Command::new(&path)
    };
    let status = command.status().unwrap();
    fs::remove_file(path).unwrap();
    fs::remove_dir(dir).unwrap();
    status
}
fn run(m: &Module, entry: FunctionId) -> i32 {
    run_status(m, entry)
        .code()
        .expect("generated ELF terminated by signal")
}

fn intrinsic(
    b: &mut FunctionBuilder<'_>,
    block: BlockId,
    ty: TypeId,
    id: IntrinsicId,
    arguments: Vec<ValueId>,
) -> ValueId {
    append(
        b,
        block,
        ty,
        Operation::Intrinsic {
            intrinsic: id,
            arguments,
        },
    )
}
fn split(
    b: &mut FunctionBuilder<'_>,
    block: BlockId,
    value: ValueId,
    types: &[TypeId],
) -> Vec<ValueId> {
    types
        .iter()
        .enumerate()
        .map(|(field, ty)| {
            append(
                b,
                block,
                *ty,
                Operation::Project {
                    aggregate: value,
                    field,
                },
            )
        })
        .collect()
}

#[test]
fn unsupported_entry_targets_resources_and_intrinsics_are_errors() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let zero = m.constant(Constant::I32(0));
    let f = function(&mut m, "main", vec![], int);
    {
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let e = b.block(&[], origin()).unwrap();
        let v = append(&mut b, e, int, Operation::Constant(zero));
        b.terminate(e, ret(v)).unwrap();
    }
    let error = |m: &Module, id| {
        compile_core_ir_to_elf(&verify(m).unwrap(), id)
            .unwrap_err()
            .to_string()
    };
    assert!(error(&m, FunctionId(999)).contains("unknown entry"));
    let param = function(&mut m, "parameter", vec![int], int);
    {
        let mut b = FunctionBuilder::new(&mut m, param).unwrap();
        let e = b.block(&[int], origin()).unwrap();
        let v = b.parameters(e).unwrap()[0];
        b.terminate(e, ret(v)).unwrap();
    }
    assert!(error(&m, param).contains("entry must"));
    let mut ptx = m.clone();
    ptx.functions[param.0].target = Target::Ptx;
    assert!(error(&ptx, f).contains("PTX functions"));
    let resource = m.intern_type(Type::Resource {
        kind: ResourceKind::PathBuf,
        arguments: vec![],
    });
    let mut resources = m.clone();
    let identity = function(&mut resources, "resource", vec![resource], resource);
    {
        let mut b = FunctionBuilder::new(&mut resources, identity).unwrap();
        let e = b.block(&[resource], origin()).unwrap();
        let v = b.parameters(e).unwrap()[0];
        b.terminate(e, ret(v)).unwrap();
    }
    assert!(error(&resources, f).contains("unsupported type"));
    let intrinsic = m.intrinsic(Intrinsic {
        namespace: Namespace::LinuxIo,
        name: "unconnected".into(),
        signature: Signature {
            parameters: vec![],
            result: int,
        },
        targets: vec![Target::Cpu],
        effects: Effects::UNKNOWN_CALL,
        constraints: vec![],
    });
    m.functions[f.0].blocks[0].instructions[0].operation = Operation::Intrinsic {
        intrinsic,
        arguments: vec![],
    };
    assert!(error(&m, f).contains("intrinsics are not connected"));
    m.intrinsics[intrinsic.0].effects.non_returning = true;
    m.functions[f.0].blocks[0].instructions.clear();
    m.functions[f.0].blocks[0].terminator = Some(Terminator::NonReturning {
        intrinsic,
        arguments: vec![],
        end_regions: vec![],
    });
    assert!(error(&m, f).contains("non-returning intrinsics"));
}
