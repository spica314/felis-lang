//! Artifact and allocation contracts migrated from direct legacy Operation tests.
#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use crate::{codegen, core_ir as c};
use std::{fs, os::unix::fs::PermissionsExt, path::PathBuf, process::Command};

struct Executable(PathBuf);
impl Executable {
    fn new(module: &c::Module, entry: c::FunctionId, data: &c::StaticData) -> Self {
        c::verify_owned(module).unwrap();
        let bytes =
            codegen::common_ir::executable_with_data(&c::verify(module).unwrap(), entry, data)
                .unwrap()
                .to_bytes()
                .unwrap();
        let stamp = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let dir = std::env::temp_dir().join(format!(
            "neco-common-artifact-{}-{stamp}",
            std::process::id()
        ));
        fs::create_dir(&dir).unwrap();
        let path = dir.join("program");
        fs::write(&path, bytes).unwrap();
        fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();
        Self(path)
    }
}
impl Drop for Executable {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(self.0.parent().unwrap());
    }
}
pub(super) fn command_output(command: &mut Command) -> std::process::Output {
    for attempt in 0..20 {
        match command.output() {
            Ok(output) => return output,
            Err(error) if error.raw_os_error() == Some(26) && attempt < 19 => {
                std::thread::sleep(std::time::Duration::from_millis(10))
            }
            Err(error) => panic!("run artifact: {error}"),
        }
    }
    unreachable!()
}
fn origin() -> c::Origin {
    c::Origin::generated("legacy operation test migration")
}
fn append(
    builder: &mut c::FunctionBuilder<'_>,
    block: c::BlockId,
    ty: c::TypeId,
    operation: c::Operation,
) -> c::ValueId {
    builder.append(block, ty, operation, origin()).unwrap()
}

#[test]
fn static_write_emits_only_logical_bytes_and_requires_its_artifact() {
    let mut module = c::Module::default();
    let int = module.intern_type(c::Type::I32);
    let fd = module.intern_type(c::Type::StandardDescriptor);
    let bytes = module.intern_type(c::Type::StaticBytes);
    let write = module
        .owned_io_intrinsic(c::IoIntrinsic::StandardWrite, Some(bytes))
        .unwrap();
    let descriptor = module.constant(c::Constant::StandardDescriptor(1));
    let length = module.constant(c::Constant::I32(14));
    let zero = module.constant(c::Constant::I32(0));
    let mut data = c::StaticData::default();
    let artifact = data.insert(b"Hello, world!\n".to_vec()).unwrap();
    let entry = module.function(
        "static-write",
        c::Signature {
            parameters: vec![],
            result: int,
        },
        c::Target::Cpu,
    );
    let mut builder = c::FunctionBuilder::new(&mut module, entry).unwrap();
    let block = builder.block(&[], origin()).unwrap();
    let fd = append(&mut builder, block, fd, c::Operation::Constant(descriptor));
    let bytes = append(
        &mut builder,
        block,
        bytes,
        c::Operation::StaticData(artifact),
    );
    let length = append(&mut builder, block, int, c::Operation::Constant(length));
    append(
        &mut builder,
        block,
        int,
        c::Operation::Intrinsic {
            intrinsic: write,
            arguments: vec![fd, bytes, length],
        },
    );
    let zero = append(&mut builder, block, int, c::Operation::Constant(zero));
    builder
        .terminate(
            block,
            c::Terminator::Return {
                value: zero,
                end_regions: vec![],
            },
        )
        .unwrap();
    assert!(
        codegen::common_ir::executable_with_data(
            &c::verify(&module).unwrap(),
            entry,
            &c::StaticData::default()
        )
        .is_err()
    );
    let executable = Executable::new(&module, entry, &data);
    let result = command_output(&mut Command::new(&executable.0));
    assert!(result.status.success(), "{result:?}");
    assert_eq!(result.stdout, b"Hello, world!\n");
    assert!(result.stderr.is_empty());
}

#[test]
fn dynamic_array_allocation_traps_on_enomem_and_frees_on_success() {
    // The module policy governs owning shells; typed array allocation keeps
    // its independent trap-on-syscall-error contract.
    let mut module = c::Module {
        heap_syscall_failure: c::HeapSyscallFailure::Exit(101),
        ..c::Module::default()
    };
    let int = module.intern_type(c::Type::I32);
    let byte = module.intern_type(c::Type::U8);
    let unit = module.intern_type(c::Type::Unit);
    let array = module.intern_type(c::Type::Resource {
        kind: c::ResourceKind::ArrayVl,
        arguments: vec![byte],
    });
    let new = module
        .owned_array_intrinsic(c::ArrayIntrinsic::New, array, int)
        .unwrap();
    let free = module
        .owned_array_intrinsic(c::ArrayIntrinsic::Free, array, int)
        .unwrap();
    let length = module.constant(c::Constant::I32(16));
    let entry = module.function(
        "dynamic-array",
        c::Signature {
            parameters: vec![],
            result: int,
        },
        c::Target::Cpu,
    );
    let mut builder = c::FunctionBuilder::new(&mut module, entry).unwrap();
    let block = builder.block(&[], origin()).unwrap();
    let length = append(&mut builder, block, int, c::Operation::Constant(length));
    let owner = append(
        &mut builder,
        block,
        array,
        c::Operation::Intrinsic {
            intrinsic: new,
            arguments: vec![length],
        },
    );
    append(
        &mut builder,
        block,
        unit,
        c::Operation::Intrinsic {
            intrinsic: free,
            arguments: vec![owner],
        },
    );
    builder
        .terminate(
            block,
            c::Terminator::Return {
                value: length,
                end_regions: vec![],
            },
        )
        .unwrap();
    let executable = Executable::new(&module, entry, &c::StaticData::default());
    for fail in [0, 1] {
        let result = command_output(
            Command::new("python3")
                .arg(
                    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                        .join("../../tests/testcases/owned-memory/trace.py"),
                )
                .arg(&executable.0)
                .arg(fail.to_string())
                .arg("0"),
        );
        assert!(result.status.success(), "{result:?}");
        let trace = String::from_utf8(result.stdout).unwrap();
        for expected in if fail == 0 {
            [
                "\"exit\": 16",
                "\"allocations\": 1",
                "\"frees\": 1",
                "\"live\": 0",
                "\"attempts\": 1",
            ]
        } else {
            [
                "\"signal\": 4",
                "\"allocations\": 0",
                "\"frees\": 0",
                "\"live\": 0",
                "\"attempts\": 1",
            ]
        } {
            assert!(trace.contains(expected), "{trace}");
        }
    }
}
