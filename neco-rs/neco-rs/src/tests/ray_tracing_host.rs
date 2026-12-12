use std::fs;
use std::path::PathBuf;
use std::process::Command;
use std::time::{SystemTime, UNIX_EPOCH};

use neco_rs_parser::{ParsedPackage, ParsedRoot, parse_root};

use super::codegen_cli::parse_inline_binary_package;
use crate::cli::set_output_executable;
use crate::codegen::EntryAbi;
use crate::compiler_pipeline::lower_package_to_ssa;
use crate::native_linker::emit_linux_x86_64_libc_start_executable;

const SOURCE: &str = include_str!(
    "../../../../projects/ray-tracing-in-one-weekend-using-ptx/ray-tracing-in-one-weekend-using-ptx-bin/src/main.fe"
);

fn project_package() -> ParsedPackage {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../projects/ray-tracing-in-one-weekend-using-ptx");
    let ParsedRoot::Workspace(mut workspace) = parse_root(root).expect("parse ray tracer") else {
        panic!("expected workspace");
    };
    assert_eq!(workspace.packages.len(), 1);
    workspace.packages.remove(0)
}

#[test]
fn ray_tracing_host_lowers_actual_project_and_generates_ptx() {
    let program = lower_package_to_ssa(&project_package()).expect("lower complete ray tracer");
    assert_eq!(program.kernels.len(), 1);
    let ptx = &program.kernels[0].bytes;
    assert!(String::from_utf8_lossy(ptx).contains(".entry render_kernel"));
    let image = super::codegen_cli::source_image(&program, EntryAbi::LibcMain);
    assert!(!image.code.is_empty());
    assert!(
        image
            .external_calls
            .iter()
            .any(|call| call.symbol == "cuLaunchKernel")
    );
}

#[test]
fn ray_tracing_host_rejects_external_io_with_equals() {
    let mut package = project_package();
    let source = SOURCE.replace("<- IO::cu_init", "= IO::cu_init");
    let file = package
        .source_files
        .iter_mut()
        .find(|f| f.path.ends_with("src/main.fe"))
        .unwrap();
    file.replace_source(&source).unwrap();
    let error = lower_package_to_ssa(&package).err().unwrap().to_string();
    assert!(error.contains("IO expression must be bound"), "{error}");
}

#[test]
fn ray_tracing_host_formats_pixels_with_reused_buffer() {
    let imports = SOURCE
        .lines()
        .filter(|line| line.starts_with("#use "))
        .collect::<Vec<_>>()
        .join("\n");
    let helpers = SOURCE
        .split("#fn append_byte")
        .nth(1)
        .unwrap()
        .split("#fn main")
        .next()
        .unwrap();
    let source = format!(
        r#"{imports}
        #fn append_byte{helpers}
        #entrypoint main;
        #fn main : () #with IO {{
            #let stdout : StandardDescriptor <- IO::stdout;
            #let buffer = arrayvl_new u8 16i32;
            #let buffer <- write_pixel stdout buffer 0i32 9i32 10i32;
            #let buffer <- write_pixel stdout buffer 99i32 100i32 255i32;
            #let buffer <- write_pixel stdout buffer 0i32 9i32 10i32;
            array_free buffer;
            ()
        }}
    "#
    );
    let package = parse_inline_binary_package("ray-tracing-host", &source);
    let program = lower_package_to_ssa(&package).expect("lower pixel formatting");
    let root = temp_dir("pixels");
    fs::create_dir_all(&root).unwrap();
    let executable = root.join("pixels");
    fs::write(&executable, super::codegen_cli::source_bytes(&program)).unwrap();
    set_output_executable(&executable).unwrap();
    let output = Command::new(&executable)
        .output()
        .expect("run pixel formatting");
    assert!(output.status.success());
    assert_eq!(output.stdout, b"0 9 10\n99 100 255\n0 9 10\n");
    assert!(output.stderr.is_empty());
    fs::remove_dir_all(root).unwrap();
}

#[test]
fn ray_tracing_host_links_large_static_data_without_cuda() {
    let package = parse_inline_binary_package(
        "ray-tracing-large-data",
        r#"
        #entrypoint main;
        #fn main : () #with IO {
            #let stdout : StandardDescriptor <- IO::stdout;
            #let text = "ok\n";
            #let _ <- IO::sys_write stdout text 3i32;
            ()
        }
    "#,
    );
    let mut program = lower_package_to_ssa(&package).unwrap();
    // Exceed the old 16 MiB fixed rodata/argv capacity.
    program.data.insert(vec![b'x'; 0x1001000]);
    let image = super::codegen_cli::source_image(&program, EntryAbi::LibcMain);
    assert!(!image.requires_argv);
    let root = temp_dir("large-data");
    fs::create_dir_all(&root).unwrap();
    let executable = root.join("large-data");
    fs::write(
        &executable,
        emit_linux_x86_64_libc_start_executable(&image, &[]).unwrap(),
    )
    .unwrap();
    crate::cli::set_output_executable(&executable).unwrap();
    let output = (0..20)
        .find_map(|attempt| match Command::new(&executable).output() {
            Ok(output) => Some(output),
            Err(error) if error.raw_os_error() == Some(26) && attempt < 19 => {
                std::thread::sleep(std::time::Duration::from_millis(10));
                None
            }
            Err(error) => panic!("run large rodata executable: {error}"),
        })
        .unwrap();
    assert!(output.status.success());
    assert_eq!(output.stdout, b"ok\n");
    assert!(output.stderr.is_empty());
    fs::remove_dir_all(root).unwrap();
}

fn temp_dir(label: &str) -> PathBuf {
    let unique = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    std::env::temp_dir().join(format!("neco-ray-host-{label}-{unique}"))
}
