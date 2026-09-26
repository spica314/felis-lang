use super::codegen_cli::{parse_inline_binary_package, run_lowered_program};
use crate::{ir::LoweredProgram, lowering::lower_package_to_program};
fn compile(decls: &str, body: &str) -> crate::Result<LoweredProgram> {
    lower_package_to_program(&parse_inline_binary_package(
        "owned-memory",
        &format!("{decls} #entrypoint main; #fn main : () #with IO {{ {body} () }}"),
    ))
}
fn run(decls: &str, body: &str, expected: i32) {
    let p = compile(decls, body).unwrap();
    assert_eq!(run_lowered_program(&p, "owned-memory"), expected);
}

#[test]
fn owned_io_write_returns_owner_and_error() {
    run(
        "",
        r#"
        #let fd <- IO::stdout;
        #let _ <- IO::sys_close fd;
        #let a = arrayvl_new u8 1i32;
        #let a = array_set a 0i32 42u8;
        #let (a, result) <- IO::sys_write fd a 1i32;
        #let (a, byte) = array_get a 0i32;
        array_free a;
        #let _ <- IO::sys_exit (#if i32_eq result (i32_sub 0i32 9i32) { i32_from_u8 byte } #else { 1i32 });
    "#,
        42,
    );
}

#[test]
fn owned_io_arg_is_owned_copy() {
    run(
        "",
        r#"
        #let s <- IO::arg 0i32;
        #let (s, n) = std_core::string::string_len s;
        #let s = std_core::string::string_set_u8 s 0i32 42u8;
        #let (s, byte) = std_core::string::string_get_u8 s 0i32;
        std_core::string::string_free s;
        #let _ <- IO::sys_exit (i32_from_u8 byte);
    "#,
        42,
    );
}
#[test]
fn owned_io_open_read_eof_and_close() {
    run(
        "",
        r#"
        #let s = std_core::string::string_from_static "/dev/null";
        #let path = std_core::path::pathbuf_new 0i32;
        #let (path, s) = std_core::path::pathbuf_push path s;
        std_core::string::string_free s;
        #let (path, fd) <- IO::sys_open path 0i32 0i32;
        std_core::path::pathbuf_free path;
        #let a = arrayvl_new u8 8i32;
        #let (a, n) <- IO::sys_read fd a 8i32;
        array_free a;
        #let _ <- IO::sys_close fd;
        #let _ <- IO::sys_exit (i32_add n 42i32);
    "#,
        42,
    );
}

fn owned_cuda_program() -> LoweredProgram {
    compile(
        r#"
        #type DeviceBox : Type[0] { device_box : ArrayVLPTX i32 -> i32 -> DeviceBox, }
        #fn unwrap_device : (box : DeviceBox) -> (ArrayVLPTX i32, i32) {
            #match box { DeviceBox::device_box owner number => (owner, number), }
        }
        #fn helper : (view : DeviceView i32) -> DeviceView i32 #with PTX {
            #let (view, x) <- device_get view tid_x;
            #let view <- device_set view tid_x (i32_add x 1i32);
            view
        }
        #fn kernel : (view : DeviceView i32) -> DeviceView i32 #with PTX {
            #let view = #loop (v : DeviceView i32 = view) (i : i32 = 0i32) {
                #if i32_gte i 2i32 { #break v; };
                #let v <- helper v;
                #continue v (i32_add i 1i32);
            };
            #if i32_eq tid_x 0i32 { helper view } #else { view }
        }
        #compile_ptx kernel #to ptx;
    "#,
        r#"
        #let init <- IO::cu_init 0i32;
        #let (status, device) <- IO::cu_device_get 0i32;
        #let (status, ctx) <- IO::cu_ctx_create_v2 0i32 device;
        #let status <- IO::cu_ctx_synchronize;
        #let (status, module) <- IO::cu_module_load_data ptx;
        #let (status, function) <- IO::cu_module_get_function module "kernel";
        #let host = arrayvl_new i32 4i32;
        #let host = array_set host 0i32 39i32;
        #let (status, gpu) <- IO::arrayvlptx_new i32 4i32;
        #let boxed = DeviceBox::device_box gpu 17i32;
        #let (gpu, number) = unwrap_device boxed;
        #let (host, gpu, status) <- IO::arrayvl_to_ptx host gpu 4i32;
        #let (gpu, status) <- IO::cu_launch_kernel function gpu 1i32 1i32 1i32 4i32 1i32 1i32;
        #let (gpu, host, status) <- IO::arrayvl_from_ptx gpu host 4i32;
        #let _ <- IO::device_free gpu;
        #let (host, value) = array_get host 0i32;
        array_free host;
        #let _ <- IO::sys_exit value;
    "#,
    )
    .unwrap()
}
#[test]
fn owned_io_cuda_ptx_generation() {
    let p = owned_cuda_program();
    let ptx = String::from_utf8_lossy(&p.data[p.compiled_ptx[0].data_index]);
    assert!(ptx.contains(".visible .entry kernel"));
    assert!(ptx.contains("st.global.u32"));
    assert!(ptx.contains("ld.global.u32"));
    assert!(p.operations.iter().any(|op| matches!(
        op,
        crate::ir::Operation::OwnedCudaCall {
            symbol: "cuCtxSynchronize",
            ..
        }
    )));
}
#[test]
#[ignore = "requires CUDA driver and native linker"]
fn owned_io_cuda_roundtrip() {
    let program = owned_cuda_program();
    let image = crate::codegen::build_linux_x86_64_program_image(
        &program,
        crate::codegen::EntryAbi::LibcMain,
    );
    let dir = std::env::temp_dir().join(format!("felis-owned-cuda-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let output = dir.join("roundtrip");
    crate::linker::link_linux_x86_64_libc_start_executable(&image, &["cuda".into()], &output)
        .unwrap();
    let run = std::process::Command::new(&output).output().unwrap();
    assert_eq!(run.status.code(), Some(42), "{run:?}");
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn owned_io_open_and_read_failures_return_owners() {
    run(
        "",
        r#"
        #let text = std_core::string::string_from_static "/no/such/felis-owned-io-file";
        #let path = std_core::path::pathbuf_new 0i32;
        #let (path, text) = std_core::path::pathbuf_push path text;
        std_core::string::string_free text;
        #let (path, fd) <- IO::sys_open path 0i32 0i32;
        std_core::path::pathbuf_free path;
        #let code = file_descriptor_code fd;
        #let a = array_new u8 3i32;
        #let a = array_set a 0i32 42u8;
        #let (a, count) <- IO::sys_read fd a 3i32;
        #let (a, byte) = array_get a 0i32;
        array_free a;
        #let result = #if i32_lt code 0i32 { #if i32_eq count (i32_sub 0i32 9i32) { i32_from_u8 byte } #else { 2i32 } } #else { 1i32 };
        #let _ <- IO::sys_exit result;
    "#,
        42,
    );
}

#[test]
fn owned_io_rejects_reuse_effects_and_device_escape() {
    for (decls, body) in [
        (
            "",
            "#let fd <- IO::stdout; #let a = arrayvl_new u8 1i32; #let (b,n) <- IO::sys_write fd a 1i32; array_free a; array_free b;",
        ),
        (
            "",
            "#let fd <- IO::stdin; #let a = arrayvl_new u8 1i32; #let (_,n) <- IO::sys_read fd a 1i32;",
        ),
        (
            "",
            "#let (s,a) <- IO::arrayvlptx_new i32 1i32; #let _ <- IO::device_free a; #let _ <- IO::device_free a;",
        ),
        (
            "",
            "#let a = arrayvl_new i32 1i32; #let (s,d) <- IO::arrayvlptx_new i32 1i32; #let (a,d,s) <- IO::arrayvl_to_ptx a d 1i32; #let _ <- IO::device_free d; array_free a; #let _ <- IO::device_free d;",
        ),
        ("#fn bad : (v : DeviceView i32) -> DeviceView i32 { v }", ""),
        (
            "#fn bad : (v : DeviceView i32) -> DeviceView i32 #with PTX { #let v2 <- device_set v 0i32 1i32; v }",
            "",
        ),
        (
            "#fn bad : (v : DeviceView i32) -> (DeviceView i32, DeviceView i32) #with PTX { (v,v) }",
            "",
        ),
        (
            "#fn bad : (v : DeviceView i32) -> () #with PTX { #let _ <- IO::device_free v; () }",
            "",
        ),
        (
            "#fn bad : (i : i32) -> String { #let s <- IO::arg i; s }",
            "",
        ),
        (
            "",
            "#let s = IO::arg 0i32; std_core::string::string_free s;",
        ),
    ] {
        assert!(compile(decls, body).is_err(), "accepted {decls} {body}");
    }
}

fn io_output(program: &LoweredProgram, input: &[u8]) -> std::process::Output {
    use std::io::Write;
    let dir = std::env::temp_dir().join(format!(
        "felis-owned-io-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir_all(&dir).unwrap();
    let exe = dir.join("io");
    std::fs::write(
        &exe,
        crate::codegen::build_linux_x86_64_program_executable(program)
            .to_bytes()
            .unwrap(),
    )
    .unwrap();
    crate::cli::set_output_executable(&exe).unwrap();
    let mut child = std::process::Command::new(&exe)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    child.stdin.take().unwrap().write_all(input).unwrap();
    let result = child.wait_with_output().unwrap();
    std::fs::remove_dir_all(dir).unwrap();
    result
}
#[test]
fn owned_io_short_read_eof_and_static_write() {
    let p = compile(
        "",
        r#"
        #let input <- IO::stdin;
        #let output <- IO::stdout;
        #let a = arrayvl_new u8 8i32;
        #let (a, n) <- IO::sys_read input a 8i32;
        #let (a, written) <- IO::sys_write output a n;
        #let (a, eof) <- IO::sys_read input a 8i32;
        array_free a;
        #let static_count <- IO::sys_write output "!" 1i32;
        #let _ <- IO::sys_exit (i32_add written (i32_add eof static_count));
    "#,
    )
    .unwrap();
    let output = io_output(&p, b"abc");
    assert_eq!(output.stdout, b"abc!");
    assert_eq!(output.status.code(), Some(4));
}
#[test]
fn owned_io_panic_static_and_owned_string() {
    for message in [
        "\"failure\"",
        "std_core::string::string_from_static \"failure\"",
    ] {
        let p = compile(
            "",
            &format!("#let message = {message}; #let _ <- IO::panic message;"),
        )
        .unwrap();
        let output = io_output(&p, b"");
        assert_eq!(output.status.code(), Some(101));
        assert_eq!(output.stderr, b"failure");
    }
}

fn run_owned_cuda(program: LoweredProgram, expected: i32) {
    let image = crate::codegen::build_linux_x86_64_program_image(
        &program,
        crate::codegen::EntryAbi::LibcMain,
    );
    let dir = std::env::temp_dir().join(format!(
        "felis-owned-cuda-extra-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir_all(&dir).unwrap();
    let output = dir.join("test");
    crate::linker::link_linux_x86_64_libc_start_executable(&image, &["cuda".into()], &output)
        .unwrap();
    let run = std::process::Command::new(&output).output().unwrap();
    assert_eq!(run.status.code(), Some(expected), "{run:?}");
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[ignore = "requires CUDA driver and native linker"]
fn owned_io_cuda_all_elements_and_repeated_launch() {
    for (ty, literal, converted) in [
        ("i32", "42i32", "value"),
        ("i64", "42i64", "i32_from_i64 value"),
        ("u8", "42u8", "i32_from_u8 value"),
        ("f32", "42.0f32", "i32_from_f32 value"),
    ] {
        let decls = format!(
            r#"
            #fn kernel : (v : DeviceView {ty}) -> DeviceView {ty} #with PTX {{
                #let v <- device_set v tid_x {literal};
                #let (v,x) <- device_get v tid_x;
                #let v <- device_set v tid_x x;
                v
            }}
            #compile_ptx kernel #to ptx;
        "#
        );
        let body = format!(
            r#"
            #let s <- IO::cu_init 0i32;
            #let (s,d) <- IO::cu_device_get 0i32;
            #let (s,c) <- IO::cu_ctx_create_v2 0i32 d;
            #let (s,m) <- IO::cu_module_load_data ptx;
            #let (s,k) <- IO::cu_module_get_function m "kernel";
            #let a = arrayvl_new {ty} 4i32;
            #let (s,g) <- IO::arrayvlptx_new {ty} 4i32;
            #let (a,g,s) <- IO::arrayvl_to_ptx a g 4i32;
            #let (g,s) <- IO::cu_launch_kernel k g 1i32 1i32 1i32 4i32 1i32 1i32;
            #let (g,a,s) <- IO::arrayvl_from_ptx g a 4i32;
            #let (a,g,s) <- IO::arrayvl_to_ptx a g 4i32;
            #let (g,s) <- IO::cu_launch_kernel k g 1i32 1i32 1i32 4i32 1i32 1i32;
            #let (g,a,s) <- IO::arrayvl_from_ptx g a 4i32;
            #let _ <- IO::device_free g;
            #let (a,value) = array_get a 3i32;
            array_free a;
            #let _ <- IO::sys_exit ({converted});
        "#
        );
        run_owned_cuda(compile(&decls, &body).unwrap(), 42);
    }
}

#[test]
#[ignore = "requires CUDA driver and native linker"]
fn owned_io_cuda_failure_outputs_are_invalid() {
    run_owned_cuda(compile("", r#"
        #let s <- IO::cu_init 0i32;
        #let (bad, device) <- IO::cu_device_get 2147483647i32;
        #let valid_device_error = bool_and (i32_gt bad 0i32) (i32_eq device (i32_sub 0i32 1i32));
        #let (s,d) <- IO::cu_device_get 0i32;
        #let (s,c) <- IO::cu_ctx_create_v2 0i32 d;
        #let (bad,module) <- IO::cu_module_load_data "invalid PTX";
        #let valid_module_error = bool_and (i32_gt bad 0i32) (i64_eq module 0i64);
        #let (bad,g) <- IO::arrayvlptx_new i32 0i32;
        #let _ <- IO::device_free g;
        #let result = #if bool_and valid_device_error (bool_and valid_module_error (i32_gt bad 0i32)) { 42i32 } #else { 1i32 };
        #let _ <- IO::sys_exit result;
    "#).unwrap(), 42);
}

#[test]
fn owned_io_length_is_checked_before_syscall() {
    use std::os::unix::process::ExitStatusExt;
    for len in ["2i32", "(i32_sub 0i32 1i32)"] {
        let p = compile(
            "",
            &format!(
                r#"
            #let fd <- IO::stdout;
            #let a = arrayvl_new u8 1i32;
            #let (a,n) <- IO::sys_write fd a {len};
            array_free a;
        "#
            ),
        )
        .unwrap();
        let output = io_output(&p, b"");
        assert_eq!(output.status.signal(), Some(4));
        assert!(output.stdout.is_empty());
    }
}

#[test]
fn owned_io_descriptor_tuple_and_adt_are_copyable() {
    run(
        r#"
        #type Descriptor : Type[0] { wrap : FileDescriptor -> Descriptor, }
        #fn duplicate : (fd : FileDescriptor) -> (FileDescriptor, FileDescriptor) { (fd, fd) }
    "#,
        r#"
        #let fd <- IO::stdout;
        #let (a,b) = duplicate fd;
        #let boxed = Descriptor::wrap a;
        #let result = #match boxed { Descriptor::wrap fd => file_descriptor_code fd, };
        #let result2 = #match boxed { Descriptor::wrap fd => file_descriptor_code fd, };
        #let _ <- IO::sys_exit (i32_add 40i32 (i32_add result result2));
    "#,
        42,
    );
}

#[test]
fn owned_io_builtin_alias_cannot_hide_effect_in_unused_function() {
    let source = r#"
        #bind_builtin "IO::arg" #as custom_arg;
        #fn unused : (i : i32) -> String #with IO {
            #let s = custom_arg i;
            s
        }
    "#;
    assert!(
        compile(source, "")
            .unwrap_err()
            .to_string()
            .contains("IO expression must be bound")
    );
}

#[test]
fn owned_io_gpt_prefix_reader_preserves_supported_scope() {
    let source = include_str!("../../../../projects/gpt-2/gpt-2-bin/src/main.fe");
    let dir = std::env::temp_dir().join(format!("felis-owned-gpt-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let input = dir.join("model.safetensors");
    let source = source.replace(
        "projects/gpt-2/.local/model.safetensors",
        input.to_str().unwrap(),
    );
    let p = lower_package_to_program(&parse_inline_binary_package("owned-gpt", &source)).unwrap();
    std::fs::write(&input, 14283u64.to_le_bytes()).unwrap();
    assert_eq!(io_output(&p, b"").status.code(), Some(0));
    std::fs::write(&input, 14283u32.to_le_bytes()).unwrap();
    assert_eq!(io_output(&p, b"").status.code(), Some(1));
    std::fs::remove_file(&input).unwrap();
    assert_eq!(io_output(&p, b"").status.code(), Some(1));
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn owned_io_short_write_returns_count_and_live_owner() {
    let program = compile("", r#"
        #let fd <- IO::stdout;
        #let a = arrayvl_new u8 1048576i32;
        #let a = array_set a 0i32 42u8;
        #let (a,count) <- IO::sys_write fd a 1048576i32;
        #let (a,byte) = array_get a 0i32;
        array_free a;
        #let result = #if bool_and (i32_gt count 0i32) (i32_lt count 1048576i32) { i32_from_u8 byte } #else { 1i32 };
        #let _ <- IO::sys_exit result;
    "#).unwrap();
    let dir = std::env::temp_dir().join(format!("felis-owned-short-write-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let exe = dir.join("write");
    std::fs::write(
        &exe,
        crate::codegen::build_linux_x86_64_program_executable(&program)
            .to_bytes()
            .unwrap(),
    )
    .unwrap();
    crate::cli::set_output_executable(&exe).unwrap();
    // With no reader until the child exits, a nonblocking pipe forces a short write.
    let result = std::process::Command::new("python3")
        .args([
            "-c",
            r#"
import os, subprocess, sys
r,w = os.pipe()
os.set_blocking(w, False)
p = subprocess.run([sys.argv[1]], stdout=w)
os.close(w)
data = os.read(r, 1048576)
os.close(r)
assert p.returncode == 42, p.returncode
assert 0 < len(data) < 1048576 and data[0] == 42, len(data)
"#,
        ])
        .arg(&exe)
        .output()
        .unwrap();
    assert!(result.status.success(), "{result:?}");
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_io_failure_and_argv_release_all_cpu_allocations() {
    let program = compile(
        "",
        r#"
        #let text <- IO::arg 0i32;
        std_core::string::string_free text;
        #let text = std_core::string::string_from_static "/no/such/felis-owned-io-file";
        #let path = std_core::path::pathbuf_new 0i32;
        #let (path, text) = std_core::path::pathbuf_push path text;
        std_core::string::string_free text;
        #let (path, fd) <- IO::sys_open path 0i32 0i32;
        std_core::path::pathbuf_free path;
        #let a = arrayvl_new u8 4i32;
        #let (a, n) <- IO::sys_read fd a 4i32;
        #let (a, n) <- IO::sys_write fd a 4i32;
        array_free a;
        #let _ <- IO::sys_exit 0i32;
    "#,
    )
    .unwrap();
    let result = super::owned_memory::traced_program(program, 0);
    assert!(result.contains("\"live\": 0"), "{result}");
    assert!(result.contains("\"exit\": 0"), "{result}");
}

#[test]
fn owned_io_local_binding_shadows_ptx_names_without_losing_ownership() {
    let p = compile(
        r#"
        #fn kernel : (v : DeviceView i32) -> DeviceView i32 #with PTX {
            #let tid_x = v;
            #let tid_x <- device_set tid_x 0i32 42i32;
            tid_x
        }
        #compile_ptx kernel #to ptx;
    "#,
        "#let ptx = arrayvl_new u8 0i32; array_free ptx;",
    )
    .unwrap();
    let text = String::from_utf8_lossy(&p.data[p.compiled_ptx[0].data_index]);
    assert!(text.contains("st.global.u32"));
    assert!(!text.contains("%tid.x"));
}
