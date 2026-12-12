use super::codegen_cli::{parse_inline_binary_package, run_source_module};
use crate::{compiler_pipeline::lower_package_to_ssa, lowering::source_ssa::SourceModule};

const DESCRIPTOR_HELPERS: &str = r#"
#use std_core::io::FileDescriptor;
#use std_core::result::Result;
#fn descriptor_socket : (unit : ()) -> FileDescriptor #with IO {
    #let result <- IO::socket_tcp4 ();
    #match result { Result::ok _ _ fresh => fresh, Result::err _ _ code => { #let _ <- IO::sys_exit 101i32; }, }
}
#fn descriptor_open : (path : std_core::path::PathBuf) -> (flags : i32) -> (mode : i32) -> (std_core::path::PathBuf, FileDescriptor) #with IO {
    #let (path, result) <- IO::sys_open path flags mode;
    #match result { Result::ok _ _ fd => (path, fd), Result::err _ _ code => { std_core::path::pathbuf_free path; #let _ <- IO::sys_exit 101i32; }, }
}
"#;

fn compile(decls: &str, body: &str) -> crate::Result<SourceModule> {
    lower_package_to_ssa(&parse_inline_binary_package(
        "owned-memory",
        &format!(
            "{DESCRIPTOR_HELPERS} {decls} #entrypoint main; #fn main : () #with IO {{ {body} () }}"
        ),
    ))
}
fn run(decls: &str, body: &str, expected: i32) {
    let p = compile(decls, body).unwrap();
    assert_eq!(run_source_module(&p, "owned-memory"), expected);
}

#[test]
fn owned_io_write_returns_owner_and_error() {
    run(
        "",
        r#"
        #let fd <- IO::stdin;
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
        #let (path, fd) <- descriptor_open path 0i32 0i32;
        std_core::path::pathbuf_free path;
        #let a = arrayvl_new u8 8i32;
        #let (fd, a, n) <- IO::sys_read fd a 8i32;
        array_free a;
        #let _ <- IO::sys_close fd;
        #let _ <- IO::sys_exit (i32_add n 42i32);
    "#,
        42,
    );
}

fn owned_cuda_program() -> SourceModule {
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
    let ptx = String::from_utf8_lossy(&p.kernels[0].bytes);
    assert!(ptx.contains(".visible .entry kernel"));
    assert!(ptx.contains("st.global.u32"));
    assert!(ptx.contains("ld.global.u32"));
    let image = super::codegen_cli::source_image(&p, crate::codegen::EntryAbi::LibcMain);
    assert!(
        image
            .external_calls
            .iter()
            .any(|call| call.symbol == "cuCtxSynchronize")
    );
}
#[test]
#[ignore = "requires a working CUDA device and driver"]
fn owned_io_cuda_roundtrip() {
    let program = owned_cuda_program();
    let image = super::codegen_cli::source_image(&program, crate::codegen::EntryAbi::LibcMain);
    let dir = std::env::temp_dir().join(format!("felis-owned-cuda-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let output = dir.join("roundtrip");
    std::fs::write(
        &output,
        crate::native_linker::emit_linux_x86_64_libc_start_executable(
            &image,
            &["libcuda.so.1".into()],
        )
        .unwrap(),
    )
    .unwrap();
    crate::cli::set_output_executable(&output).unwrap();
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
        #let (path, result) <- IO::sys_open path 0i32 0i32;
        std_core::path::pathbuf_free path;
        #let code <- #match result { Result::err _ _ code => code, Result::ok _ _ fd => { #let _ <- IO::sys_close fd; 0i32 }, };
        #let fd <- IO::stdout;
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

pub(super) fn io_output(program: &SourceModule, input: &[u8]) -> std::process::Output {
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
    std::fs::write(&exe, super::codegen_cli::source_bytes(program)).unwrap();
    crate::cli::set_output_executable(&exe).unwrap();
    let mut command = std::process::Command::new(&exe);
    command
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped());
    let mut child = spawn_io_fixture(&mut command);
    child.stdin.take().unwrap().write_all(input).unwrap();
    let result = child.wait_with_output().unwrap();
    std::fs::remove_dir_all(dir).unwrap();
    result
}

// Reuse the existing launch-only retry contract for both IO input helpers.
fn spawn_io_fixture(command: &mut std::process::Command) -> std::process::Child {
    // Another test's fork can briefly inherit the ELF writer before exec.
    // ETXTBSY means this program never started; executed programs are not retried.
    (0..20)
        .find_map(|attempt| match command.spawn() {
            Ok(child) => Some(child),
            Err(error) if error.raw_os_error() == Some(26) && attempt < 19 => {
                std::thread::sleep(std::time::Duration::from_millis(10));
                None
            }
            Err(error) => panic!("spawn generated IO fixture: {error}"),
        })
        .unwrap()
}

fn io_output_fifo_one_byte_at_a_time(
    program: &SourceModule,
    fifo_path: &std::path::Path,
    input: &[u8],
) -> std::process::Output {
    use std::io::Write;
    use std::time::Duration;

    let dir = std::env::temp_dir().join(format!(
        "felis-owned-io-short-read-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir_all(&dir).unwrap();
    let exe = dir.join("io");
    std::fs::write(&exe, super::codegen_cli::source_bytes(program)).unwrap();
    crate::cli::set_output_executable(&exe).unwrap();
    let mut command = std::process::Command::new(&exe);
    command
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped());
    let child = spawn_io_fixture(&mut command);
    let mut fifo = std::fs::OpenOptions::new()
        .write(true)
        .open(fifo_path)
        .unwrap();
    for byte in input {
        fifo.write_all(&[*byte]).unwrap();
        std::thread::sleep(Duration::from_millis(20));
    }
    drop(fifo);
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

fn owned_cuda_output(program: SourceModule) -> std::process::Output {
    let image = super::codegen_cli::source_image(&program, crate::codegen::EntryAbi::LibcMain);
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
    std::fs::write(
        &output,
        crate::native_linker::emit_linux_x86_64_libc_start_executable(
            &image,
            &["libcuda.so.1".into()],
        )
        .unwrap(),
    )
    .unwrap();
    crate::cli::set_output_executable(&output).unwrap();
    let run = std::process::Command::new(&output).output().unwrap();
    std::fs::remove_dir_all(dir).unwrap();
    run
}
fn run_owned_cuda(program: SourceModule, expected: i32) {
    let run = owned_cuda_output(program);
    assert_eq!(run.status.code(), Some(expected), "{run:?}");
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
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
#[ignore = "requires a working CUDA device and driver"]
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
fn owned_io_standard_descriptor_tuple_and_adt_are_copyable() {
    run(
        r#"
        #type Descriptor : Type[0] { wrap : StandardDescriptor -> Descriptor, }
        #fn duplicate : (fd : StandardDescriptor) -> (StandardDescriptor, StandardDescriptor) { (fd, fd) }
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
            .err()
            .unwrap()
            .to_string()
            .contains("IO expression must be bound")
    );
}

#[test]
fn owned_io_safetensors_header_reader_handles_short_reads_and_bounds() {
    let dir = std::env::temp_dir().join(format!(
        "felis-owned-safetensors-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir_all(&dir).unwrap();
    let input = dir.join("model.safetensors");
    let path = input.to_str().unwrap();
    let decls = r#"
        #use std_core::io::IO;
        #use std_core::path::pathbuf_new;
        #use std_core::path::pathbuf_push;
        #use std_core::string::string_free;
        #use std_core::string::string_from_static;
        #use std_core::primitive::array::array_free;
        #use std_core::primitive::array::array_len;
        #use std_core::primitive::i32::i32_eq;
        #use std_core::primitive::i32::i32_sub;
        #use std_core::primitive::bool::bool_and;
        #use std_core::result::Result;
        #use std_safetensors::SafetensorsHeader;
        #use std_safetensors::SafetensorsReadError;
    "#;
    let make_program = |reader: &str, path: &str| {
        compile(
            decls,
            &format!(
                r#"
                #let path_text = string_from_static {path:?};
                #let path = pathbuf_new 0i32;
                #let (path, path_text) = pathbuf_push path path_text;
                string_free path_text;
                #let result <- {reader};
                #let code <- #match result {{
                    Result::ok _ _ header => #match header {{
                        SafetensorsHeader::header bytes payload_start => {{
                            #let (bytes, capacity) = array_len bytes;
                            #let correct = bool_and (i32_eq capacity 2i32) (i32_eq payload_start 10i32);
                            array_free bytes;
                            #let code = #if correct {{ 42i32 }} #else {{ 9i32 }};
                            code
                        }},
                    }},
                    Result::err _ _ error => #match error {{
                        SafetensorsReadError::open_failed _ => 1i32,
                        SafetensorsReadError::read_failed _ => 2i32,
                        SafetensorsReadError::unexpected_eof => 3i32,
                        SafetensorsReadError::header_length_out_of_range => 4i32,
                        SafetensorsReadError::unknown_error => 5i32,
                    }},
                }};
                #let _ <- IO::sys_exit code;
                "#,
                reader = reader,
            ),
        )
        .unwrap()
    };
    let default_program = make_program("std_safetensors::safetensors_read_header path", path);
    let limited_program = make_program(
        "std_safetensors::safetensors_read_header_with_limit path 2i32",
        path,
    );
    let over_limited_program = make_program(
        "std_safetensors::safetensors_read_header_with_limit path 1i32",
        path,
    );
    let invalid_limit_program = make_program(
        "std_safetensors::safetensors_read_header_with_limit path 0i32",
        path,
    );
    let negative_limit_program = make_program(
        "std_safetensors::safetensors_read_header_with_limit path (i32_sub 0i32 1i32)",
        path,
    );
    let fifo_path = dir.join("short-read.fifo");
    assert!(
        std::process::Command::new("mkfifo")
            .arg(&fifo_path)
            .status()
            .unwrap()
            .success()
    );
    let short_read_program = make_program(
        "std_safetensors::safetensors_read_header path",
        fifo_path.to_str().unwrap(),
    );
    let mut valid = 2u64.to_le_bytes().to_vec();
    valid.extend_from_slice(b"{}");
    valid.extend_from_slice(b"payload");
    std::fs::write(&input, &valid).unwrap();
    assert_eq!(io_output(&limited_program, b"").status.code(), Some(42));
    assert_eq!(io_output(&default_program, b"").status.code(), Some(42));
    assert_eq!(io_output(&over_limited_program, b"").status.code(), Some(4));
    assert_eq!(
        io_output(&invalid_limit_program, b"").status.code(),
        Some(4)
    );
    assert_eq!(
        io_output(&negative_limit_program, b"").status.code(),
        Some(4)
    );
    std::fs::write(&input, 256u64.to_le_bytes()).unwrap();
    assert_eq!(io_output(&over_limited_program, b"").status.code(), Some(4));

    assert_eq!(
        io_output_fifo_one_byte_at_a_time(&short_read_program, &fifo_path, &valid[..10])
            .status
            .code(),
        Some(42)
    );

    for prefix_len in 0..8 {
        std::fs::write(&input, &valid[..prefix_len]).unwrap();
        assert_eq!(io_output(&default_program, b"").status.code(), Some(3));
    }
    let mut truncated_header = 3u64.to_le_bytes().to_vec();
    truncated_header.extend_from_slice(b"ab");
    std::fs::write(&input, &truncated_header).unwrap();
    assert_eq!(io_output(&default_program, b"").status.code(), Some(3));

    let missing = dir.join("missing.safetensors");
    let missing_program = make_program(
        "std_safetensors::safetensors_read_header path",
        missing.to_str().unwrap(),
    );
    let directory_program = make_program(
        "std_safetensors::safetensors_read_header path",
        dir.to_str().unwrap(),
    );
    assert_eq!(io_output(&missing_program, b"").status.code(), Some(1));
    assert_eq!(io_output(&directory_program, b"").status.code(), Some(2));

    for declared_len in [0, (1u64 << 32) | 2, 1u64 << 63, (16u64 * 1024 * 1024) + 1] {
        std::fs::write(&input, declared_len.to_le_bytes()).unwrap();
        assert_eq!(io_output(&default_program, b"").status.code(), Some(4));
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn owned_io_safetensors_legacy_length_reader_uses_checked_header_reader() {
    let dir = std::env::temp_dir().join(format!(
        "felis-owned-safetensors-legacy-{}",
        std::process::id()
    ));
    std::fs::create_dir_all(&dir).unwrap();
    let input = dir.join("model.safetensors");
    let source = format!(
        r#"
        #use std_core::io::IO;
        #use std_core::path::pathbuf_new;
        #use std_core::path::pathbuf_push;
        #use std_core::string::string_free;
        #use std_core::string::string_from_static;
        #use std_core::primitive::i32::i32_eq;
        #use std_core::result::Result;
        #use std_safetensors::safetensors_read_header_len;
        #entrypoint main;
        #fn main : () #with IO {{
            #let path_text = string_from_static {path:?};
            #let path = pathbuf_new 0i32;
            #let (path, path_text) = pathbuf_push path path_text;
            string_free path_text;
            #let result <- safetensors_read_header_len path;
            #let code <- #match result {{
                Result::ok _ _ value => {{
                    #let code = #if i32_eq value 2i32 {{ 42i32 }} #else {{ 9i32 }};
                    code
                }},
                Result::err _ _ _ => 1i32,
            }};
            #let _ <- IO::sys_exit code;
            ()
        }}
    "#,
        path = input.to_str().unwrap(),
    );
    let program =
        lower_package_to_ssa(&parse_inline_binary_package("owned-safetensors", &source)).unwrap();
    let mut bytes = 2u64.to_le_bytes().to_vec();
    bytes.extend_from_slice(b"{}");
    std::fs::write(&input, bytes).unwrap();
    assert_eq!(io_output(&program, b"").status.code(), Some(42));
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn owned_io_plamo_uses_generic_safetensors_header_reader() {
    let source = include_str!("../../../../projects/plamo-3-translate-0.8b/plamo-load-check/src/main.fe");
    let dir = std::env::temp_dir().join(format!("felis-owned-plamo-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let input = dir.join("model.safetensors");
    let source = source.replace(
        "projects/plamo-3-translate-0.8b/.local/model.safetensors",
        input.to_str().unwrap(),
    );
    let root = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../projects/plamo-3-translate-0.8b/plamo-load-check");
    let neco_rs_parser::ParsedRoot::Package(package) = neco_rs_parser::parse_root(root).unwrap()
    else {
        panic!("expected PLaMo binary package");
    };
    let mut package =
        crate::cli::select_binary_from_package(package, &std::path::PathBuf::from("main")).unwrap();
    let file = package
        .source_files
        .iter_mut()
        .find(|f| f.path.ends_with("src/main.fe"))
        .unwrap();
    file.replace_source(&source).unwrap();
    let p = lower_package_to_ssa(&package).unwrap();
    let mut bytes = 2u64.to_le_bytes().to_vec();
    bytes.extend_from_slice(b"{}");
    std::fs::write(&input, bytes).unwrap();
    // An empty header parses as JSON but fails the PLaMo weight schema.
    assert_eq!(io_output(&p, b"").status.code(), Some(3));
    std::fs::write(&input, 2u64.to_le_bytes()).unwrap();
    // The header length is present but the declared JSON bytes are missing.
    assert_eq!(io_output(&p, b"").status.code(), Some(5));
    std::fs::remove_file(&input).unwrap();
    assert_eq!(io_output(&p, b"").status.code(), Some(4));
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
    std::fs::write(&exe, super::codegen_cli::source_bytes(&program)).unwrap();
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
        #let (path, opened) <- IO::sys_open path 0i32 0i32;
        std_core::path::pathbuf_free path;
        #let error <- #match opened { Result::err _ _ code => code, Result::ok _ _ fd => { #let _ <- IO::sys_close fd; 0i32 }, };
        #let input <- IO::stdout;
        #let output <- IO::stdin;
        #let a = arrayvl_new u8 4i32;
        #let (a, n) <- IO::sys_read input a 4i32;
        #let (a, n) <- IO::sys_write output a 4i32;
        array_free a;
        #let _ <- IO::sys_exit (#if i32_eq error -2i32 { 0i32 } #else { 1i32 });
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
    let text = String::from_utf8_lossy(&p.kernels[0].bytes);
    assert!(text.contains("st.global.u32"));
    assert!(!text.contains("%tid.x"));
}

fn run_safetensors_index_cases(cases: &[(&str, i64, i32)]) {
    use std::fmt::Write as _;
    let decls = r#"
        #use std_core::string::string_from_static;
        #use std_core::string::string_as_arrayvl;
        #use std_core::string::string_len;
        #use std_core::primitive::array::array_free;
        #use std_core::primitive::static_bytes::StaticBytes;
        #use std_core::primitive::i32::i32_eq;
        #use std_core::primitive::bool::bool_and;
        #use std_core::result::Result;
        #use std_safetensors::SafetensorsIndexError;
        #use std_safetensors::safetensors_tensor_index;
        #use std_safetensors::safetensors_tensor_index_free;
        #fn check : (bytes : StaticBytes) -> (payload_len : i64) -> (expected : i32) -> bool {
            #let source = string_from_static bytes;
            #let (source, len) = string_len source;
            #let header = string_as_arrayvl source;
            #let (header, result) = safetensors_tensor_index header len payload_len;
            array_free header;
            #let actual = #match result {
                Result::ok _ _ index => { safetensors_tensor_index_free index; 0i32 },
                Result::err _ _ error => #match error {
                    SafetensorsIndexError::invalid_json => 1i32,
                    SafetensorsIndexError::resource_limit_exceeded => 2i32,
                    SafetensorsIndexError::invalid_schema => 3i32,
                    SafetensorsIndexError::unsupported_dtype => 4i32,
                },
            };
            i32_eq actual expected
        }
    "#;
    let mut body = String::from("#let good = true;\n");
    for (i, &(header, payload, expected)) in cases.iter().enumerate() {
        writeln!(
            body,
            "#let case{i} = check {header:?} {payload}i64 {expected}i32;"
        )
        .unwrap();
        writeln!(body, "#let good = bool_and good case{i};").unwrap();
    }
    body.push_str("#let code = #if good { 42i32 } #else { 1i32 }; #let _ <- IO::sys_exit code;");
    run(decls, &body, 42);
}

#[test]
fn owned_safetensors_index_cases_1() {
    run_safetensors_index_cases(&[
        ("{}", 0, 0),
        (
            "{\"__metadata__\":{\"source\":\"test\"},\"scalar\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}} ",
            4,
            0,
        ),
        (
            "{\"later\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[4,8]},\"first\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[0,4]},\"empty\":{\"dtype\":\"F32\",\"shape\":[0,999],\"data_offsets\":[4,4]}}",
            8,
            0,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}",
            4,
            0,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}",
            5,
            3,
        ),
    ]);
}

#[test]
fn owned_safetensors_index_cases_2() {
    run_safetensors_index_cases(&[
        (
            "{\"a\":{\"dtype\":\"F16\",\"shape\":[],\"data_offsets\":[0,4]}}",
            4,
            4,
        ),
        ("{\"a\":{\"shape\":[],\"data_offsets\":[0,4]}}", 4, 3),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]},\"a\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[4,8]}}",
            8,
            3,
        ),
        ("{\"__metadata__\":{\"a\":1}}", 0, 3),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[-1],\"data_offsets\":[0,0]}}",
            0,
            3,
        ),
    ]);
}

#[test]
fn owned_safetensors_index_cases_3() {
    run_safetensors_index_cases(&[
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[2305843009213693952],\"data_offsets\":[0,0]}}",
            0,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[2147483648,2147483648],\"data_offsets\":[0,0]}}",
            0,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[0,3]}}",
            3,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[4,0]}}",
            4,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[1,5]}}",
            5,
            3,
        ),
    ]);
}

#[test]
fn owned_safetensors_index_cases_4() {
    run_safetensors_index_cases(&[
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[0,4]},\"b\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[2,6]}}",
            6,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[0,4]},\"b\":{\"dtype\":\"F32\",\"shape\":[0],\"data_offsets\":[2,2]}}",
            4,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[-1,3]}}",
            4,
            3,
        ),
        (
            " {\"a\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}",
            4,
            3,
        ),
        ("{}\\t", 0, 3),
    ]);
}

#[test]
fn owned_safetensors_index_cases_5() {
    run_safetensors_index_cases(&[
        ("{broken}", 0, 1),
        ("{}", 9223372036854775807, 3),
        (
            "{\"a\":{\"dtype\":\"F32\",\"shape\":[9223372036854775807,0],\"data_offsets\":[0,0]}}",
            0,
            0,
        ),
    ]);
}

#[test]
fn owned_safetensors_index_cases_6() {
    run_safetensors_index_cases(&[
        (
            "{\"\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}",
            4,
            3,
        ),
        (
            "{\"a\":{\"dtype\":\"F32\",\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}",
            4,
            3,
        ),
        ("{\"__metadata__\":{\"a\":\"x\",\"a\":\"y\"}}", 0, 3),
    ]);
}

#[test]
fn owned_safetensors_index_escaped_names_and_fields() {
    run_safetensors_index_cases(&[
        (
            r#"{"\u0061":{"dtype":"F32","shape":[],"data_offsets":[0,4]}}"#,
            4,
            0,
        ),
        (
            r#"{"a":{"dtype":"F32","shape":[],"data_offsets":[0,4]},"\u0061":{"dtype":"F32","shape":[],"data_offsets":[4,8]}}"#,
            8,
            3,
        ),
        (
            r#"{"a":{"dtype":"F32","\u0073hape":[],"data_offsets":[0,4]}}"#,
            4,
            0,
        ),
        (
            r#"{"a":{"dtype":"F32","shape":[],"\u0073hape":[],"data_offsets":[0,4]}}"#,
            4,
            3,
        ),
    ]);
}

#[test]
fn owned_safetensors_index_escaped_metadata_and_unicode() {
    run_safetensors_index_cases(&[
        (r#"{"__metadata__":{"a":"x","\u0061":"y"}}"#, 0, 3),
        (r#"{"__metadata__":{"\u0061":"\n"}}"#, 0, 0),
        (
            r#"{"\uD83D\uDE00":{"dtype":"F32","shape":[],"data_offsets":[0,4]}}"#,
            4,
            0,
        ),
        (
            "{\"é\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}",
            4,
            0,
        ),
    ]);
}

#[test]
fn owned_safetensors_index_copies_decoded_fields() {
    run(
        r#"
        #use std_core::string::string_from_static;
        #use std_core::string::string_as_arrayvl;
        #use std_core::string::string_len;
        #use std_core::primitive::array::array_free;
        #use std_core::primitive::array::array_get;
        #use std_core::primitive::vec::vec_get;
        #use std_core::primitive::vec::vec_free;
        #use std_core::primitive::i32::i32_eq;
        #use std_core::primitive::i64::i64_eq;
        #use std_core::primitive::u8::u8_eq;
        #use std_core::primitive::bool::bool_and;
        #use std_core::result::Result;
        #use std_safetensors::SafetensorsTensorIndex;
        #use std_safetensors::safetensors_tensor_index;
        "#,
        r#"
        #let source = string_from_static "{\"__metadata__\":{\"\\u0073\":\"\\u0076\"},\"\\u0061\":{\"dtype\":\"F32\",\"shape\":[],\"data_offsets\":[0,4]}}";
        #let (source, len) = string_len source;
        #let header = string_as_arrayvl source;
        #let (header, result) = safetensors_tensor_index header len 4i64;
        #let (header, first) = array_get header 0i32;
        array_free header;
        #let valid = #match result {
            Result::ok _ _ index => #match index {
                SafetensorsTensorIndex::index names name_ends shape shape_ends ranges metadata metadata_ends => {
                    #let (names, name) = vec_get u8 names 0i32;
                    #let (name_ends, name_end) = vec_get i32 name_ends 0i32;
                    #let (shape_ends, shape_end) = vec_get i32 shape_ends 0i32;
                    #let (ranges, start) = vec_get i64 ranges 0i32;
                    #let (ranges, end) = vec_get i64 ranges 1i32;
                    #let (metadata, key) = vec_get u8 metadata 0i32;
                    #let (metadata, value) = vec_get u8 metadata 1i32;
                    #let (metadata_ends, value_end) = vec_get i32 metadata_ends 1i32;
                    vec_free u8 names;
                    vec_free i32 name_ends;
                    vec_free i64 shape;
                    vec_free i32 shape_ends;
                    vec_free i64 ranges;
                    vec_free u8 metadata;
                    vec_free i32 metadata_ends;
                    #let valid = bool_and (u8_eq first '{') (u8_eq name 'a');
                    #let valid = bool_and valid (i32_eq name_end 1i32);
                    #let valid = bool_and valid (i32_eq shape_end 0i32);
                    #let valid = bool_and valid (i64_eq start 0i64);
                    #let valid = bool_and valid (i64_eq end 4i64);
                    #let valid = bool_and valid (u8_eq key 's');
                    #let valid = bool_and valid (u8_eq value 'v');
                    bool_and valid (i32_eq value_end 2i32)
                },
            },
            Result::err _ _ _ => false,
        };
        #let code = #if valid { 42i32 } #else { 1i32 };
        #let _ <- IO::sys_exit code;
        "#,
        42,
    );
}

const MULTI_KERNEL: &str = r#"
    #fn add : (a : DeviceView f32) -> (b : DeviceView f32) -> (out : DeviceView f32) -> (n : i32) -> (DeviceView f32, DeviceView f32, DeviceView f32) #with PTX {
        #if i32_lt tid_x n {
            #let (a, x) <- device_get a tid_x;
            #let (b, y) <- device_get b tid_x;
            #let out <- device_set out tid_x (f32_add x y);
            (a, b, out)
        } #else { (a, b, out) }
    }
    #compile_ptx add #to add_ptx;
"#;
const MULTI_BODY: &str = r#"
    #let s <- IO::cu_init 0i32;
    #if i32_gt s 0i32 { #let _ <- IO::panic "cuInit"; };
    #let (s,d) <- IO::cu_device_get 0i32;
    #if i32_gt s 0i32 { #let _ <- IO::panic "cuDeviceGet"; };
    #let (s,c) <- IO::cu_ctx_create_v2 0i32 d;
    #if i32_gt s 0i32 { #let _ <- IO::panic "cuCtxCreate"; };
    #let a = arrayvl_new f32 3i32;
    #let a = array_set a 0i32 1.25f32;
    #let a = array_set a 1i32 2.5f32;
    #let a = array_set a 2i32 3.75f32;
    #let b = arrayvl_new f32 3i32;
    #let b = array_set b 0i32 10.0f32;
    #let b = array_set b 1i32 20.0f32;
    #let b = array_set b 2i32 30.0f32;
    #let out = arrayvl_new f32 3i32;
    #let (s,ga) <- IO::arrayvlptx_new f32 3i32;
    #if i32_gt s 0i32 { #let _ <- IO::panic "alloc a"; };
    #let (s,gb) <- IO::arrayvlptx_new f32 3i32;
    #if i32_gt s 0i32 { #let _ <- IO::panic "alloc b"; };
    #let (s,go) <- IO::arrayvlptx_new f32 3i32;
    #if i32_gt s 0i32 { #let _ <- IO::panic "alloc out"; };
    #let (a,ga,s) <- IO::arrayvl_to_ptx a ga 3i32;
    #if i32_gt s 0i32 { #let _ <- IO::panic "copy a"; };
    #let (b,gb,s) <- IO::arrayvl_to_ptx b gb 3i32;
    #if i32_gt s 0i32 { #let _ <- IO::panic "copy b"; };
    #let ((ga,gb,go,n),s) <- IO::cu_launch_typed add (ga,gb,go,3i32) 1i32 1i32 1i32 4i32 1i32 1i32;
    #if i32_gt s 0i32 { #let _ <- IO::panic "launch 1"; };
    #let ((ga,gb,go,n),s) <- IO::cu_launch_typed add (ga,gb,go,n) 1i32 1i32 1i32 4i32 1i32 1i32;
    #if i32_gt s 0i32 { #let _ <- IO::panic "launch 2"; };
    #let (go,out,s) <- IO::arrayvl_from_ptx go out 3i32;
    #if i32_gt s 0i32 { #let _ <- IO::panic "copy out"; };
    #let (ga,a,s) <- IO::arrayvl_from_ptx ga a 3i32;
    #if i32_gt s 0i32 { #let _ <- IO::panic "read a"; };
    #let (gb,b,s) <- IO::arrayvl_from_ptx gb b 3i32;
    #if i32_gt s 0i32 { #let _ <- IO::panic "read b"; };
    #let (out,x0) = array_get out 0i32;
    #let (out,x1) = array_get out 1i32;
    #let (out,x2) = array_get out 2i32;
    #let (a,a0) = array_get a 0i32;
    #let (b,b0) = array_get b 0i32;
    #let ok = bool_and (f32_eq x0 11.25f32) (bool_and (f32_eq x1 22.5f32) (bool_and (f32_eq x2 33.75f32) (bool_and (f32_eq a0 1.25f32) (f32_eq b0 10.0f32))));
    array_free a;
    array_free b;
    array_free out;
    #let _ <- IO::device_free ga;
    #let _ <- IO::device_free gb;
    #let _ <- IO::device_free go;
    #let s <- IO::cu_ctx_destroy_v2 c;
    #if i32_gt s 0i32 { #let _ <- IO::panic "destroy context"; };
    #let _ <- IO::sys_exit (#if ok { 42i32 } #else { 1i32 });
"#;

#[test]
fn owned_io_cuda_multi_ptx_generation() {
    let p = compile(MULTI_KERNEL, MULTI_BODY).unwrap();
    let ptx = String::from_utf8_lossy(&p.kernels[0].bytes);
    for declaration in [
        ".param .u64 arg0",
        ".param .u64 arg1",
        ".param .u64 arg2",
        ".param .u32 arg3",
    ] {
        assert!(ptx.contains(declaration), "{ptx}");
    }
    assert!(ptx.contains("ld.param.u32"));
    assert!(ptx.contains("ld.global.f32"));
    assert!(ptx.contains("st.global.f32"));
    let image = super::codegen_cli::source_image(&p, crate::codegen::EntryAbi::LibcMain);
    assert_eq!(
        image
            .external_calls
            .iter()
            .filter(|call| call.symbol == "cuLaunchKernel")
            .count(),
        2
    );
}

#[test]
fn owned_io_cuda_multi_rejects_signature_and_aliasing() {
    for pack in [
        "(ga,gb,go)",
        "(ga,gb,go,3.0f32)",
        "(ga,ga,go,3i32)",
        "(ga,gb,go,go)",
    ] {
        let body = MULTI_BODY.replace("(ga,gb,go,3i32)", pack);
        assert!(compile(MULTI_KERNEL, &body).is_err(), "accepted {pack}");
    }
    let body = MULTI_BODY.replace("arrayvlptx_new f32", "arrayvlptx_new i32");
    assert!(compile(MULTI_KERNEL, &body).is_err());
    assert!(
        compile(
            &MULTI_KERNEL.replace("#compile_ptx add #to add_ptx;", ""),
            MULTI_BODY
        )
        .is_err()
    );
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
fn owned_io_cuda_multi_roundtrip() {
    run_owned_cuda(compile(MULTI_KERNEL, MULTI_BODY).unwrap(), 42);
    let kernel = MULTI_KERNEL.replace("f32", "i32");
    let mut body = MULTI_BODY.replace("f32", "i32");
    for (from, to) in [
        ("1.25i32", "1i32"),
        ("2.5i32", "2i32"),
        ("3.75i32", "3i32"),
        ("10.0i32", "10i32"),
        ("20.0i32", "20i32"),
        ("30.0i32", "30i32"),
        ("11.25i32", "11i32"),
        ("22.5i32", "22i32"),
        ("33.75i32", "33i32"),
    ] {
        body = body.replace(from, to);
    }
    run_owned_cuda(compile(&kernel, &body).unwrap(), 42);
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
fn owned_io_cuda_transfer_boundaries() {
    use std::os::unix::process::ExitStatusExt;
    for ty in ["f32", "i32"] {
        let setup = format!(
            r#"
            #let s <- IO::cu_init 0i32;
            #let (s,d) <- IO::cu_device_get 0i32;
            #let (s,c) <- IO::cu_ctx_create_v2 0i32 d;
            #let a = arrayvl_new {ty} 1i32;
            #let (s,g) <- IO::arrayvlptx_new {ty} 1i32;
        "#
        );
        for direction in ["to", "from"] {
            for length in ["2i32", "(i32_sub 0i32 1i32)"] {
                let transfer = if direction == "to" {
                    format!("#let (a,g,s) <- IO::arrayvl_to_ptx a g {length};")
                } else {
                    format!("#let (g,a,s) <- IO::arrayvl_from_ptx g a {length};")
                };
                let p = compile("", &format!("{setup} {transfer} array_free a; #let _ <- IO::device_free g; #let s <- IO::cu_ctx_destroy_v2 c;")).unwrap();
                let output = owned_cuda_output(p);
                assert_eq!(
                    output.status.signal(),
                    Some(4),
                    "{ty} {direction} {length}: {output:?}"
                );
            }
        }
        let p = compile(
            "",
            &format!(
                r#"{setup}
            #let (a,g,s1) <- IO::arrayvl_to_ptx a g 0i32;
            #let (g,a,s2) <- IO::arrayvl_from_ptx g a 0i32;
            array_free a;
            #let _ <- IO::device_free g;
            #let (zero,g) <- IO::arrayvlptx_new {ty} 0i32;
            #let _ <- IO::device_free g;
            #let s <- IO::cu_ctx_destroy_v2 c;
            #let ok = bool_and (i32_eq s1 0i32) (bool_and (i32_eq s2 0i32) (i32_gt zero 0i32));
            #let _ <- IO::sys_exit (#if ok {{ 42i32 }} #else {{ 1i32 }});
        "#
            ),
        )
        .unwrap();
        run_owned_cuda(p, 42);
        let p = compile("", &format!("#let (s,g) <- IO::arrayvlptx_new {ty} (i32_sub 0i32 1i32); #let _ <- IO::device_free g;")).unwrap();
        let output = owned_cuda_output(p);
        assert_eq!(output.status.signal(), Some(4), "{output:?}");
    }
}

#[test]
fn owned_io_cuda_multi_mixed_signature() {
    let kernel = r#"
        #fn mixed : (n : i32) -> (a : DeviceView f32) -> (b : DeviceView i32) -> (DeviceView f32, DeviceView i32) #with PTX {
            #let (b,x) <- device_get b n;
            #let a <- device_set a n (f32_from_i32 x);
            (a,b)
        }
        #compile_ptx mixed #to mixed_ptx;
    "#;
    let body = r#"
        #let (s,a) <- IO::arrayvlptx_new f32 1i32;
        #let (s,b) <- IO::arrayvlptx_new i32 1i32;
        #let ((n,a,b),s) <- IO::cu_launch_typed mixed (0i32,a,b) 1i32 1i32 1i32 1i32 1i32 1i32;
        #let _ <- IO::device_free a;
        #let _ <- IO::device_free b;
    "#;
    compile(kernel, body).unwrap();
    for (pack, actual) in [
        (
            "(a,0i32,b)",
            "got ((ArrayVLPTX f32), i32, (ArrayVLPTX i32))",
        ),
        (
            "(0i32,b,a)",
            "got (i32, (ArrayVLPTX i32), (ArrayVLPTX f32))",
        ),
    ] {
        let error = compile(kernel, &body.replace("(0i32,a,b)", pack))
            .err()
            .unwrap()
            .to_string();
        assert!(
            error.contains("expected (i32, (ArrayVLPTX f32), (ArrayVLPTX i32))")
                && error.contains(actual),
            "{error}"
        );
    }
}

#[test]
fn owned_io_cuda_multi_checks_unused_and_unselected_calls() {
    let decls = MULTI_KERNEL.replace("#compile_ptx add #to add_ptx;", "");
    let helper = r#"
        #fn unused : (a : ArrayVLPTX f32) -> (b : ArrayVLPTX f32) -> (o : ArrayVLPTX f32)
            -> (ArrayVLPTX f32, ArrayVLPTX f32, ArrayVLPTX f32) #with IO {
            #let ((a,b,o,n),s) <- IO::cu_launch_typed add (a,b,o,3i32) 1i32 1i32 1i32 4i32 1i32 1i32;
            (a,b,o)
        }
    "#;
    let error = compile(&format!("{decls} {helper}"), "")
        .err()
        .unwrap()
        .to_string();
    assert!(error.contains("needs #compile_ptx"), "{error}");
    compile(&format!("{MULTI_KERNEL} {helper}"), "").unwrap();
    let bad = helper.replace("(a,b,o,3i32)", "(a,b,o,3.0f32)");
    let error = compile(&format!("{MULTI_KERNEL} {bad}"), "")
        .err()
        .unwrap()
        .to_string();
    assert!(
        error.contains("expected ((ArrayVLPTX f32), (ArrayVLPTX f32), (ArrayVLPTX f32), i32)"),
        "{error}"
    );
}

#[test]
fn owned_io_send_errors_bounds_and_rejection() {
    for constructor in ["arrayvl_new u8 1i32", "array_new u8 1i32"] {
        run(
            "",
            &format!(
                r#"
            #let fd <- descriptor_socket ();
            #let a = {constructor};
            #let a = array_set a 0i32 42u8;
            #let (fd,a,n) <- IO::sys_send fd a 1i32;
            #let (a,b) = array_get a 0i32;
            array_free a;
            #let _ <- IO::sys_close fd;
            #let _ <- IO::sys_exit (#if i32_lt n 0i32 {{ i32_from_u8 b }} #else {{ 1i32 }});
        "#
            ),
            42,
        );
    }
    assert!(compile("", r#"#let fd <- descriptor_socket (); #let _ <- IO::sys_close fd; #let n <- IO::sys_send fd "x" 1i32;"#).is_err());
    for buffer in ["\"x\"", "arrayvl_new u8 1i32", "array_new u8 1i32"] {
        for length in ["2i32", "(i32_sub 0i32 1i32)"] {
            let owned = buffer != "\"x\"";
            let binding = if owned { "(fd,a,n)" } else { "(fd,n)" };
            let free = if owned { "array_free a;" } else { "" };
            let p = compile("", &format!("#let fd <- descriptor_socket (); #let a = {buffer}; #let {binding} <- IO::sys_send fd a {length}; {free} #let _ <- IO::sys_close fd;")).unwrap();
            use std::os::unix::process::ExitStatusExt;
            assert_eq!(io_output(&p, b"").status.signal(), Some(4));
        }
    }
    for body in [
        "#let fd <- descriptor_socket (); #let a = arrayvl_new i32 1i32; #let (fd,a,n) <- IO::sys_send fd a 1i32; array_free a;",
        "#let fd <- descriptor_socket (); #let a = arrayvl_new u8 1i32; #let (b,n) <- IO::sys_send fd a 1i32; array_free a; array_free b;",
        "#let n <- IO::sys_send 1i32 \"x\" 1i32;",
    ] {
        assert!(compile("", body).is_err());
    }
    assert!(
        compile(
            "#fn bad : () { #let n <- IO::sys_send IO::stdout \"x\" 1i32; () }",
            ""
        )
        .is_err()
    );
    assert!(compile("#fn bad : () #with PTX { #let n <- IO::sys_send IO::stdout \"x\" 1i32; () } #compile_ptx bad #to ptx;", "").is_err());
}

#[test]
fn owned_io_send_tcp_bytes_and_disconnected_peer() {
    use std::{
        io::Read,
        net::{Shutdown, TcpListener},
        process::Command,
        time::{Duration, Instant},
    };
    struct Child(std::process::Child);
    impl Drop for Child {
        fn drop(&mut self) {
            let _ = self.0.kill();
            let _ = self.0.wait();
        }
    }
    for disconnected in [false, true] {
        let listener = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let port = listener.local_addr().unwrap().port();
        let send = if disconnected {
            r#"
            // Wait for EOF so the peer has shut down before the send loop.
            #let waiting = arrayvl_new u8 1i32;
            #let (fd,waiting,received) <- IO::sys_read fd waiting 1i32;
            array_free waiting;
            #let (fd,result) <- #loop (fd : FileDescriptor = fd) (i : i32 = 0i32) {
                #let (fd,n) <- IO::sys_send fd "x" 1i32;
                #if i32_lt n 0i32 { #break (fd,42i32); };
                #if i32_gte i 10000i32 { #break (fd,1i32); };
                #continue fd (i32_add i 1i32);
            };
            #let _ <- IO::sys_close fd;
            #let _ <- IO::sys_exit result;
        "#
        } else {
            r#"
            #let (fd,n) <- IO::sys_send fd "hi" 2i32;
            #let a = array_set (arrayvl_new u8 1i32) 0i32 33u8;
            #let (fd,a,n) <- IO::sys_send fd a 1i32;
            array_free a;
            #let a = array_set (array_new u8 1i32) 0i32 63u8;
            #let (fd,a,n) <- IO::sys_send fd a 1i32;
            #let (fd,a,z) <- IO::sys_send fd a 0i32;
            array_free a;
            #let (fd,z) <- IO::sys_send fd "" 0i32;
            #let _ <- IO::sys_close fd;
            #let _ <- IO::sys_exit 42i32;
        "#
        };
        let program=compile("", &format!("#let fd <- descriptor_socket (); #let (fd,status) <- IO::connect_tcp4 fd 127i32 0i32 0i32 1i32 {port}i32; {send}")).unwrap();
        let dir =
            std::env::temp_dir().join(format!("felis-send-{}-{disconnected}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let exe = dir.join("send");
        std::fs::write(&exe, super::codegen_cli::source_bytes(&program)).unwrap();
        crate::cli::set_output_executable(&exe).unwrap();
        let mut child = Child(Command::new(&exe).spawn().unwrap());
        let (mut peer, _) = listener.accept().unwrap();
        peer.set_read_timeout(Some(Duration::from_secs(5))).unwrap();
        if disconnected {
            peer.shutdown(Shutdown::Both).unwrap();
        } else {
            let mut bytes = Vec::new();
            peer.read_to_end(&mut bytes).unwrap();
            assert_eq!(bytes, b"hi!?");
        }
        let deadline = Instant::now() + Duration::from_secs(5);
        let status = loop {
            if let Some(s) = child.0.try_wait().unwrap() {
                break s;
            }
            assert!(Instant::now() < deadline, "send timeout");
            std::thread::sleep(Duration::from_millis(5));
        };
        assert_eq!(status.code(), Some(42));
        std::fs::remove_dir_all(dir).unwrap();
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_io_send_fault_results_keep_owner_and_do_not_retry() {
    for result in [0, 2, -4, -9, -32] {
        let code = if result < 0 {
            format!("(i32_sub 0i32 {}i32)", -result)
        } else {
            format!("{result}i32")
        };
        for buffer in ["arrayvl_new u8 4i32", "array_new u8 4i32"] {
            let p = compile(
                "",
                &format!(
                    r#"
                #let fd <- descriptor_socket ();
                #let a = {buffer};
                #let a = array_set a 0i32 42u8;
                #let (fd,a,n) <- IO::sys_send fd a 4i32;
                #let (a,b) = array_get a 0i32;
                array_free a;
                #let _ <- IO::sys_close fd;
                #let _ <- IO::sys_exit (#if i32_eq n {code} {{ i32_from_u8 b }} #else {{ 1i32 }});
            "#
                ),
            )
            .unwrap();
            let dir = std::env::temp_dir()
                .join(format!("felis-send-fault-{}-{result}", std::process::id()));
            std::fs::create_dir_all(&dir).unwrap();
            let exe = dir.join("send");
            std::fs::write(&exe, super::codegen_cli::source_bytes(&p)).unwrap();
            crate::cli::set_output_executable(&exe).unwrap();
            let script = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("../../tests/testcases/book-byte-file-io/trace-io.py");
            let output = std::process::Command::new("python3")
                .arg(script)
                .arg(&exe)
                .arg("unused")
                .arg(format!("send:{result}"))
                .output()
                .unwrap();
            assert!(output.status.success(), "{output:?}");
            std::fs::remove_dir_all(dir).unwrap();
        }
    }
}

#[test]
fn owned_io_tcp_validation_and_errors() {
    run(
        "",
        r#"
        #let fd <- descriptor_socket ();
        #let (fd,accepted) <- IO::accept fd;
        #let failed <- #match accepted { Result::err _ _ code => i32_lt code 0i32, Result::ok _ _ peer => { #let _ <- IO::sys_close peer; false }, };
        #let (fd,n) <- IO::bind_tcp4 fd 127i32 0i32 0i32 1i32 0i32;
        #let (fd,l) <- IO::listen fd 1i32;
        #let closed <- IO::sys_close fd;
        #let closed = #match closed { Result::ok _ _ _ => true, Result::err _ _ code => false, };
        #let _ <- IO::sys_exit (#if bool_and failed (bool_and closed (bool_and (i32_eq n 0i32) (i32_eq l 0i32))) {42i32} #else {1i32});
    "#,
        42,
    );
    for call in [
        "IO::socket_tcp4 1i32",
        "IO::socket_tcp4 () ()",
        "IO::accept 1i32",
        "IO::listen IO::stdout ()",
        "IO::bind_tcp4 IO::stdout 127i32 0i32 0i32 1i32 ()",
        "IO::connect_tcp4 IO::stdout 127i32 0i32 0i32 1i32 ()",
    ] {
        assert!(
            compile("", &format!("#let x <- {call};")).is_err(),
            "{call}"
        );
    }
    for call in [
        "IO::socket_tcp4 ()",
        "IO::accept IO::stdout",
        "IO::listen IO::stdout 1i32",
        "IO::bind_tcp4 IO::stdout 127i32 0i32 0i32 1i32 0i32",
        "IO::connect_tcp4 IO::stdout 127i32 0i32 0i32 1i32 1i32",
    ] {
        assert!(compile(&format!("#fn bad : () {{ #let x <- {call}; () }}"), "").is_err());
        assert!(
            compile(
                &format!(
                    "#fn bad : () #with PTX {{ #let x <- {call}; () }} #compile_ptx bad #to ptx;"
                ),
                ""
            )
            .is_err()
        );
    }
    for (octets, port, backlog) in [
        ("256i32 0i32 0i32 1i32", "0i32", "1i32"),
        ("127i32 (i32_sub 0i32 1i32) 0i32 1i32", "0i32", "1i32"),
        ("127i32 0i32 256i32 1i32", "0i32", "1i32"),
        ("127i32 0i32 0i32 256i32", "0i32", "1i32"),
        ("127i32 0i32 0i32 1i32", "65536i32", "1i32"),
        ("127i32 0i32 0i32 1i32", "(i32_sub 0i32 1i32)", "1i32"),
        ("127i32 0i32 0i32 1i32", "0i32", "0i32"),
        ("127i32 0i32 0i32 1i32", "0i32", "(i32_sub 0i32 1i32)"),
    ] {
        let p = compile("", &format!("#let fd <- descriptor_socket (); #let (fd,b) <- IO::bind_tcp4 fd {octets} {port}; #let (fd,l) <- IO::listen fd {backlog}; #let _ <- IO::sys_close fd;")).unwrap();
        use std::os::unix::process::ExitStatusExt;
        assert_eq!(io_output(&p, b"").status.signal(), Some(4));
    }
}

#[test]
fn owned_io_tcp_listen_accept_read_and_bind_conflict() {
    use std::{
        io::{Read, Write},
        net::{TcpListener, TcpStream},
        process::{Command, Stdio},
        time::{Duration, Instant},
    };
    struct Child(std::process::Child);
    impl Drop for Child {
        fn drop(&mut self) {
            let _ = self.0.kill();
            let _ = self.0.wait();
        }
    }
    let p = compile(
        "#use std_core::result::Result;",
        r#"
        #let s <- IO::arg 1i32;
        #let (s, len) = std_core::string::string_len s;
        #let (s, parsed) = std_core::integer_text::parse_i32_decimal s 0i32 len;
        std_core::string::string_free s;
        #let port = #match parsed { Result::ok _ _ p => p, Result::err _ _ e => 0i32, };
        #let fd <- descriptor_socket ();
        #let (fd,b) <- IO::bind_tcp4 fd 127i32 0i32 0i32 1i32 port;
        #if i32_lt b 0i32 { #let _ <- IO::sys_close fd; #let _ <- IO::sys_exit 10i32; };
        #let (fd,l) <- IO::listen fd 1i32;
        #if i32_lt l 0i32 { #let _ <- IO::sys_close fd; #let _ <- IO::sys_exit 11i32; };
        #let fd2 <- descriptor_socket ();
        #let (fd2,b2) <- IO::bind_tcp4 fd2 127i32 0i32 0i32 1i32 port;
        #let _ <- IO::sys_close fd2;
        #if i32_gte b2 0i32 { #let _ <- IO::sys_close fd; #let _ <- IO::sys_exit 12i32; };
        #let out <- IO::stdout;
        #let _ <- IO::sys_write out "R" 1i32;
        #let (fd,accepted) <- IO::accept fd;
        #let peer <- #match accepted { Result::ok _ _ peer => peer, Result::err _ _ code => { #let _ <- IO::sys_close fd; #let _ <- IO::sys_exit 14i32; }, };
        #let a = arrayvl_new u8 1i32;
        #let (peer,a,n) <- IO::sys_read peer a 1i32;
        #let (a,b) = array_get a 0i32;
        array_free a;
        #let _ <- IO::sys_close peer;
        #let _ <- IO::sys_close fd;
        #let _ <- IO::sys_exit (#if i32_eq n 1i32 { i32_from_u8 b } #else { 13i32 });
    "#,
    )
    .unwrap();
    let dir = std::env::temp_dir().join(format!("felis-listener-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let exe = dir.join("listen");
    std::fs::write(&exe, super::codegen_cli::source_bytes(&p)).unwrap();
    crate::cli::set_output_executable(&exe).unwrap();
    let mut completed = false;
    for _ in 0..8 {
        let reservation = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let addr = reservation.local_addr().unwrap();
        drop(reservation);
        let mut child = Child(
            Command::new(&exe)
                .arg(addr.port().to_string())
                .stdout(Stdio::piped())
                .spawn()
                .unwrap(),
        );
        // A pipe marker proves listen completed without consuming an accept.
        let stdout = child.0.stdout.take().unwrap();
        let (tx, rx) = std::sync::mpsc::channel();
        let reader = std::thread::spawn(move || {
            let mut stdout = stdout;
            let mut b = [0];
            let r = stdout.read_exact(&mut b).map(|_| b);
            let _ = tx.send(r);
        });
        let ready = rx.recv_timeout(Duration::from_secs(5));
        if !matches!(ready, Ok(Ok([b'R']))) {
            let _ = child.0.kill();
            let status = child.0.wait().unwrap();
            reader.join().unwrap();
            assert_eq!(
                status.code(),
                Some(10),
                "listen readiness failed: {ready:?}"
            );
            continue;
        }
        reader.join().unwrap();
        let mut peer = TcpStream::connect_timeout(&addr, Duration::from_secs(5)).unwrap();
        peer.set_write_timeout(Some(Duration::from_secs(5)))
            .unwrap();
        peer.set_read_timeout(Some(Duration::from_secs(5))).unwrap();
        peer.write_all(&[42]).unwrap();
        let mut bytes = Vec::new();
        peer.read_to_end(&mut bytes).unwrap();
        assert!(bytes.is_empty());
        let deadline = Instant::now() + Duration::from_secs(5);
        loop {
            if let Some(status) = child.0.try_wait().unwrap() {
                assert_eq!(status.code(), Some(42));
                break;
            }
            assert!(Instant::now() < deadline);
            std::thread::sleep(Duration::from_millis(5));
        }
        completed = true;
        break;
    }
    assert!(completed, "port reservation raced on every attempt");
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_io_tcp_fault_results_and_sockaddr_contract() {
    for (number, call, descriptor) in [
        (41, "IO::socket_tcp4 ()", true),
        (49, "IO::bind_tcp4 fd 1i32 2i32 3i32 254i32 4660i32", false),
        (
            42,
            "IO::connect_tcp4 fd 1i32 2i32 3i32 254i32 4660i32",
            false,
        ),
        (50, "IO::listen fd 7i32", false),
        (43, "IO::accept fd", true),
    ] {
        for result in [-4, -9, -98] {
            let setup = if number == 41 {
                ""
            } else {
                "#let fd <- descriptor_socket ();"
            };
            let action = if number == 41 {
                format!("#let outcome <- {call};")
            } else if descriptor {
                format!("#let (fd,outcome) <- {call};")
            } else {
                format!("#let (fd,n) <- {call};")
            };
            let observed = if descriptor {
                "#let n <- #match outcome { Result::err _ _ code => code, Result::ok _ _ fresh => { #let _ <- IO::sys_close fresh; 0i32 }, };"
            } else {
                ""
            };
            let close = if number == 41 {
                ""
            } else {
                "#let _ <- IO::sys_close fd;"
            };
            let p=compile("", &format!("{setup} {action} {observed} {close} #let _ <- IO::sys_exit (#if i32_eq n {result}i32 {{42i32}} #else {{1i32}});" )).unwrap();
            let dir = std::env::temp_dir().join(format!(
                "felis-tcp-fault-{}-{number}-{result}",
                std::process::id()
            ));
            std::fs::create_dir_all(&dir).unwrap();
            let exe = dir.join("tcp");
            std::fs::write(&exe, super::codegen_cli::source_bytes(&p)).unwrap();
            crate::cli::set_output_executable(&exe).unwrap();
            let script = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("../../tests/testcases/book-byte-file-io/trace-io.py");
            let output = std::process::Command::new("python3")
                .arg(script)
                .arg(&exe)
                .arg("unused")
                .arg(format!("tcp:{number}:{result}"))
                .output()
                .unwrap();
            assert!(output.status.success(), "{output:?}");
            std::fs::remove_dir_all(dir).unwrap();
        }
    }
}

#[test]
fn owned_io_net_helpers_validation() {
    for (port, backlog) in [(0, 1), (-1, 1), (65536, 1), (1, 0), (1, -1)] {
        run(
            "#use std_core::result::Result; #use std_core::net::TcpError;",
            &format!(
                "#let r <- std_core::net::listen_loopback {port}i32 {backlog}i32; #let code <- #match r {{ Result::err _ _ TcpError::invalid_argument => 42i32, Result::err _ _ e => 1i32, Result::ok _ _ fresh => {{ #let _ <- std_core::net::close fresh; 2i32 }}, }}; #let _ <- IO::sys_exit code;"
            ),
            42,
        );
    }
    for length in [-1, 0, 5] {
        let check = if length == 0 {
            "#match r { Result::ok _ _ n => i32_eq n 0i32, Result::err _ _ e => false, }"
        } else {
            "#match r { Result::err _ _ TcpError::invalid_argument => true, Result::ok _ _ n => false, Result::err _ _ e => false, }"
        };
        run(
            "#use std_core::result::Result; #use std_core::net::TcpError;",
            &format!(
                "#let fd <- descriptor_socket (); #let b = arrayvl_new u8 4i32; #let b = array_set b 0i32 42u8; #let (fd, b, r) <- std_core::net::send_all fd b {length}i32; #let (b, x) = array_get b 0i32; array_free b; #let _ <- std_core::net::close fd; #let c = #if {check} {{ i32_from_u8 x }} #else {{ 1i32 }}; #let _ <- IO::sys_exit c;"
            ),
            42,
        );
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_io_net_helpers_faults() {
    for mode in [
        "full",
        "short",
        "zero",
        "error",
        "socket",
        "bind",
        "listen",
        "accept",
        "accept-error",
    ] {
        let body = if ["full", "short", "zero", "error"].contains(&mode) {
            let check = match mode {
                "zero" => {
                    "Result::err _ _ e => #match e { TcpError::zero_progress n => i32_eq n 1i32, _ => false, },"
                }
                "error" => {
                    "Result::err _ _ e => #match e { TcpError::os stage errno n => #match stage { TcpStage::send => bool_and (i32_eq errno -32i32) (i32_eq n 2i32), _ => false, }, _ => false, },"
                }
                _ => "Result::ok _ _ n => i32_eq n 4i32,",
            };
            let fallback = if matches!(mode, "zero" | "error") {
                "Result::ok _ _ n => false,"
            } else {
                "Result::err _ _ e => false,"
            };
            format!(
                r#"#let fd <- descriptor_socket ();
                #let b = arrayvl_new u8 8i32;
                #let b = array_set b 0i32 97u8; #let b = array_set b 1i32 98u8;
                #let b = array_set b 2i32 99u8; #let b = array_set b 3i32 100u8;
                #let (fd,b,r) <- std_core::net::send_all fd b 4i32;
                array_free b;
                #let _ <- std_core::net::close fd;
                #let ok <- #match r {{ {check} {fallback} }};
                #let _ <- IO::sys_exit (#if ok {{ 42i32 }} #else {{ 1i32 }});"#
            )
        } else if mode.starts_with("accept") {
            let check = if mode == "accept" {
                "Result::ok _ _ fresh => { #let _ <- std_core::net::close fresh; true }, Result::err _ _ e => false,"
            } else {
                "Result::err _ _ e => #match e { TcpError::os stage errno n => #match stage { TcpStage::accept => bool_and (i32_eq errno -9i32) (i32_eq n 0i32), _ => false, }, _ => false, }, Result::ok _ _ fresh => { #let _ <- std_core::net::close fresh; false },"
            };
            format!(
                "#let fd <- descriptor_socket (); #let (fd,r) <- std_core::net::accept fd; #let ok <- #match r {{ {check} }}; #let _ <- std_core::net::close fd; #let _ <- IO::sys_exit (#if ok {{ 42i32 }} #else {{ 1i32 }});"
            )
        } else {
            let (stage, errno) = match mode {
                "socket" => ("socket", -24),
                "bind" => ("bind", -98),
                _ => ("listen", -5),
            };
            format!(
                "#let r <- std_core::net::listen_loopback 4660i32 7i32; #let ok <- #match r {{ Result::err _ _ e => #match e {{ TcpError::os stage errno n => #match stage {{ TcpStage::{stage} => bool_and (i32_eq errno {errno}i32) (i32_eq n 0i32), _ => false, }}, _ => false, }}, Result::ok _ _ fresh => {{ #let _ <- std_core::net::close fresh; false }}, }}; #let _ <- IO::sys_exit (#if ok {{ 42i32 }} #else {{ 1i32 }});"
            )
        };
        let p = compile("#use std_core::result::Result; #use std_core::net::TcpError; #use std_core::net::TcpStage;", &body).unwrap();
        let dir = std::env::temp_dir().join(format!("felis-net-{}-{mode}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let exe = dir.join("net");
        std::fs::write(&exe, super::codegen_cli::source_bytes(&p)).unwrap();
        crate::cli::set_output_executable(&exe).unwrap();
        let output = std::process::Command::new("python3")
            .arg(
                std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                    .join("../../tests/testcases/book-byte-file-io/trace-net.py"),
            )
            .arg(&exe)
            .arg(mode)
            .output()
            .unwrap();
        assert!(output.status.success(), "{mode}: {output:?}");
        std::fs::remove_dir_all(dir).unwrap();
    }
}

#[test]
fn owned_io_net_helpers_loopback_echo() {
    use std::{
        io::{Read, Write},
        net::{TcpListener, TcpStream},
        process::{Command, Stdio},
        time::{Duration, Instant},
    };
    struct Child(std::process::Child);
    impl Drop for Child {
        fn drop(&mut self) {
            let _ = self.0.kill();
            let _ = self.0.wait();
        }
    }
    let p = compile(
        "#use std_core::result::Result;",
        r#"
        #let s <- IO::arg 1i32;
        #let (s, len) = std_core::string::string_len s;
        #let (s, parsed) = std_core::integer_text::parse_i32_decimal s 0i32 len;
        std_core::string::string_free s;
        #let port = #match parsed { Result::ok _ _ p => p, Result::err _ _ e => 0i32, };
        #let r <- std_core::net::listen_loopback port 1i32;
        #let fd <- #match r { Result::ok _ _ fresh => fresh, Result::err _ _ e => { #let _ <- IO::sys_exit 10i32; } , };
        #let r <- std_core::net::listen_loopback port 1i32;
        #match r { Result::ok _ _ other => { #let _ <- std_core::net::close other; #let _ <- std_core::net::close fd; #let _ <- IO::sys_exit 12i32; }, Result::err _ _ e => (), };
        #let out <- IO::stdout;
        #let _ <- IO::sys_write out "R" 1i32;
        #let (fd,r) <- std_core::net::accept fd;
        #let peer <- #match r { Result::ok _ _ fresh => fresh, Result::err _ _ e => { #let _ <- IO::sys_exit 10i32; }, };
        #let a = arrayvl_new u8 1i32;
        #let (peer,a,n) <- IO::sys_read peer a 1i32;
        #let (a,b) = array_get a 0i32;
        #let (peer,a,r) <- std_core::net::send_all peer a n;
        #let sent = #match r { Result::ok _ _ n => n, Result::err _ _ e => 0i32, };
        array_free a;
        #let _ <- std_core::net::close peer;
        #let _ <- std_core::net::close fd;
        #let _ <- IO::sys_exit (#if bool_and (i32_eq n 1i32) (i32_eq sent 1i32) { i32_from_u8 b } #else { 13i32 });
    "#,
    )
    .unwrap();
    let dir = std::env::temp_dir().join(format!("felis-net-echo-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let exe = dir.join("listen");
    std::fs::write(&exe, super::codegen_cli::source_bytes(&p)).unwrap();
    crate::cli::set_output_executable(&exe).unwrap();
    let mut completed = false;
    for _ in 0..8 {
        let reservation = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let addr = reservation.local_addr().unwrap();
        drop(reservation);
        let mut child = Child(
            Command::new(&exe)
                .arg(addr.port().to_string())
                .stdout(Stdio::piped())
                .spawn()
                .unwrap(),
        );
        // A pipe marker proves listen completed without consuming an accept.
        let stdout = child.0.stdout.take().unwrap();
        let (tx, rx) = std::sync::mpsc::channel();
        let reader = std::thread::spawn(move || {
            let mut stdout = stdout;
            let mut b = [0];
            let r = stdout.read_exact(&mut b).map(|_| b);
            let _ = tx.send(r);
        });
        let ready = rx.recv_timeout(Duration::from_secs(5));
        if !matches!(ready, Ok(Ok([b'R']))) {
            let _ = child.0.kill();
            let status = child.0.wait().unwrap();
            reader.join().unwrap();
            assert_eq!(
                status.code(),
                Some(10),
                "listen readiness failed: {ready:?}"
            );
            continue;
        }
        reader.join().unwrap();
        let mut peer = TcpStream::connect_timeout(&addr, Duration::from_secs(5)).unwrap();
        peer.set_write_timeout(Some(Duration::from_secs(5)))
            .unwrap();
        peer.set_read_timeout(Some(Duration::from_secs(5))).unwrap();
        peer.write_all(&[42]).unwrap();
        let mut bytes = Vec::new();
        peer.read_to_end(&mut bytes).unwrap();
        assert_eq!(bytes, [42]);
        let deadline = Instant::now() + Duration::from_secs(5);
        loop {
            if let Some(status) = child.0.try_wait().unwrap() {
                assert_eq!(status.code(), Some(42));
                break;
            }
            assert!(Instant::now() < deadline);
            std::thread::sleep(Duration::from_millis(5));
        }
        completed = true;
        break;
    }
    assert!(completed, "port reservation raced on every attempt");
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn owned_io_ptx_bitcast_roundtrip_compiles() {
    let p = compile(
        r#"
        #fn kernel : (view : DeviceView i32) -> DeviceView i32 #with PTX {
            #let (view, bits) <- device_get view tid_x;
            #let value = std_core::primitive::f32::f32_from_bits_i32 bits;
            #let result = std_core::primitive::i32::i32_bits_from_f32 value;
            #let view <- device_set view tid_x result;
            view
        }
        #compile_ptx kernel #to ptx;
        "#,
        "",
    )
    .unwrap();
    let ptx = String::from_utf8_lossy(&p.kernels[0].bytes);
    assert!(ptx.matches("mov.b32").count() >= 2, "{ptx}");
}

#[test]
fn owned_io_ptx_resolved_scalar_identity() {
    let p = compile(
        r#"
        #fn i32_add : (n : i32) -> i32 #with PTX {
            std_core::primitive::i32::i32_add n 1000000i32
        }
        #fn kernel : (view : DeviceView i32) -> DeviceView i32 #with PTX {
            #let n <- i32_add 7i32;
            #let view <- device_set view tid_x n;
            view
        }
        #compile_ptx kernel #to ptx;
        "#,
        "",
    )
    .unwrap();
    let ptx = String::from_utf8_lossy(&p.kernels[0].bytes);
    assert!(ptx.contains(".visible .entry kernel"), "{ptx}");
    assert!(ptx.contains("add.s32"), "{ptx}");
    assert!(ptx.contains("st.global.u32"), "{ptx}");
}

#[test]
fn owned_io_connect_argument_bounds_and_bad_descriptor() {
    for (octets, port) in [
        ("256i32 0i32 0i32 1i32", "1i32"),
        ("127i32 -1i32 0i32 1i32", "1i32"),
        ("127i32 0i32 256i32 1i32", "1i32"),
        ("127i32 0i32 0i32 -1i32", "1i32"),
        ("127i32 0i32 0i32 1i32", "65536i32"),
        ("127i32 0i32 0i32 1i32", "-1i32"),
    ] {
        let p = compile(
            "",
            &format!("#let fd <- descriptor_socket (); #let (fd,n) <- IO::connect_tcp4 fd {octets} {port}; #let _ <- IO::sys_close fd;"),
        )
        .unwrap();
        use std::os::unix::process::ExitStatusExt;
        assert_eq!(io_output(&p, b"").status.signal(), Some(4));
        run(
            "#use std_core::result::Result; #use std_core::net::TcpError;",
            &format!(
                "#let r <- std_core::net::connect_ipv4 {octets} {port}; #let code <- #match r {{ Result::err _ _ TcpError::invalid_argument => 42i32, Result::err _ _ e => 1i32, Result::ok _ _ fd => {{ #let _ <- IO::sys_close fd; 2i32 }}, }}; #let _ <- IO::sys_exit code;"
            ),
            42,
        );
    }
    assert!(compile("", "#let fd <- descriptor_socket (); #let _ <- IO::sys_close fd; #let n <- IO::connect_tcp4 fd 127i32 0i32 0i32 1i32 1i32;").is_err());
}
