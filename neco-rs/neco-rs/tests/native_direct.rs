//! Process-local PATH/CC isolation keeps Rust's build toolchain separate from Felis emission.
#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        let stamp = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let path =
            std::env::temp_dir().join(format!("felis-direct-{}-{stamp}", std::process::id()));
        fs::create_dir_all(&path).unwrap();
        Self(path)
    }
    fn package(&self, name: &str, manifest: &str, source: &str) -> PathBuf {
        let root = self.0.join(name);
        fs::create_dir_all(root.join("src")).unwrap();
        fs::write(root.join("neco-package.json"), manifest).unwrap();
        fs::write(root.join("src/main.fe"), source).unwrap();
        root
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
fn repo() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..")
}
fn run_published_binary(path: &Path) -> Output {
    for attempt in 0..20 {
        match Command::new(path).output() {
            Ok(output) => return output,
            Err(error) if error.raw_os_error() == Some(26) && attempt < 19 => {
                // execve did not start the program. Match the other native
                // harnesses when a just-published file briefly remains busy.
                std::thread::sleep(std::time::Duration::from_millis(10));
            }
            Err(error) => panic!("execute {}: {error}", path.display()),
        }
    }
    unreachable!()
}
fn cli(args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_neco-rs"))
        .args(args)
        .env("PATH", "/nonexistent-felis-toolchain")
        .env("CC", "/nonexistent-felis-cc")
        .output()
        .unwrap()
}
fn build(root: &Path, output: &Path) {
    let result = cli(&[
        "build",
        root.to_str().unwrap(),
        "-o",
        output.to_str().unwrap(),
    ]);
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    assert_eq!(&fs::read(output).unwrap()[..4], b"\x7fELF");
}
#[test]
fn hello_and_every_cuda_fixture_build_without_c_toolchain() {
    let temp = Temp::new();
    for entry in fs::read_dir(repo().join("tests/testcases")).unwrap() {
        let root = entry.unwrap().path();
        let name = root.file_name().unwrap().to_str().unwrap();
        if name.starts_with("cuda-") || name == "libc-start-hello" {
            build(&root, &temp.0.join(name));
        }
    }
    let hello = Command::new(temp.0.join("libc-start-hello"))
        .output()
        .unwrap();
    assert!(hello.status.success());
    assert_eq!(hello.stdout, b"Hello from libc start\n");
}
#[test]
fn both_entry_modes_build_run_test_and_explicit_output_without_tools() {
    let temp = Temp::new();
    for mode in ["kernel-start", "libc-start"] {
        let root = temp.package(mode, &format!(r#"{{"name":"hello","native-link-mode":"{mode}","felis-bin-entrypoints":["src/main.fe"],"felis-test-entrypoints":["src/main.fe"]}}"#),
            "#entrypoint main; #fn main : () #with IO { #let out <- IO::stdout; #let _ <- IO::sys_write out \"direct\\n\" 7i32; () }");
        build(&root, &temp.0.join(format!("{mode}-output")));
        for command in ["build", "run", "test"] {
            let result = cli(&[command, root.to_str().unwrap()]);
            assert!(result.status.success(), "{mode} {command}: {result:?}");
            if command != "build" {
                assert_eq!(result.stdout, b"direct\n");
            }
        }
    }
}
#[test]
fn explicit_sonames_override_defaults_and_unused_dependencies_are_retained() {
    let output = Temp::new();
    let binary = output.0.join("explicit");
    neco_rs::compile_path_to_elf(&repo().join("tests/testcases/native-sonames"), &binary).unwrap();
    let result = Command::new("readelf")
        .args(["-W", "-d"])
        .arg(&binary)
        .output()
        .unwrap();
    assert!(result.status.success());
    let text = String::from_utf8(result.stdout).unwrap();
    let needed: Vec<_> = text
        .lines()
        .filter(|line| line.contains("(NEEDED)"))
        .collect();
    assert_eq!(needed.len(), 2);
    assert!(needed[0].contains("[libc.so.6]"));
    assert!(needed[1].contains("[libm.so.6]"));
    assert!(Command::new(binary).status().unwrap().success());
}
#[test]
fn missing_dso_and_symbol_fail_at_loader_execution_after_successful_build() {
    let temp = Temp::new();
    for (name, soname, source, diagnostic) in [
        (
            "missing-dso",
            "libfelis-deliberately-missing.so.1",
            "#entrypoint main; #fn main : () { () }".to_owned(),
            "libfelis-deliberately-missing.so.1",
        ),
        (
            "missing-symbol",
            "libm.so.6",
            fs::read_to_string(repo().join("tests/testcases/cuda-cu-init/src/cuda-cu-init.fe"))
                .unwrap(),
            "cuInit",
        ),
    ] {
        let root = temp.package(name, &format!(r#"{{"name":"{name}","native-link-mode":"libc-start","native-libraries":["cuda"],"native-library-sonames":{{"cuda":"{soname}"}},"felis-bin-entrypoints":["src/main.fe"]}}"#), &source);
        let binary = temp.0.join(format!("{name}-exe"));
        build(&root, &binary);
        let result = Command::new(binary).output().unwrap();
        assert!(!result.status.success());
        assert!(
            String::from_utf8_lossy(&result.stderr).contains(diagnostic),
            "{result:?}"
        );
    }
}

#[test]
fn libc_start_cli_preserves_empty_multiple_and_long_owned_arguments() {
    let temp = Temp::new();
    // Package lowering locates the current standard library through ancestors.
    std::os::unix::fs::symlink(repo().join("std"), temp.0.join("std")).unwrap();
    let root = temp.package("argv", r#"{"name":"argv","native-link-mode":"libc-start","felis-bin-entrypoints":["src/main.fe"]}"#, r#"
        #entrypoint main;
        #fn main : () #with IO {
            #let stdout <- IO::stdout;
            #let text <- IO::arg 1i32;
            #let (text, n) = std_core::string::string_len text;
            #let bytes = std_core::string::string_as_arrayvl text;
            #let (bytes, _) <- IO::sys_write stdout bytes n;
            std_core::primitive::array::array_free bytes;
            #let _ <- IO::sys_exit n;
            ()
        }
    "#);
    let binary = temp.0.join("argv-executable");
    build(&root, &binary);
    for arg in [String::new(), "abc".to_owned(), "x".repeat(8192)] {
        let result = Command::new(&binary).args([&arg, "tail"]).output().unwrap();
        assert_eq!(result.status.code(), Some((arg.len() % 256) as i32));
        assert_eq!(result.stdout, arg.as_bytes());
        assert!(result.stderr.is_empty());
    }
    assert_eq!(
        Command::new(binary).output().unwrap().status.code(),
        Some(101)
    );
}

#[test]
fn checked_source_public_entries_use_nested_patterns_and_recursive_captures() {
    let temp = Temp::new();
    let nested_prefix = "#type Inner : Type[0] { box : i32 -> Inner, } #type Outer : Type[0] { outer : Inner -> Outer, }";
    let cases = [
        (
            "numeric-call",
            "#fn value : (u : ()) -> i64 { 37i64 }",
            "#let n = i64_add (value ()) 0i64; #if i64_eq n 37i64 { 37i32 } #else { 1i32 }",
            37,
        ),
        (
            "numeric-descriptor",
            "",
            "#if i32_gte (file_descriptor_code fd) 0i32 { 37i32 } #else { 1i32 }",
            37,
        ),
        (
            "nested-linear",
            "#type Inner : Type[0] { box : Rc i32 -> Inner, } #type Outer : Type[0] { outer : Inner -> Outer, }",
            "#let value = Outer::outer (Inner::box (rc_new i32 37i32)); #match value { Outer::outer Inner::box r => { #let (r,n) = rc_read i32 r; rc_release i32 r; n }, }",
            37,
        ),
        (
            "nested",
            nested_prefix,
            "#let value = Outer::outer (Inner::box 37i32); #match value { Outer::outer Inner::box n => n, }",
            37,
        ),
        (
            "inline",
            nested_prefix,
            "#match (Outer::outer (Inner::box 37i32)) { Outer::outer Inner::box n => n, }",
            37,
        ),
        (
            "fallback",
            "#type Inner : Type[0] { box : i32 -> Inner, other : Inner, } #type Outer : Type[0] { outer : Inner -> Outer, }",
            "#let value = Outer::outer (Inner::box 37i32); #match value { Outer::outer Inner::box n => 1i32, _ => 37i32, }",
            1,
        ),
        (
            "shallow",
            nested_prefix,
            "#let value = Outer::outer (Inner::box 37i32); #match value { Outer::outer child => #match child { Inner::box n => n, }, }",
            37,
        ),
        (
            "array-capture",
            "#use cutover::seed; #fn seed : ArrayVL i32 { arrayvl_new i32 1i32 } #fn take : (n : i32) -> i32 { #if i32_eq n 0i32 { #let (a,k) = array_len seed; array_free a; k } #else { take (i32_sub n 1i32) } }",
            "take 3i32",
            1,
        ),
        (
            "rc-capture",
            "#use cutover::seed; #fn seed : Rc i32 { rc_new i32 37i32 } #fn take : (n : i32) -> i32 { #if i32_eq n 0i32 { #let (a,k) = rc_read i32 seed; rc_release i32 a; k } #else { take (i32_sub n 1i32) } }",
            "take 3i32",
            37,
        ),
    ];
    for mode in ["kernel-start", "libc-start"] {
        for (name, declarations, expression, expected) in cases {
            let setup = if name == "numeric-descriptor" {
                "#let fd <- IO::stdout;"
            } else {
                ""
            };
            let source = format!(
                "{declarations} #entrypoint main; #fn main : () #with IO {{ {setup} #let n = {{ {expression} }}; #let _ : () <- IO::sys_exit n; () }}"
            );
            let root = temp.package(&format!("{mode}-{name}"), &format!(r#"{{"name":"cutover","native-link-mode":"{mode}","felis-bin-entrypoints":["src/main.fe"],"felis-test-entrypoints":["src/main.fe"]}}"#), &source);
            let binary = temp.0.join(format!("{mode}-{name}.elf"));
            neco_rs::compile_path_to_elf(&root, &binary).unwrap();
            let result = run_published_binary(&binary);
            assert_eq!(
                result.status.code(),
                Some(expected),
                "{mode} {name}: {result:?}"
            );
            assert!(result.stdout.is_empty() && result.stderr.is_empty());
            for command in ["run", "test"] {
                let result = cli(&[command, root.to_str().unwrap()]);
                assert_eq!(
                    result.status.code(),
                    Some(expected),
                    "{mode} {name} {command}: {result:?}"
                );
                assert!(result.stdout.is_empty() && result.stderr.is_empty());
            }
        }
    }
}

#[test]
fn checked_source_publication_writes_ptx_without_physical_nul() {
    let temp = Temp::new();
    let source = fs::read_to_string(
        repo().join("tests/testcases/compile-ptx-function-call/src/compile-ptx-function-call.fe"),
    )
    .unwrap();
    let root = temp.package("ptx", r#"{"name":"ptx-publication","felis-bin-entrypoints":["src/main.fe"],"felis-test-entrypoints":["src/main.fe"]}"#, &source);
    let binary = temp.0.join("ptx.elf");
    for command in ["api", "build", "run", "test"] {
        if command == "api" {
            neco_rs::compile_path_to_elf(&root, &binary).unwrap();
        } else {
            let result = cli(&[command, root.to_str().unwrap()]);
            assert!(result.status.success(), "{command}: {result:?}");
        }
        let ptx = fs::read(root.join(".neco/kernel.ptx")).unwrap();
        assert!(!ptx.contains(&0));
        let ptx = String::from_utf8(ptx).unwrap();
        assert!(ptx.contains(".entry kernel"));
        assert!(ptx.contains("mul.lo.s32"));
        assert!(ptx.contains("st.global"));
        fs::remove_file(root.join(".neco/kernel.ptx")).unwrap();
    }
}

#[test]
fn cuda_owner_graphs_preserve_device_and_host_identity_through_public_entries() {
    let temp = Temp::new();
    let driver = Command::new("cc")
        .args(["-shared", "-fPIC", "-Wl,-soname,libgraphcuda.so"])
        .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/support/cuda_owner_graphs.c"))
        .arg("-o")
        .arg(temp.0.join("libgraphcuda.so"))
        .output()
        .unwrap();
    assert!(driver.status.success(), "{driver:?}");
    let declarations = r#"
        #use graph::seed;
        #fn seed : ArrayVL i32 { arrayvl_new i32 2i32 }
        #struct Pair : Type[0] { host : ArrayVL i32, device : ArrayVLPTX i32, }
        #type Packet : Type[0] { packet : Pair -> Packet, }
        #fn relay : (p : Pair) -> (n : i32) -> Pair {
            #if i32_eq n 0i32 { p } #else { relay p (i32_sub n 1i32) }
        }
        #fn capture : (device : ArrayVLPTX i32) -> Pair {
            Pair { host = seed, device = device }
        }
    "#;
    let cases = [
        (
            "local-shadow",
            "#let seed = arrayvl_new i32 2i32; #let (host,device) = (seed,device);",
        ),
        ("tuple", "#let (host,device) = (seed,device);"),
        (
            "struct",
            "#let Pair { host = host, device = device } = Pair { host = seed, device = device };",
        ),
        (
            "adt",
            "#let packet = Packet::packet (Pair { host = seed, device = device }); #let (host,device) = #match packet { Packet::packet p => { #let Pair { host = h, device = d } = p; (h,d) }, };",
        ),
        (
            "recursive",
            "#let Pair { host = host, device = device } = relay (Pair { host = seed, device = device }) 3i32;",
        ),
        (
            "runtime-join-fresh",
            "#let Pair { host = host, device = device } = #if bool_not (i32_eq init 0i32) { Pair { host = seed, device = device } } #else { Pair { host = arrayvl_new i32 2i32, device = device } };",
        ),
        (
            "runtime-join",
            "#let Pair { host = host, device = device } = #if i32_eq init 0i32 { Pair { host = seed, device = device } } #else { Pair { host = arrayvl_new i32 2i32, device = device } };",
        ),
        (
            "capture",
            "#let Pair { host = host, device = device } = capture device;",
        ),
        (
            "loop",
            "#let Pair { host = host, device = device } = #loop (p : Pair = Pair { host = seed, device = device }) (i : i32 = 0i32) { #if i32_eq i 3i32 { #break p; }; #continue p (i32_add i 1i32); };",
        ),
        (
            "rc-sibling",
            "#let (host,device,r) = (seed,device,rc_new i32 37i32); #let (r,n) = rc_read i32 r; rc_release i32 r;",
        ),
    ];
    for mode in ["libc-start"] {
        for (name, graph) in cases {
            let source = format!(
                r#"{declarations}
                #entrypoint main; #fn main : () #with IO {{
                    #let init <- IO::cu_init 0i32;
                    #let argc <- IO::argc ();
                    #let (status,dev) <- IO::cu_device_get 0i32;
                    #let (status,ctx) <- IO::cu_ctx_create_v2 0i32 dev;
                    #let (status,device) <- IO::arrayvlptx_new i32 2i32;
                    #if bool_not (i32_eq status 0i32) {{
                        #let _ <- IO::device_free device;
                        #let destroyed <- IO::cu_ctx_destroy_v2 ctx;
                        #let ok = bool_and (i32_eq status 2i32) (i32_eq destroyed 0i32);
                        #let _ <- IO::sys_exit (#if ok {{ 37i32 }} #else {{ 1i32 }});
                    }};
                    {graph}
                    #let host = array_set host 0i32 37i32;
                    #let (host,device,send) <- IO::arrayvl_to_ptx host device 2i32;
                    #let host = array_set host 0i32 0i32;
                    #let (device,host,receive) <- IO::arrayvl_from_ptx device host 2i32;
                    #let _ <- IO::device_free device;
                    #let (host,n) = array_get host 0i32; array_free host;
                    #let destroy <- IO::cu_ctx_destroy_v2 ctx;
                    #let expected_status = #if i32_eq argc 2i32 {{ 9i32 }} #else {{ 0i32 }};
                    #let ok = bool_and (i32_eq send expected_status) (i32_eq receive expected_status);
                    #let expected = #if i32_eq argc 2i32 {{ 0i32 }} #else {{ 37i32 }};
                    #let ok = bool_and ok (bool_and (i32_eq destroy 0i32) (i32_eq n expected));
                    #let _ <- IO::sys_exit (#if ok {{ 37i32 }} #else {{ 1i32 }}); ()
                }}"#
            );
            let manifest = format!(
                r#"{{"name":"graph","native-link-mode":"{mode}","native-libraries":["cuda"],"native-library-sonames":{{"cuda":"libgraphcuda.so"}},"felis-bin-entrypoints":["src/main.fe"]}}"#
            );
            let root = temp.package(&format!("{name}-{mode}"), &manifest, &source);
            let api = temp.0.join(format!("{name}-{mode}-api"));
            neco_rs::compile_path_to_elf(&root, &api)
                .unwrap_or_else(|e| panic!("{name} {mode}: {e}"));
            let cli_path = temp.0.join(format!("{name}-{mode}-cli"));
            build(&root, &cli_path);
            for binary in [api, cli_path] {
                for failure in [
                    None,
                    Some("FELIS_GRAPH_ALLOC_FAIL"),
                    Some("FELIS_GRAPH_TRANSFER_FAIL"),
                ] {
                    let mut command = Command::new(&binary);
                    command
                        .env("LD_LIBRARY_PATH", &temp.0)
                        .env_remove("FELIS_GRAPH_ALLOC_FAIL")
                        .env_remove("FELIS_GRAPH_TRANSFER_FAIL");
                    if let Some(variable) = failure {
                        command.env(variable, "1");
                    }
                    if failure == Some("FELIS_GRAPH_TRANSFER_FAIL") {
                        command.arg("expect-transfer-failure");
                    }
                    let result = command.output().unwrap();
                    assert_eq!(
                        result.status.code(),
                        Some(37),
                        "{name} {mode} {failure:?}: {result:?}"
                    );
                    let expected = if failure == Some("FELIS_GRAPH_ALLOC_FAIL") {
                        b"CX".as_slice()
                    } else {
                        b"CAFX".as_slice()
                    };
                    assert_eq!(result.stdout, expected, "{name} {mode} {failure:?}");
                    assert!(result.stderr.is_empty(), "{result:?}");
                }
            }
        }
    }
}

#[test]
fn cuda_owner_graphs_reject_unmodeled_storage_and_implicit_io_initialization() {
    let temp = Temp::new();
    let device_rc = "RC payload cannot contain device owners or views; release device owners explicitly with IO::device_free";
    for (name, declarations, body, expected) in [
        (
            "rc-device",
            "",
            "#let (status,d) <- IO::arrayvlptx_new i32 2i32; #let r = rc_new (ArrayVLPTX i32) d; rc_release (ArrayVLPTX i32) r;",
            device_rc,
        ),
        (
            "rc-device-tuple",
            "",
            "#let (status,d) <- IO::arrayvlptx_new i32 2i32; #let r = rc_new (i32, ArrayVLPTX i32) (37i32,d); rc_release (i32, ArrayVLPTX i32) r;",
            device_rc,
        ),
        (
            "rc-device-struct",
            "#struct Box : Type[0] { device : ArrayVLPTX i32, }",
            "#let (status,d) <- IO::arrayvlptx_new i32 2i32; #let r = rc_new Box (Box { device = d }); rc_release Box r;",
            device_rc,
        ),
        (
            "rc-device-adt",
            "#type Box : Type[0] { box : ArrayVLPTX i32 -> Box, }",
            "#let (status,d) <- IO::arrayvlptx_new i32 2i32; #let r = rc_new Box (Box::box d); rc_release Box r;",
            device_rc,
        ),
        (
            "rc-device-unused-signature",
            "#fn unused : (r : Rc (ArrayVLPTX i32)) -> Rc (ArrayVLPTX i32) { r }",
            "",
            device_rc,
        ),
        (
            "duplicate-device",
            "",
            "#let (status,d) <- IO::arrayvlptx_new i32 2i32; #let _ <- IO::device_free d; #let _ <- IO::device_free d;",
            "first moved",
        ),
        (
            "missing-device-free",
            "",
            "#let (status,d) <- IO::arrayvlptx_new i32 2i32;",
            "is unconsumed at exit",
        ),
        (
            "pure-global-device",
            "#use graph::seed; #fn seed : ArrayVLPTX i32 { #let (status,d) <- IO::arrayvlptx_new i32 2i32; d }",
            "#let _ <- IO::device_free seed;",
            "IO",
        ),
    ] {
        let source =
            format!("{declarations} #entrypoint main; #fn main : () #with IO {{ {body} () }}");
        let root = temp.package(name, r#"{"name":"graph","native-link-mode":"libc-start","native-libraries":["cuda"],"felis-bin-entrypoints":["src/main.fe"]}"#, &source);
        let output = temp.0.join(format!("{name}-output"));
        let error = neco_rs::compile_path_to_elf(&root, &output)
            .unwrap_err()
            .to_string();
        assert!(error.contains(expected), "{name}: {error}");
        let result = cli(&[
            "build",
            root.to_str().unwrap(),
            "-o",
            output.to_str().unwrap(),
        ]);
        assert!(!result.status.success(), "{name}: {result:?}");
        assert!(
            String::from_utf8_lossy(&result.stderr).contains(expected),
            "{name}: {result:?}"
        );
        assert!(!output.exists(), "rejected source must not publish an ELF");
    }
    // An imported IO function is callable, not a pure global initializer.
    // Deliberately invalid Copy-handle ordering is compile-only.
    for (name, source) in [
        (
            "io-function-import",
            "#use graph::seed; #fn seed : ArrayVLPTX i32 #with IO { #let (status,d) <- IO::arrayvlptx_new i32 2i32; d } #entrypoint main; #fn main : () #with IO { #let d <- seed; #let _ <- IO::device_free d; () }",
        ),
        (
            "copy-context",
            "#entrypoint main; #fn main : () #with IO { #let (status,ctx) <- IO::cu_ctx_create_v2 0i32 0i32; #let r = rc_new i64 ctx; #let (r,copy) = rc_read i64 r; rc_release i64 r; #let _ <- IO::cu_ctx_destroy_v2 ctx; #let _ <- IO::cu_ctx_destroy_v2 copy; () }",
        ),
    ] {
        let root = temp.package(name, r#"{"name":"graph","native-link-mode":"libc-start","native-libraries":["cuda"],"felis-bin-entrypoints":["src/main.fe"]}"#, source);
        neco_rs::compile_path_to_elf(&root, &temp.0.join(format!("{name}-compiled")))
            .unwrap_or_else(|error| panic!("{name}: {error}"));
    }
    let root = temp.package("kernel-cuda", r#"{"name":"graph","native-link-mode":"kernel-start","native-libraries":["cuda"],"felis-bin-entrypoints":["src/main.fe"]}"#, "#entrypoint main; #fn main : () { () }");
    let error = neco_rs::compile_path_to_elf(&root, &temp.0.join("kernel-output"))
        .unwrap_err()
        .to_string();
    assert!(
        error.contains("`native-libraries` requires `native-link-mode` to be `libc-start`"),
        "{error}"
    );
}
