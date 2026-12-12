use super::*;

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_recursion_specialization_and_scalar_cfg_execute() {
    let source = "#fn identity : (T : Type[0]) -> (x : T) -> T { x }
        #fn fib : (n : i32) -> i32 { #if i32_lt n 2i32 { n } #else { i32_add (fib (i32_sub n 1i32)) (fib (i32_sub n 2i32)) } }
        #fn run : i32 { i32_add (identity i32 (fib 9i32)) (i32_from_u8 (identity u8 3u8)) }";
    let module = execute(source, 37);
    let functions = &module.module.functions;
    assert_eq!(functions.len(), 4);
    assert!(functions.iter().any(|f| f.blocks.len() > 1));
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_short_circuit_does_not_execute_trapping_right_operand() {
    execute(
        "#fn run : i32 { #let a = bool_and false (i32_eq (i32_div 1i32 0i32) 0i32); #let b = bool_or true (i32_eq (i32_div 1i32 0i32) 0i32); #if bool_and (bool_not a) b { 37i32 } #else { 0i32 } }",
        37,
    );
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_parallel_loop_state_and_nested_loop_exit_execute() {
    execute("#fn run : i32 {
        #loop (i : i32 = 0i32) (a : i32 = 7i32) (b : i32 = 30i32) {
            #if i32_eq i 3i32 { #break (i32_add a b); };
            #let step = #loop (n : i32 = 0i32) { #if i32_eq n 1i32 { #break n; }; #continue (i32_add n 1i32); };
            #continue (i32_add i step) b a;
        }
    }", 37);
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_nominal_aggregates_copy_variants_and_bitcasts_execute() {
    let module = execute("#struct Empty : Type[0] {} #struct Pair : Type[0] { x : i32, y : f32, }
        #type Choice : Type[0] { none : Choice, some : (x : Pair) -> Choice, }
        #fn run : i32 {
            #let e = Empty {}; #let t = ((), e, ());
            #let p = Pair { y = f32_from_bits_i32 -2147483648i32, x = 37i32 };
            #match Choice::some p { Choice::none => 0i32, Choice::some q => #if i32_eq (i32_bits_from_f32 q.y) -2147483648i32 { q.x } #else { 1i32 }, }
        }", 37);
    assert!(
        module
            .module
            .types
            .iter()
            .any(|t| matches!(t, c::Type::Struct { name, .. } if name == "source_ssa::Pair"))
    );
    assert!(
        module
            .module
            .functions
            .iter()
            .flat_map(|f| &f.blocks)
            .flat_map(|b| &b.instructions)
            .any(|i| matches!(i.operation, c::Operation::Bitcast(_)))
    );
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_linear_temporary_crosses_branch_and_array_resize_keeps_prefix() {
    execute(
        "#fn run : i32 {
        #let pair = (arrayvl_new i32 2i32, #if true { 37i32 } #else { 0i32 });
        #let (a, n) = pair; #let a = array_set a 0i32 n;
        #let a = arrayvl_resize a 4i32; #let (a, n) = array_get a 0i64;
        #let _ : () = array_free a; n
    }",
        37,
    );
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_linear_variant_match_and_rc_cleanup_execute() {
    execute(
        "#type List : Type[0] { nil : List, cons : i32 -> Rc List -> List, }
        #bind_builtin \"rc_read:List\" #as list_read;
        #fn sum : (xs : Rc List) -> i32 {
            #let (xs, value) = list_read xs; rc_release List xs;
            #match value { List::nil => 0i32, List::cons n tail => i32_add n (sum tail), }
        }
        #fn run : i32 {
            #let xs = rc_new List (List::nil); #let xs = rc_new List (List::cons 7i32 xs);
            #let xs = rc_new List (List::cons 30i32 xs); #let (xs, other) = rc_share List xs;
            #let a = sum xs; #let b = sum other; i32_div (i32_add a b) 2i32
        }",
        37,
    );
}
#[test]
fn source_rejects_unused_invalid_arm_before_ssa_and_never_falls_back() {
    assert!(
        lower("#fn unused : i32 { #if true { 1i32 } #else { bad } } #fn run : i32 { 37i32 }")
            .is_err()
    );
    let cuda = lower("#fn run : i32 #with IO { #let n : i32 <- IO::cu_init 0i32; n }").unwrap();
    assert!(crate::compile_core_ir_to_elf(&c::verify(&cuda.module).unwrap(), cuda.entry).is_err());
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_static_bytes_are_copy_data_references_separate_from_artifacts() {
    let module = execute(
        r#"#type Text : Type[0] { text : StaticBytes -> Text, }
        #fn run : i32 { #let t = Text::text "a\0%";
            #match t { Text::text b => i32_add (i32_from_u8 (static_bytes_get b 2i32)) (i32_sub (static_bytes_len b) 3i32), }
        }"#,
        37,
    );
    assert_eq!(module.data.entries(), &[b"a\0%".to_vec()]);
    let token = c::verify(&module.module).unwrap();
    assert!(crate::compile_core_ir_to_elf(&token, module.entry).is_err());
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_io_returns_owners_after_errors_eof_and_zero_length_transfers() {
    // stdout can be readable under a PTY or a read/write log file. Use a
    // dedicated write-only /dev/null fd for EBADF and a read-only fd for EOF.
    execute(
        r#"#type PathBuf : Type[0] { path : ArrayVL u8 -> i32 -> PathBuf, }
        #fn run : i32 #with IO {
        #let path = arrayvl_new u8 10i32;
        #let path = array_set path 0i32 47u8; #let path = array_set path 1i32 100u8;
        #let path = array_set path 2i32 101u8; #let path = array_set path 3i32 118u8;
        #let path = array_set path 4i32 47u8; #let path = array_set path 5i32 110u8;
        #let path = array_set path 6i32 117u8; #let path = array_set path 7i32 108u8;
        #let path = array_set path 8i32 108u8;
        #let (path, fd) <- checked_open (PathBuf::path path 9i32) 1i32 0i32;
        #let (fd, descriptor_code) = file_descriptor_code fd;
        #let opened = i32_gte (descriptor_code) 0i32;
        #let a = arrayvl_new u8 2i32;
        #let a = array_set a 0i32 37u8;
        #let (fd, a, code) <- IO::sys_read fd a 1i32;
        #let (fd, a, count) <- IO::sys_write fd a 0i32;
        #let _ <- IO::sys_close fd;
        #let (path, fd) <- checked_open path 0i32 0i32;
        #let (fd, descriptor_code) = file_descriptor_code fd;
        #let opened = bool_and opened (i32_gte (descriptor_code) 0i32);
        #let (fd, a, eof) <- IO::sys_read fd a 1i32;
        #let _ <- IO::sys_close fd;
        #let _ : () = #match path { PathBuf::path path n => array_free path, };
        #let (a, byte) = array_get a 0i32;
        #let _ : () = array_free a;
        #let good = bool_and opened (i32_eq (i32_from_u8 byte) 37i32);
        #let good = bool_and good (i32_eq code -9i32);
        #let good = bool_and good (bool_and (i32_eq count 0i32) (i32_eq eof 0i32));
        #if good { 37i32 } #else { 1i32 }
    }"#,
        37,
    );
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_open_preserves_path_owner_and_descriptor_identity() {
    execute(
        r#"#type PathBuf : Type[0] { path : ArrayVL u8 -> i32 -> PathBuf, }
        #fn run : i32 #with IO {
            #let a = arrayvl_new u8 12i32;
            #let a = array_set a 0i32 47u8; #let a = array_set a 1i32 100u8;
            #let a = array_set a 2i32 101u8; #let a = array_set a 3i32 118u8;
            #let a = array_set a 4i32 47u8; #let a = array_set a 5i32 110u8;
            #let a = array_set a 6i32 117u8; #let a = array_set a 7i32 108u8;
            #let a = array_set a 8i32 108u8;
            #let (path, fd) <- checked_open (PathBuf::path a 9i32) 0i32 0i32;
            #let (fd, descriptor_code) = file_descriptor_code fd;
            #let code = descriptor_code;
            #let _ : () = #match path { PathBuf::path a n => array_free a, };
            #let a = arrayvl_new u8 1i32;
            #let (fd, a, n) <- IO::sys_read fd a 1i32;
            #let _ <- IO::sys_close fd;
            #let _ : () = array_free a;
            #if bool_and (i32_gte code 0i32) (i32_eq n 0i32) { 37i32 } #else { 1i32 }
        }"#,
        37,
    );
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_exit_terminates_one_branch_without_generating_a_fake_value() {
    let module = execute(
        r#"#fn run : i32 #with IO {
        #if true { #let _ : () <- IO::sys_exit 37i32; () } #else { 1i32 }
    }"#,
        37,
    );
    assert!(
        module
            .module
            .functions
            .iter()
            .flat_map(|f| &f.blocks)
            .any(|b| matches!(b.terminator, Some(c::Terminator::NonReturning { .. })))
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn actual_standard_string_loops_generate_ssa_without_library_name_shortcuts() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../tests/testcases/std-safetensors-batch");
    let neco_rs_parser::ParsedRoot::Package(mut package) =
        neco_rs_parser::parse_root(root).unwrap()
    else {
        panic!()
    };
    let source = r#"#fn run : i32 {
        #let s = std_core::string::string_from_static "abc%xyz";
        #let p = std_core::string::string_from_static "%x";
        #let (s, p, mark) = std_core::string::mark_string_starts_with_at s 3i32 p;
        #let (s, index) = std_core::string::string_scan_u8 s 0i32 37u8;
        #let (s, part) = std_core::string::string_substring s 3i32 5i32;
        #let (part, p, equal) = std_core::string::mark_string_eq part p;
        std_core::string::string_free s; std_core::string::string_free part; std_core::string::string_free p;
        #if bool_and (i32_eq mark 1i32) (bool_and (i32_eq index 3i32) (i32_eq equal 1i32)) { 37i32 } #else { 1i32 }
    }"#;
    package.source_files[0].append_source(source).unwrap();
    let packages = crate::lowering::package::collect_owned_packages(&package, None).unwrap();
    let symbols = crate::lowering::symbol::SymbolTable::build(&packages);
    let declarations =
        crate::lowering::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    let module = declarations
        .validate()
        .map(ValidatedSource)
        .unwrap()
        .lower_to_ssa("run")
        .unwrap();
    assert!(module.module.functions.len() > 10);
    execute_module(module, source, 37);
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn nested_linear_pattern_mismatch_transfers_the_original_owner() {
    execute(
        r#"#type Inner : Type[0] { no : ArrayVL i32 -> Inner, yes : ArrayVL i32 -> Inner, }
        #type Outer : Type[0] { outer : i32 -> Inner -> Outer, }
        #fn run : i32 {
            #let a = arrayvl_new i32 1i32; #let a = array_set a 0i32 37i32;
            #let value = Outer::outer 4i32 (Inner::no a);
            #match value {
                Outer::outer n Inner::yes a => { #let _ : () = array_free a; n },
                Outer::outer _ Inner::no a => { #let (a, n) = array_get a 0i32; array_free a; n },
            }
        }"#,
        37,
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn actual_json_parser_repeated_calls_execute_source_generated_ssa() {
    let source = r#"#fn run : i32 {
        #let first = std_core::string::string_from_static "[37]";
        #let (first, parsed) = std_json::json_parse first;
        #let success = #match parsed { Result::ok _ _ _ => true, Result::err _ _ _ => false, };
        std_core::string::string_free first;
        #let second = std_core::string::string_from_static "{bad}";
        #let (second, parsed) = std_json::json_parse second;
        #let failure = #match parsed { Result::ok _ _ _ => false, Result::err _ _ _ => true, };
        std_core::string::string_free second;
        #if bool_and success failure { 37i32 } #else { 1i32 }
    }"#;
    execute_module(standard(source), source, 37);
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_argv_copy_and_native_image_support_both_startup_modes() {
    use std::os::unix::fs::PermissionsExt;
    let source = r#"#fn run : i32 #with IO {
        #let n : i32 <- IO::argc ();
        #let s : String <- IO::arg 1i32;
        #let (s, length) = std_core::string::string_len s;
        #let (s, byte) = std_core::string::string_get_u8 s 0i32;
        std_core::string::string_free s;
        #if bool_and (i32_eq n 2i32) (bool_and (i32_eq length 8192i32) (u8_eq byte 37u8)) { 37i32 } #else { 1i32 }
    }"#;
    let module = standard(source);
    let token = c::verify(&module.module).unwrap();
    for abi in [
        crate::codegen::EntryAbi::KernelStart,
        crate::codegen::EntryAbi::LibcMain,
    ] {
        let image =
            crate::codegen::common_ir::image(&token, module.entry, &module.data, abi).unwrap();
        assert!(image.requires_argv);
        let bytes = match abi {
            crate::codegen::EntryAbi::KernelStart => {
                crate::codegen::common_ir::executable_with_data(&token, module.entry, &module.data)
                    .unwrap()
                    .to_bytes()
                    .unwrap()
            }
            crate::codegen::EntryAbi::LibcMain => {
                crate::native_linker::emit_linux_x86_64_libc_start_executable(
                    &image,
                    &["libm.so.6".into()],
                )
                .unwrap()
            }
        };
        let dir =
            std::env::temp_dir().join(format!("source-ssa-argv-{}-{abi:?}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let path = dir.join("run");
        std::fs::write(&path, bytes).unwrap();
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
        let output = command_output(std::process::Command::new(&path).arg("%".repeat(8192)));
        assert_eq!(output.status.code(), Some(37), "{abi:?}: {output:?}");
        let output = command_output(&mut std::process::Command::new(&path));
        assert_eq!(output.status.code(), Some(101));
        std::fs::remove_dir_all(dir).unwrap();
    }
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn nested_source_exit_returns_from_libc_main() {
    use std::os::unix::fs::PermissionsExt;
    let module = lower(
        r#"#fn exit : (n : i32) -> i32 #with IO { #let _ : () <- IO::sys_exit n; () }
        #fn run : i32 #with IO { #let n : i32 <- exit 37i32; i32_add n 1i32 }"#,
    )
    .unwrap();
    let token = c::verify(&module.module).unwrap();
    let image = crate::codegen::common_ir::image(
        &token,
        module.entry,
        &module.data,
        crate::codegen::EntryAbi::LibcMain,
    )
    .unwrap();
    let bytes = crate::native_linker::emit_linux_x86_64_libc_start_executable(&image, &[]).unwrap();
    let path = std::env::temp_dir().join(format!("source-ssa-exit-{}.elf", std::process::id()));
    std::fs::write(&path, bytes).unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    let output = command_output(&mut std::process::Command::new(&path));
    std::fs::remove_file(path).unwrap();
    assert_eq!(output.status.code(), Some(37), "{output:?}");
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn scalar_cfg_results_use_the_checked_public_pipeline() {
    use std::os::unix::fs::PermissionsExt;
    for (label, source) in [
        (
            "recursion",
            "#fn sum : (n : i32) -> i32 { #if i32_eq n 0i32 { 0i32 } #else { i32_add n (sum (i32_sub n 1i32)) } } #fn run : i32 { i32_add (sum 7i32) 9i32 }",
        ),
        (
            "parallel",
            "#fn run : i32 { #loop (n : i32 = 0i32) (a : i32 = 7i32) (b : i32 = 30i32) { #if i32_eq n 3i32 { #break (i32_add a b); }; #continue (i32_add n 1i32) b a; } }",
        ),
        (
            "snapshot",
            "#fn run : i32 { #let (a, b) = #loop (n : i32 = 0i32) (a : i32 = 7i32) (b : i32 = 30i32) { #let snapshot = a; #if i32_eq n 2i32 { #break (snapshot, b); }; #continue (i32_add n 1i32) b snapshot; }; i32_add a b }",
        ),
    ] {
        let source = source.replace("#fn run : i32", "#fn sample : (unit : ()) -> i32");
        let source = format!("{source} #fn run : i32 {{ sample () }}");
        execute(&source, 37);
        let public_package = package(&format!(
            "{source} #entrypoint main; #fn main : () #with IO {{ #let n = sample (); #let _ : () <- IO::sys_exit n; () }}"
        ));
        let bytes = normal_package_bytes(&public_package).unwrap();
        let path = std::env::temp_dir().join(format!(
            "source-ssa-compare-{}-{label}.elf",
            std::process::id()
        ));
        std::fs::write(&path, bytes).unwrap();
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
        let output = command_output(&mut std::process::Command::new(&path));
        std::fs::remove_file(path).unwrap();
        assert_eq!(output.status.code(), Some(37), "{label}: {output:?}");
    }
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_owned_rc_and_array_cleanup_is_measured_and_every_allocation_can_fail() {
    use std::{os::unix::fs::PermissionsExt, process::Command};
    let source = r#"#fn run : i32 {
        #let a = arrayvl_new i32 1i32; #let a = array_set a 0i32 37i32;
        #let r = rc_new i32 37i32; #let (r, s) = rc_share i32 r;
        #let (r, n) = rc_read i32 r; rc_release i32 r; rc_release i32 s;
        #let (a, b) = array_clone a; #let b = arrayvl_resize b 2i32;
        #let (b, m) = array_get b 0i32; array_free a; array_free b;
        i32_div (i32_add n m) 2i32
    }"#;
    let module = lower(source).unwrap();
    let token = c::verify(&module.module).unwrap();
    let bytes = crate::codegen::common_ir::executable_with_data(&token, module.entry, &module.data)
        .unwrap()
        .to_bytes()
        .unwrap();
    let dir = std::env::temp_dir().join(format!(
        "source-ssa-trace-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir(&dir).unwrap();
    let path = dir.join("run");
    std::fs::write(&path, bytes).unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    for fail in 0..=4 {
        let output = command_output(
            Command::new("python3")
                .arg(
                    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                        .join("../../tests/testcases/owned-memory/trace.py"),
                )
                .arg(&path)
                .arg(fail.to_string())
                .arg(if fail == 2 { "1" } else { "0" }),
        );
        assert!(output.status.success(), "{output:?}");
        let text = String::from_utf8(output.stdout).unwrap();
        eprintln!("source SSA allocation failure {fail}: {text}");
        if fail == 0 {
            assert!(text.contains("\"allocations\": 4"));
            assert!(text.contains("\"frees\": 4"));
            assert!(text.contains("\"live\": 0"));
            assert!(text.contains("\"exit\": 37"));
        } else {
            assert!(text.contains(if fail == 2 {
                "\"exit\": 101"
            } else {
                "\"signal\": 4"
            }));
            assert!(text.contains(&format!("\"attempts\": {fail}")));
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_panic_keeps_message_bytes_and_returns_101_in_both_startup_modes() {
    use std::{os::unix::fs::PermissionsExt, process::Command};
    for owned in [false, true] {
        let argument = if owned {
            "std_core::string::string_from_static \"panic-ssa\\n\""
        } else {
            "\"panic-ssa\\n\""
        };
        let source =
            format!("#fn run : i32 #with IO {{ #let _ : () <- IO::panic ({argument}); () }}");
        let module = if owned {
            standard(&source)
        } else {
            lower(&source).unwrap()
        };
        let token = c::verify(&module.module).unwrap();
        for abi in [
            crate::codegen::EntryAbi::KernelStart,
            crate::codegen::EntryAbi::LibcMain,
        ] {
            let image =
                crate::codegen::common_ir::image(&token, module.entry, &module.data, abi).unwrap();
            let bytes = match abi {
                crate::codegen::EntryAbi::KernelStart => {
                    crate::codegen::common_ir::executable_with_data(
                        &token,
                        module.entry,
                        &module.data,
                    )
                    .unwrap()
                    .to_bytes()
                    .unwrap()
                }
                crate::codegen::EntryAbi::LibcMain => {
                    crate::native_linker::emit_linux_x86_64_libc_start_executable(&image, &[])
                        .unwrap()
                }
            };
            let path = std::env::temp_dir().join(format!(
                "source-ssa-panic-{}-{owned}-{abi:?}.elf",
                std::process::id()
            ));
            std::fs::write(&path, bytes).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            let output = command_output(&mut Command::new(&path));
            std::fs::remove_file(path).unwrap();
            assert_eq!(output.status.code(), Some(101), "{output:?}");
            assert_eq!(output.stderr, b"panic-ssa\n");
        }
    }
}

#[test]
fn source_dump_and_artifacts_do_not_expose_nondeterministic_registry_brands() {
    let source = "#type Wrapped : Type[0] { value : i32 -> Wrapped, } #fn identity : (T : Type[0]) -> (x : T) -> T { x } #fn run : i32 { #match identity Wrapped (Wrapped::value 37i32) { Wrapped::value n => n, } }";
    let a = lower(source).unwrap();
    let b = lower(source).unwrap();
    assert_eq!(
        c::verify(&a.module).unwrap().dump(),
        c::verify(&b.module).unwrap().dump()
    );
    assert_eq!(a.data.entries(), b.data.entries());
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn unit_source_entry_has_a_typed_i32_artifact_wrapper() {
    execute("#fn run : () #with IO { () }", 0);
    execute(
        "#fn run : () #with IO { #let _ : () <- IO::sys_exit 37i32; () }",
        37,
    );
}
