use super::*;

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_package_initializes_copy_imports_once_and_passes_dynamic_captures() {
    let source = "#use source_ssa::seed; #use source_ssa::unused;
        #entrypoint main;
        #fn seed : i32 { #let a = arrayvl_new i32 1i32; array_free a; 37i32 }
        #fn unused : i32 { #let a = arrayvl_new i32 1i32; array_free a; 0i32 }
        #fn read : (u : ()) -> i32 { seed }
        #fn relay : (u : ()) -> i32 { read () }
        #fn main : () #with IO {
            #let first = relay (); #let seed = 9i32; #let second = relay ();
            #let _ : () <- IO::sys_exit (i32_add first second); ()
        }";
    let p = package(source);
    use std::os::unix::fs::PermissionsExt;
    let m = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap();
    let trace_path =
        std::env::temp_dir().join(format!("neco-source-init-new-{}.elf", std::process::id()));
    let elf = crate::codegen::common_ir::executable_with_data(
        &c::verify(&m.module).unwrap(),
        m.entry,
        &m.data,
    )
    .unwrap()
    .to_bytes()
    .unwrap();
    std::fs::write(&trace_path, elf).unwrap();
    std::fs::set_permissions(&trace_path, std::fs::Permissions::from_mode(0o755)).unwrap();
    for fail in 0..=2 {
        let observed = std::process::Command::new("python3")
            .arg(
                PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                    .join("../../tests/testcases/owned-memory/trace.py"),
            )
            .arg(&trace_path)
            .arg(fail.to_string())
            .arg("0")
            .output()
            .unwrap();
        assert!(
            observed.status.success(),
            "{}",
            String::from_utf8_lossy(&observed.stderr)
        );
        let observed = String::from_utf8(observed.stdout).unwrap();
        eprintln!("source import initialization fail={fail}: {observed}");
        if fail == 0 {
            for expected in [
                "\"allocations\": 2",
                "\"frees\": 2",
                "\"live\": 0",
                "\"exit\": 46",
            ] {
                assert!(observed.contains(expected), "{observed}");
            }
        } else {
            assert!(observed.contains("\"signal\": 4"), "{observed}");
            assert!(observed.contains("\"live\": 0"), "{observed}");
        }
    }
    std::fs::remove_file(trace_path).unwrap();
    let m = execute_module(m, source, 46);
    // Two initializers execute; references/read/relay have no allocation.
    let dump = c::verify(&m.module).unwrap().dump();
    assert!(dump.contains("source_ssa::read"));
    for f in &m.module.functions {
        if f.name.starts_with("source_ssa::relay") || f.name.starts_with("source_ssa::read") {
            assert_eq!(f.signature.parameters.len(), 2);
        }
    }
}

#[test]
fn source_package_keeps_entry_and_control_rejections() {
    for (source, expected) in [
        ("#fn main : () { () }", "missing #entrypoint"),
        (
            "#entrypoint main; #fn main : i32 { 0i32 }",
            "result type `()`",
        ),
        (
            "#entrypoint main; #fn main : () { #loop { #break; #let x = 1i32; }; () }",
            "statements after loop control",
        ),
        (
            "#entrypoint main; #fn main : () #with IO { #let _ : () <- IO::sys_exit 1i32; #let x = 2i32; () }",
            "statements after `IO::sys_exit`",
        ),
        (
            "#entrypoint main; #fn main : () #with IO { { #let _ : () <- IO::sys_exit 1i32; }; #let x = 2i32; () }",
            "statements after `IO::sys_exit`",
        ),
        (
            "#entrypoint main; #fn main : () { #loop { 1i32 }; () }",
            "tail expressions in `#loop`",
        ),
        (
            "#use absent::value; #entrypoint main; #fn value : i32 { 37i32 } #fn main : () { () }",
            "unknown package-qualified use",
        ),
    ] {
        let p = package(source);
        let new = crate::compiler_pipeline::lower_package_to_ssa(&p).err().unwrap();
        assert!(new.to_string().contains(expected), "{new}");
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_metadata_results_remain_frontend_values_and_effects_execute() {
    let source = "#entrypoint main;
        #fn meta : (T : Type[0]) -> Type[0] {
            #let a = arrayvl_new i32 1i32; array_free a;
            #let alias = T; alias
        }
        #fn relay : (T : Type[0]) -> Type[0] { meta T }
        #fn main : () #with IO { #let a = relay i32; #let b = relay f32; #let _ : () <- IO::sys_exit 37i32; () }";
    let p = package(source);
    let m = execute_module(
        crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap(),
        source,
        37,
    );
    assert_eq!(
        m.module
            .functions
            .iter()
            .filter(|f| f.name.starts_with("source_ssa::meta"))
            .count(),
        2
    );
    for f in m.module.functions.iter().filter(|f| {
        f.name.starts_with("source_ssa::meta") || f.name.starts_with("source_ssa::relay")
    }) {
        assert!(f.signature.parameters.is_empty());
        assert_eq!(m.module.types[f.signature.result.0], c::Type::Unit);
    }
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_bare_struct_with_unused_kind_parameters_keeps_nominal_identity() {
    let source = "#struct Box : (T : Type[0]) -> Type[0] { x : i32, }
        #entrypoint main; #fn main : () #with IO { #let box = Box { x = 37i32 }; #let _ : () <- IO::sys_exit box.x; () }";
    let p = package(source);
    let m = execute_module(
        crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap(),
        source,
        37,
    );
    assert!(
        m.module
            .types
            .iter()
            .any(|t| matches!(t,c::Type::Struct{name,..} if name=="source_ssa::Box"))
    );
}

#[test]
fn source_growing_function_specialization_is_rejected_without_a_count_limit() {
    let error = lower("#fn grow : (T : Type[0]) -> (u : ()) -> i32 { grow (T,T) () } #fn run : i32 { grow i32 () }").err().unwrap();
    assert!(
        error
            .to_string()
            .contains("non-finite function specialization expansion"),
        "{error}"
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_unused_scalar_definitions_and_import_tails_remain_deferred() {
    for source in [
        "#entrypoint main; #fn main : () #with IO { #let n = i32_div 1i32 0i32; #let _ : () <- IO::sys_exit 37i32; () }",
        "#use source_ssa::seed; #entrypoint main; #fn seed : i32 { #let a = arrayvl_new i32 1i32; array_free a; i32_div 1i32 0i32 } #fn main : () #with IO { #let _ : () <- IO::sys_exit 37i32; () }",
        "#entrypoint main; #fn main : () #with IO { #let x = 7i32; #let n = i32_add x 30i32; #let x = 0i32; #let _ : () <- IO::sys_exit n; () }",
    ] {
        let p = package(source);
        execute_module(
            crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap(),
            source,
            37,
        );
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_package_artifact_uses_manifest_startup_and_sonames() {
    use std::os::unix::fs::PermissionsExt;
    let source = "#entrypoint main; #fn stop : (u : ()) -> () #with IO { #let _ : () <- IO::sys_exit 37i32; () } #fn main : () #with IO { #let _ : () <- stop (); () }";
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let mut p = package(source);
        p.manifest.native_link_mode = mode;
        if mode == NativeLinkMode::LibcStart {
            p.manifest.native_libraries = vec!["m".into()];
        }
        let m = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap();
        let bytes = m.package_elf(&p.manifest).unwrap();
        if mode == NativeLinkMode::LibcStart {
            assert!(bytes.windows(b"libm.so.6".len()).any(|w| w == b"libm.so.6"));
        }
        let path = std::env::temp_dir().join(format!(
            "neco-source-package-artifact-{mode:?}-{}.elf",
            std::process::id()
        ));
        std::fs::write(&path, bytes).unwrap();
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
        assert_eq!(crate::run_output(&path).unwrap(), 37);
        std::fs::remove_file(path).unwrap();
    }
}

#[test]
fn source_infinite_loop_does_not_narrow_acceptance_of_following_syntax() {
    let p = package("#entrypoint main; #fn main : () { #loop { }; #let unused = 37i32; () }");
    let m = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap();
    c::verify_owned(&m.module).unwrap();
    assert!(m.module.functions.iter().any(|f| {
        f.blocks
            .iter()
            .any(|b| matches!(b.terminator, Some(c::Terminator::Br(_))))
    }));
}

#[test]
fn source_constant_type_reset_closes_a_finite_specialization_graph() {
    let m=lower("#fn stable : (T : Type[0]) -> (u : ()) -> i32 { stable (i32,i32) () } #fn run : i32 { stable i32 () }").unwrap();
    c::verify_owned(&m.module).unwrap();
    assert_eq!(m.module.functions.len(), 3);
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_pure_function_tail_and_unselected_capture_keep_their_evaluation_phase() {
    for source in [
        "#entrypoint main; #fn value : (u : ()) -> i32 { #let a = arrayvl_new i32 1i32; array_free a; i32_div 1i32 0i32 } #fn main : () #with IO { #let n = value (); #let _ : () <- IO::sys_exit 37i32; () }",
        "#use source_ssa::seed; #entrypoint main; #fn seed : i32 { i32_div 1i32 0i32 } #fn choose : (u : ()) -> i32 { #if false { seed } #else { 37i32 } } #fn main : () #with IO { #let _ : () <- IO::sys_exit (choose ()); () }",
        "#use source_ssa::seed; #entrypoint main; #fn seed : i32 { i32_div 1i32 0i32 } #fn choose : (u : ()) -> i32 #with IO { #if false { seed } #else { 37i32 } } #fn main : () #with IO { #let n : i32 <- choose (); #let _ : () <- IO::sys_exit n; () }",
        "#entrypoint main; #fn ignore : (x : i32) -> i32 { 37i32 } #fn main : () #with IO { #let _ : () <- IO::sys_exit (ignore (i32_div 1i32 0i32)); () }",
    ] {
        let p = package(source);
        execute_module(
            crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap(),
            source,
            37,
        );
    }
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_metadata_import_stays_frontend_only_and_initializes_effects() {
    let source = "#use source_ssa::seed; #entrypoint main; #fn meta : (T : Type[0]) -> Type[0] { T } #fn seed : Type[0] { #let a = arrayvl_new i32 1i32; array_free a; meta i32 } #fn main : () #with IO { #let value = seed; #let _ : () <- IO::sys_exit 37i32; () }";
    let p = package(source);
    execute_module(
        crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap(),
        source,
        37,
    );
}
#[test]
fn source_later_import_is_not_visible_during_an_earlier_initializer() {
    let p = package(
        "#use source_ssa::first; #use source_ssa::later; #entrypoint main; #fn first : i32 { later } #fn later : i32 { 37i32 } #fn main : () { () }",
    );
    let error = crate::compiler_pipeline::lower_package_to_ssa(&p).err().unwrap();
    assert!(
        error.to_string().contains("uninitialized imported binding"),
        "{error}"
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_metadata_structs_keep_source_fields_and_erase_runtime_metadata() {
    for (label, source) in [
        (
            "literal",
            "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #entrypoint main; #fn main : () #with IO { #let info = Info { kind = meta i32, value = 37i32 }; #let _ : () <- IO::sys_exit info.value; () }",
        ),
        (
            "callee",
            "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #fn keep : (info : Info) -> Info { info } #fn read : (info : Info) -> i32 { info.value } #entrypoint main; #fn main : () #with IO { #let info = keep (Info { value = 37i32, kind = meta i32 }); #let _ : () <- IO::sys_exit (read info); () }",
        ),
        (
            "nested",
            "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #struct Outer : Type[0] { inner : Info, other : i32, } #entrypoint main; #fn main : () #with IO { #let outer = Outer { other = 0i32, inner = Info { kind = meta i32, value = 37i32 } }; #let _ : () <- IO::sys_exit outer.inner.value; () }",
        ),
        (
            "unused-field",
            "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #entrypoint main; #fn main : () #with IO { #let info = Info { kind = meta i32, value = i32_div 1i32 0i32 }; #let _ : () <- IO::sys_exit 37i32; () }",
        ),
        (
            "linear-field",
            "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #struct Owned : Type[0] { kind : Type[0], values : ArrayVL i32, } #entrypoint main; #fn main : () #with IO { #let Owned { kind = k, values = a } = Owned { kind = meta i32, values = arrayvl_new i32 1i32 }; #let a = array_set a 0i32 37i32; #let (a,n) = array_get a 0i32; array_free a; #let info = Info { kind = k, value = n }; #let _ : () <- IO::sys_exit info.value; () }",
        ),
        (
            "import-capture",
            "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #use source_ssa::seed; #fn seed : Info { Info { kind = meta i32, value = 37i32 } } #fn read : (u : ()) -> i32 { seed.value } #entrypoint main; #fn main : () #with IO { #let _ : () <- IO::sys_exit (read ()); () }",
        ),
        (
            "metadata-projection",
            "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #fn kind : (info : Info) -> Type[0] { info.kind } #entrypoint main; #fn main : () #with IO { #let info = Info { kind = meta i32, value = 37i32 }; #let T = kind info; #let _ : () <- IO::sys_exit info.value; () }",
        ),
        (
            "destructure",
            "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #entrypoint main; #fn main : () #with IO { #let Info { kind = k, value = n } = Info { kind = meta i32, value = 37i32 }; #let _ : () <- IO::sys_exit n; () }",
        ),
    ] {
        let p = package(source);
        let module =
            crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap_or_else(|e| panic!("{label}: {e}"));
        let module = execute_module(module, source, 37);
        let info = module
            .module
            .types
            .iter()
            .find(|ty| matches!(ty,c::Type::Struct{name,..} if name=="source_ssa::Info"))
            .unwrap();
        let c::Type::Struct { fields, .. } = info else {
            unreachable!()
        };
        assert_eq!(fields.len(), 1);
        assert_eq!(module.module.types[fields[0].0], c::Type::I32);
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_struct_scalar_fields_follow_projection_demand() {
    for source in [
        "#struct Pair : Type[0] { good : i32, bad : i32, } #entrypoint main; #fn main : () #with IO { #let pair = Pair { good = 37i32, bad = i32_div 1i32 0i32 }; #let _ : () <- IO::sys_exit pair.good; () }",
        "#struct Pair : Type[0] { good : i32, bad : i32, } #fn make : (u : ()) -> Pair { Pair { good = 37i32, bad = i32_div 1i32 0i32 } } #entrypoint main; #fn main : () #with IO { #let pair = make (); #let unused = pair.bad; #let _ : () <- IO::sys_exit pair.good; () }",
    ] {
        let p = package(source);

        execute_module(
            crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap(),
            source,
            37,
        );
    }
}

#[test]
#[ignore = "extended input/fault syscall matrix"]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_safetensors_batch_input_and_fault_contracts() {
    use std::{os::unix::fs::PermissionsExt, process::Command};
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases");
    let neco_rs_parser::ParsedRoot::Package(p) =
        neco_rs_parser::parse_root(root.join("std-safetensors-batch-trace")).unwrap()
    else {
        panic!()
    };
    let new = normal_package_bytes(&p).unwrap();
    let dir = std::env::temp_dir().join(format!(
        "neco-source-batch-contracts-{}",
        std::process::id()
    ));
    std::fs::create_dir(&dir).unwrap();
    let header=br#"{"b":{"dtype":"F32","shape":[1],"data_offsets":[8,12]},"empty":{"dtype":"F32","shape":[0],"data_offsets":[12,12]},"a":{"dtype":"F32","shape":[1,2],"data_offsets":[0,8]}}"#;
    let mut bytes = (header.len() as u64).to_le_bytes().to_vec();
    bytes.extend_from_slice(header);
    for value in [1.0f32, -2.5, 3.0] {
        bytes.extend_from_slice(&value.to_le_bytes());
    }
    for (name, elf) in [("checked", new)] {
        let binary = dir.join(name);
        std::fs::write(&binary, elf).unwrap();
        std::fs::set_permissions(&binary, std::fs::Permissions::from_mode(0o755)).unwrap();
        let mut baseline = None;
        for (input, fail_after, expected) in [
            (bytes.clone(), -1, 42),
            (bytes.clone(), 6, 63),
            (bytes.clone(), 12, 63),
            (bytes[..bytes.len() - 1].to_vec(), -1, 61),
            (
                {
                    let mut input = bytes.clone();
                    input.push(0);
                    input
                },
                -1,
                62,
            ),
        ] {
            std::fs::write(dir.join("fixture.safetensors"), input).unwrap();
            let output = command_output(
                Command::new("python3")
                    .arg(root.join("std-safetensors-batch/trace.py"))
                    .arg(&binary)
                    .arg((8 + header.len()).to_string())
                    .arg("3")
                    .arg(fail_after.to_string())
                    .arg(expected.to_string())
                    .current_dir(&dir),
            );
            assert!(
                output.status.success(),
                "{name} fail_after={fail_after}: {}",
                String::from_utf8_lossy(&output.stderr)
            );
            let record = String::from_utf8(output.stdout).unwrap();
            eprintln!("SOURCE BATCH {name} fail_after={fail_after} {record}");
            let histogram = record.lines().nth(1).unwrap().to_owned();
            if let Some(baseline) = baseline.as_ref() {
                assert_eq!(&histogram, baseline, "{name} retains resources after fault");
            } else {
                baseline = Some(histogram);
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn source_package_rejects_io_recursion_and_breakless_value_loops() {
    for source in [
        "#fn spin : (u : ()) -> i32 { #loop { } } #entrypoint main; #fn main : () #with IO { #let _ : () <- IO::sys_exit (spin ()); () }",
        "#fn spin : (u : ()) -> i32 { { #loop { } } } #entrypoint main; #fn main : () #with IO { #let _ : () <- IO::sys_exit (spin ()); () }",
        "#fn repeat : (u : ()) -> () #with IO { repeat (); () } #entrypoint main; #fn main : () #with IO { repeat (); () }",
        "#fn first : (u : ()) -> () #with IO { second (); () } #fn second : (u : ()) -> () #with IO { first (); () } #entrypoint main; #fn main : () #with IO { first (); () }",
        "#fn value : (u : ()) -> i32 { 37i32 } #entrypoint main; #fn main : () { value (); () }",
        "#fn identity : (T : Type[0]) -> (x : T) -> T { x } #entrypoint main; #fn main : () { identity i32 37i32; () }",
        "#fn spin : (T : Type[0]) -> (u : ()) -> T { #loop { } } #entrypoint main; #fn main : () #with IO { #let _ : () <- IO::sys_exit (spin i32 ()); () }",
    ] {
        let p = package(source);
        assert!(
            crate::compiler_pipeline::lower_package_to_ssa(&p).is_err(),
            "new accepted: {source}"
        );
    }
    // No runtime validation of an uncalled declaration, and an infinite loop
    // statement does not erase the source type of its following scalar tail.
    for source in [
        "#fn unused : (u : ()) -> i32 { #loop { } } #entrypoint main; #fn main : () { () }",
        "#fn spin : (u : ()) -> i32 { #loop { }; 37i32 } #entrypoint main; #fn main : () #with IO { #let _ : () <- IO::sys_exit (spin ()); () }",
        "#fn spin : (u : ()) -> i32 { #loop { #loop { #break; }; #break 37i32; } } #entrypoint main; #fn main : () #with IO { #let _ : () <- IO::sys_exit (spin ()); () }",
        "#fn identity : (T : Type[0]) -> (x : T) -> T { x } #entrypoint main; #fn main : () { identity () (); () }",
        "#fn spin : (T : Type[0]) -> (u : ()) -> T { #loop { } } #entrypoint main; #fn main : () { #let u = spin () (); () }",
    ] {
        let p = package(source);
        assert!(
            crate::compiler_pipeline::lower_package_to_ssa(&p).is_ok(),
            "new rejected: {source}"
        );
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_io_statement_calls_omit_ignored_tails() {
    for source in [
        "#fn stop : (u : ()) -> () #with IO { #let _ : () <- IO::sys_exit 1i32; () } #fn outer : (u : ()) -> () #with IO { stop () } #entrypoint main; #fn main : () #with IO { outer (); #let _ : () <- IO::sys_exit 37i32; () }",
        "#fn repeat : (u : ()) -> () #with IO { repeat () } #entrypoint main; #fn main : () #with IO { repeat (); #let _ : () <- IO::sys_exit 37i32; () }",
        "#fn ignored : (u : ()) -> i32 #with IO { #loop { } } #entrypoint main; #fn main : () #with IO { ignored (); #let _ : () <- IO::sys_exit 37i32; () }",
        "#fn ghost : (T : Type[0]) -> (u : ()) -> () #with IO { ghost (T,T) () } #entrypoint main; #fn main : () #with IO { ghost i32 (); #let _ : () <- IO::sys_exit 37i32; () }",
    ] {
        let p = package(source);

        execute_module(
            crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap(),
            source,
            37,
        );
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_metadata_struct_field_effects_and_failures_are_measured() {
    use std::{os::unix::fs::PermissionsExt, process::Command};
    let source = "#fn meta : (T : Type[0]) -> Type[0] { #let a = arrayvl_new i32 2i32; array_free a; T } #fn value : (u : ()) -> i32 { #let a = arrayvl_new i32 1i32; #let (a,n) = array_len a; array_free a; i32_add n 36i32 } #struct Info : Type[0] { kind : Type[0], value : i32, } #entrypoint main; #fn main : () #with IO { #let info = Info { value = value (), kind = meta i32 }; #let _ : () <- IO::sys_exit info.value; () }";
    let p = package(source);
    let new = crate::compiler_pipeline::lower_package_to_ssa(&p)
        .unwrap()
        .package_elf(&p.manifest)
        .unwrap();
    let dir = std::env::temp_dir().join(format!("neco-meta-field-trace-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    for (name, bytes) in [("checked", new)] {
        let binary = dir.join(name);
        std::fs::write(&binary, bytes).unwrap();
        std::fs::set_permissions(&binary, std::fs::Permissions::from_mode(0o755)).unwrap();
        for fail in 0..=2 {
            let output = command_output(
                Command::new("python3")
                    .arg(
                        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                            .join("../../tests/testcases/owned-memory/trace.py"),
                    )
                    .arg(&binary)
                    .arg(fail.to_string()),
            );
            assert!(output.status.success(), "{name} {fail}: {output:?}");
            let record = String::from_utf8(output.stdout).unwrap();
            eprintln!("METADATA FIELD {name} fail={fail}: {record}");
            assert!(record.contains("\"live\": 0"), "{record}");
            if fail == 0 {
                assert!(record.contains("\"allocations\": 2"), "{record}");
                assert!(record.contains("\"frees\": 2"), "{record}");
                assert!(record.contains("\"exit\": 37"), "{record}");
            } else {
                assert!(record.contains("\"signal\": 4"), "{record}");
                assert!(
                    record.contains(&format!("\"attempts\": {fail}")),
                    "{record}"
                );
                assert!(
                    record.contains(&format!("\"frees\": {}", fail - 1)),
                    "{record}"
                );
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_struct_loop_state_materializes_initial_and_parallel_next_fields() {
    let source = "#struct Pair : Type[0] { x : i32, y : i32, } #entrypoint main; #fn main : () #with IO { #let n = #loop (pair : Pair = Pair { x = 7i32, y = 30i32 }) (i : i32 = 0i32) { #if i32_eq i 3i32 { #break (i32_add pair.x pair.y); }; #continue (Pair { x = pair.y, y = pair.x }) (i32_add i 1i32); }; #let _ : () <- IO::sys_exit n; () }";
    let p = package(source);

    execute_module(
        crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap(),
        source,
        37,
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_numeric_comparisons_accept_checked_pure_operands() {
    for (name, declaration, expression) in [
        (
            "bound-descriptor-code",
            "",
            "i32_gte (file_descriptor_code fd) 0i32",
        ),
        (
            "bound-descriptor-code-through-add",
            "",
            "i32_gte (i32_add (file_descriptor_code fd) 0i32) 0i32",
        ),
        (
            "scalar-function-in-comparison",
            "#fn code : (fd : StandardDescriptor) -> i32 { file_descriptor_code fd }",
            "i32_gte (source_ssa::code fd) 0i32",
        ),
        ("bound-scalar-comparison", "", "i32_gte code 0i32"),
    ] {
        let source = format!(
            "{declaration} #entrypoint main; #fn main : () #with IO {{ #let fd : StandardDescriptor <- IO::stdout; #let code = file_descriptor_code fd; #let opened = {expression}; #let _ : () <- IO::sys_exit (#if opened {{ 37i32 }} #else {{ 1i32 }}); () }}"
        );
        let p = package(&source);
        let new = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
        let result = source_audit_run(&new, &format!("position-{name}")).unwrap();
        assert_eq!(result.0.code(), Some(37), "{name}");
        assert!(result.1.is_empty() && result.2.is_empty());
    }
}

#[test]
#[ignore = "compile-only global host descriptor CUDA contract classification"]
fn source_global_host_descriptor_cuda_contract_observation() {
    let mut p = package(
        r#"
        #use source_ssa::seed;
        #fn seed : ArrayVL i32 { arrayvl_new i32 2i32 }
        #entrypoint main;
        #fn main : () #with IO {
            #let (status, device) <- IO::arrayvlptx_new i32 2i32;
            #let (host, device, status) <- IO::arrayvl_to_ptx seed device 2i32;
            #let _ : () <- IO::device_free device;
            array_free host;
            #let _ : () <- IO::sys_exit 37i32;
            ()
        }
    "#,
    );
    p.manifest.native_link_mode = NativeLinkMode::LibcStart;
    p.manifest.native_libraries = vec!["cuda".into()];
    let new = crate::compiler_pipeline::lower_package_to_ssa(&p).map(|_| ());
    assert!(new.is_ok());
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_stored_nested_owner_patterns_return_and_release_fields() {
    let declarations = "#type Bag : Type[0] { bag : Rc i32 -> Rc i32 -> Bag, } #type Outer : Type[0] { outer : Bag -> Outer, } #fn seed : Bag { Bag::bag (rc_new i32 37i32) (rc_new i32 5i32) }";
    let consume = "#let (a,x) = rc_read i32 a; #let (b,y) = rc_read i32 b; rc_release i32 a; rc_release i32 b; i32_add x y";
    for (name, imports, expression, helper) in [
        (
            "global",
            "#use source_ssa::seed;",
            "#let value = Outer::outer seed; #match value { Outer::outer Bag::bag a b => { CONSUME }, }",
            "",
        ),
        (
            "fresh",
            "",
            "#let value = Outer::outer (Bag::bag (rc_new i32 37i32) (rc_new i32 5i32)); #match value { Outer::outer Bag::bag a b => { CONSUME }, }",
            "",
        ),
        (
            "generic",
            "",
            "take Outer (Outer::outer (seed))",
            "#fn take : (T : Type[0]) -> (value : T) -> i32 { #match value { Outer::outer Bag::bag a b => { CONSUME }, } }",
        ),
    ] {
        let source = format!("{declarations} {imports} {helper} #entrypoint main; #fn main : () #with IO {{ #let n = {{ {expression} }}; #let _ : () <- IO::sys_exit n; () }}").replace("CONSUME", consume);
        let p = package(&source);
        if name == "generic" {
            // An unconstrained T is not the concrete Outer constructor type.
            // This source checker rejection is independent of runtime storage.
            let diagnostic = crate::compiler_pipeline::lower_package_to_ssa(&p)
                .err()
                .expect("unresolved generic pattern must fail source checking")
                .to_string();
            assert!(
                diagnostic == "ownership: constructor pattern mismatch",
                "{diagnostic}"
            );
        } else {
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
            let result = source_audit_run(&bytes, &format!("nested-owner-{name}")).unwrap();
            assert_eq!(result.0.code(), Some(42), "{name}");
            assert!(result.1.is_empty() && result.2.is_empty());
            use std::os::unix::fs::PermissionsExt;
            let dir = std::env::temp_dir()
                .join(format!("neco-nested-owner-{}-{name}", std::process::id()));
            std::fs::create_dir(&dir).unwrap();
            let executable = dir.join("program");
            std::fs::write(&executable, bytes).unwrap();
            std::fs::set_permissions(&executable, std::fs::Permissions::from_mode(0o755)).unwrap();
            let traced = command_output(
                std::process::Command::new("python3")
                    .arg(
                        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                            .join("../../tests/testcases/owned-memory/trace.py"),
                    )
                    .arg(&executable)
                    .arg("0")
                    .arg("0"),
            );
            assert!(traced.status.success(), "{name}: {traced:?}");
            let trace = String::from_utf8(traced.stdout).unwrap();
            for expected in [
                "\"exit\": 42",
                "\"allocations\": 4",
                "\"frees\": 4",
                "\"live\": 0",
            ] {
                assert!(trace.contains(expected), "{name}: {trace}");
            }
            eprintln!("NESTED OWNER {name}: {trace}");
            std::fs::remove_dir_all(dir).unwrap();
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_numeric_operands_keep_results_across_evaluation_positions() {
    let expressions = [
        "i32_gte (file_descriptor_code fd) 0i32",
        "i32_gte (i32_add (file_descriptor_code fd) 0i32) 0i32",
        "i32_gte (code fd) 0i32",
        "i32_gte code_value 0i32",
        "i32_gte (i32_add code_value 0i32) 0i32",
        "i32_gte (i32_from_i64 (i64_from_i32 code_value)) 0i32",
    ];
    for expression in expressions {
        for (position, body) in [
            (
                "binding",
                format!("#let ok = {expression}; #if ok {{ 37i32 }} #else {{ 1i32 }}"),
            ),
            (
                "condition",
                format!("#if {expression} {{ 37i32 }} #else {{ 1i32 }}"),
            ),
            ("argument", format!("pick ({expression})")),
            (
                "struct-field",
                format!("#let s = Flags {{ ok = {expression} }}; pick s.ok"),
            ),
            (
                "tuple-field",
                format!("#let (ok,n) = ({expression},37i32); #if ok {{ n }} #else {{ 1i32 }}"),
            ),
            (
                "bool-wrapper",
                format!(
                    "#let ok = bool_and true ({expression}); #if ok {{ 37i32 }} #else {{ 1i32 }}"
                ),
            ),
        ] {
            let source = format!(
                "#struct Flags : Type[0] {{ ok : bool, }} #fn code : (fd : StandardDescriptor) -> i32 {{ file_descriptor_code fd }} #fn pick : (ok : bool) -> i32 {{ #if ok {{ 37i32 }} #else {{ 1i32 }} }} #entrypoint main; #fn main : () #with IO {{ #let fd : StandardDescriptor <- IO::stdout; #let code_value = file_descriptor_code fd; #let n = {{ {body} }}; #let _ : () <- IO::sys_exit n; () }}"
            );
            let p = package(&source);
            let bytes =
                normal_package_bytes(&p).unwrap_or_else(|e| panic!("{position} {expression}: {e}"));
            let result = source_audit_run(&bytes, "position-matrix-driver").unwrap();
            assert_eq!(result.0.code(), Some(37), "{position} {expression}");
            assert!(result.1.is_empty() && result.2.is_empty());
        }
    }
}

#[test]
fn source_metadata_binding_matches_keep_frontend_values_and_effects() {
    for (name, body) in [
        ("scalar", "#match true { _ => T, }"),
        ("unused-trap", "#match (i32_div 1i32 0i32) { _ => T, }"),
        (
            "unused-bound-trap",
            "#let n = i32_div 1i32 0i32; #match n { value => T, }",
        ),
        ("type", "#match T { K => K, }"),
        ("grouped", "(#match T { K => (K), })"),
    ] {
        let source = format!(
            "#fn kind : (T : Type[0]) -> Type[0] {{ #let a = arrayvl_new i32 1i32; array_free a; {body} }} #entrypoint main; #fn main : () #with IO {{ #let k = kind i32; #let _ : () <- IO::sys_exit 37i32; () }}"
        );
        let p = package(&source);
        let new =
            crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap_or_else(|e| panic!("new {name}: {e}"));
        for function in new
            .module
            .functions
            .iter()
            .filter(|f| f.name.starts_with("source_ssa::kind"))
        {
            assert!(function.signature.parameters.is_empty());
            assert_eq!(new.module.types[function.signature.result.0], c::Type::Unit);
            assert!(
                function
                    .blocks
                    .iter()
                    .flat_map(|b| &b.instructions)
                    .any(|i| matches!(i.operation, c::Operation::Intrinsic { .. }))
            );
        }
        let new = new.package_elf(&p.manifest).unwrap();
        let new = source_audit_run(&new, &format!("metadata-bind-{name}-new")).unwrap();
        assert_eq!(new.0.code(), Some(37));
        assert!(new.1.is_empty() && new.2.is_empty());
    }
    let source = "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #entrypoint main; #fn main : () #with IO { #let info = Info { kind = meta i32, value = 37i32 }; #let n = #match info { value => value.value, }; #let _ : () <- IO::sys_exit n; () }";
    let p = package(source);
    let new = crate::compiler_pipeline::lower_package_to_ssa(&p)
        .unwrap()
        .package_elf(&p.manifest)
        .unwrap();
    assert_eq!(
        source_audit_run(&new, "metadata-struct-match-new")
            .unwrap()
            .0
            .code(),
        Some(37)
    );
}

#[test]
fn source_bare_function_results_and_import_lookup_execute() {
    for group in [false, true] {
        let expression = if group { "(zero)" } else { "zero" };
        let source = format!(
            "#fn zero : i32 {{ 37i32 }} #entrypoint main; #fn main : () #with IO {{ #let n = {expression}; #let _ : () <- IO::sys_exit n; () }}"
        );
        let p = package(&source);
        let bytes = normal_package_bytes(&p).unwrap();
        assert_eq!(
            source_audit_run(&bytes, "bare-function-direct")
                .unwrap()
                .0
                .code(),
            Some(37)
        );
        let p = package(&format!("#use source_ssa::zero; {source}"));
        let new = crate::compiler_pipeline::lower_package_to_ssa(&p)
            .unwrap()
            .package_elf(&p.manifest)
            .unwrap();
        assert_eq!(
            source_audit_run(&new, "bare-function-new")
                .unwrap()
                .0
                .code(),
            Some(37)
        );
    }
}

#[test]
fn source_metadata_match_demand_omits_unselected_specializations() {
    for body in [
        "#match true { _ => T, _ => kind (T,T), }",
        "#match T { K => K, _ => kind (T,T), }",
        "#match true { value => T, _ => #loop { }, }",
    ] {
        let source = format!(
            "#fn kind : (T : Type[0]) -> Type[0] {{ {body} }} #entrypoint main; #fn main : () #with IO {{ #let k = kind i32; #let _ : () <- IO::sys_exit 37i32; () }}"
        );
        let p = package(&source);
        assert!(
            crate::compiler_pipeline::lower_package_to_ssa(&p)
                .err()
                .unwrap()
                .to_string()
                .contains("unreachable match arm")
        );
    }
    for body in [
        "#match Mark::yes { Mark::yes => T, Mark::no => kind (T,T), }",
        "#match Mark::yes { Mark::yes => T, Mark::no => #loop { }, }",
    ] {
        let source = format!(
            "#type Mark : Type[0] {{ yes : Mark, no : Mark, }} #fn kind : (T : Type[0]) -> Type[0] {{ {body} }} #entrypoint main; #fn main : () #with IO {{ #let k = kind i32; #let _ : () <- IO::sys_exit 37i32; () }}"
        );
        let p = package(&source);
        let new = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap_or_else(|e| panic!("new: {e}"));
        assert_eq!(
            new.module
                .functions
                .iter()
                .filter(|f| f.name.starts_with("source_ssa::kind"))
                .count(),
            1
        );
        let new = new.package_elf(&p.manifest).unwrap();
        assert_eq!(
            source_audit_run(&new, "metadata-demand-new")
                .unwrap()
                .0
                .code(),
            Some(37)
        );
    }
}

#[test]
fn source_checked_statement_call_positions_execute() {
    for (name, declarations, body) in [
        ("bare-pure", "#fn noop : () { () }", "noop;"),
        ("bare-io", "#fn noop : () #with IO { () }", "noop;"),
        (
            "grouped-pure",
            "#fn noop : (u : ()) -> () { () }",
            "(noop ());",
        ),
        (
            "grouped-io",
            "#fn noop : (u : ()) -> () #with IO { () }",
            "(noop ());",
        ),
        (
            "direct-pure",
            "#fn noop : (u : ()) -> () { () }",
            "noop ();",
        ),
        (
            "direct-io",
            "#fn noop : (u : ()) -> () #with IO { () }",
            "noop ();",
        ),
        (
            "bound-grouped-pure",
            "#fn noop : (u : ()) -> () { () }",
            "#let x = (noop ());",
        ),
        (
            "bound-grouped-io",
            "#fn noop : (u : ()) -> () #with IO { () }",
            "#let x : () <- (noop ());",
        ),
    ] {
        let source = format!(
            "{declarations} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit 37i32; () }}"
        );
        let p = package(&source);
        let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
        let result = source_audit_run(&bytes, name).unwrap();
        assert_eq!(result.0.code(), Some(37), "{name}");
        assert!(result.1.is_empty() && result.2.is_empty());
    }
}

#[test]
#[ignore = "extended file/stdin/argv inputs in both startup modes"]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_runtime_file_stdin_and_argv_inputs_have_explicit_outputs() {
    use neco_rs_parser::{ParsedRoot, parse_root};
    use std::{
        io::Write,
        os::unix::fs::PermissionsExt,
        process::{Command, Stdio},
    };
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases");
    let dir = std::env::temp_dir().join(format!(
        "neco-source-input-matrix-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir(&dir).unwrap();
    for fixture in [
        "stdin-to-stdout",
        "open-read-close",
        "open-write-close",
        "cli-args",
    ] {
        let ParsedRoot::Package(p) = parse_root(root.join(fixture)).unwrap() else {
            panic!("fixture package");
        };
        let p = crate::cli::select_binary_from_package(p, &PathBuf::from(fixture)).unwrap();
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = p.clone();
            p.manifest.native_link_mode = mode;
            let new = normal_package_bytes(&p).unwrap();
            let mut binary_paths = Vec::new();
            {
                let (backend, bytes) = ("checked", new);
                let path = dir.join(format!("{fixture}-{mode:?}-{backend}"));
                std::fs::write(&path, bytes).unwrap();
                std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
                binary_paths.push(path);
            }
            for (case, data) in [
                ("empty", Vec::new()),
                ("empty-file", Vec::new()),
                ("short", b"input with argv and stdin\n".to_vec()),
                ("capacity", vec![b'x'; 128]),
                ("beyond-capacity", vec![b'y'; 257]),
            ] {
                if case == "empty-file" && !matches!(fixture, "open-read-close" | "cli-args") {
                    continue;
                }
                let mut records = Vec::new();
                for (backend, path) in binary_paths.iter().enumerate() {
                    let cwd = dir.join(format!("{fixture}-{mode:?}-{case}-{backend}"));
                    std::fs::create_dir(&cwd).unwrap();
                    if fixture == "open-read-close" && case != "empty" {
                        std::fs::write(cwd.join("message.txt"), &data).unwrap();
                    }
                    std::fs::write(cwd.join("input.txt"), &data).unwrap();
                    let mut command = Command::new(path);
                    command
                        .current_dir(&cwd)
                        .stdin(Stdio::piped())
                        .stdout(Stdio::piped())
                        .stderr(Stdio::piped());
                    if fixture == "cli-args" && case != "empty" {
                        command.args(["input.txt", "15"]);
                    }
                    let mut child = (0..20)
                        .find_map(|attempt| match command.spawn() {
                            Ok(child) => Some(child),
                            Err(e) if e.raw_os_error() == Some(26) && attempt < 19 => {
                                std::thread::sleep(std::time::Duration::from_millis(10));
                                None
                            }
                            Err(e) => panic!("input matrix ELF: {e}"),
                        })
                        .unwrap();
                    let mut stdin = child.stdin.take().unwrap();
                    if fixture == "stdin-to-stdout" {
                        stdin.write_all(&data).unwrap();
                    }
                    drop(stdin);
                    let output = child.wait_with_output().unwrap();
                    let file = if fixture == "open-write-close" {
                        Some(std::fs::read(cwd.join("created.txt")).unwrap())
                    } else {
                        None
                    };
                    let expected = match fixture {
                        "cli-args" if case != "empty" => 102,
                        "cli-args" => 101,
                        "open-read-close" if case == "empty" => 101,
                        _ => 0,
                    };
                    assert_eq!(
                        output.status.code(),
                        Some(expected),
                        "{fixture} {mode:?} {case} {backend}: {output:?}"
                    );
                    assert!(output.stderr.is_empty());
                    let capacity = match fixture {
                        "open-read-close" => 128,
                        "cli-args" => 64,
                        "stdin-to-stdout" => 1000,
                        _ => 0,
                    };
                    let expected_stdout = &data[..data.len().min(capacity)];
                    assert_eq!(output.stdout, expected_stdout, "{fixture} {mode:?} {case}");
                    if fixture == "open-write-close" {
                        assert_eq!(
                            file.as_deref(),
                            Some(b"open/write/close fixture\n".as_slice())
                        );
                    }
                    records.push((output.status, output.stdout, output.stderr, file));
                }
                eprintln!(
                    "INPUT CONTRACT {fixture} {mode:?} {case} exit={:?} stdout={} file={:?}",
                    records[0].0.code(),
                    records[0].1.len(),
                    records[0].3.as_ref().map(Vec::len)
                );
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn source_effectful_binding_positions_keep_existing_acceptance() {
    for (name, definitions, body) in [
        ("numeric-literal", "", "#let n : i32 <- 37i32;"),
        ("numeric-call", "", "#let n : i32 <- i32_add 37i32 0i32;"),
        (
            "grouped-numeric-call",
            "",
            "#let n : i32 <- (i32_add 37i32 0i32);",
        ),
        (
            "pure-call",
            "#fn get : (u : ()) -> i32 { 37i32 }",
            "#let n : i32 <- get ();",
        ),
        ("pure-block", "", "#let n : i32 <- { 37i32 };"),
        ("local", "", "#let x = 37i32; #let n : i32 <- x;"),
        (
            "import",
            "#use source_ssa::seed; #fn seed : i32 { 37i32 }",
            "#let n : i32 <- seed;",
        ),
        ("stdio", "", "#let fd : StandardDescriptor <- (IO::stdout);"),
    ] {
        let source = format!(
            "{definitions} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit 37i32; () }}"
        );
        let p = package(&source);
        let new = crate::compiler_pipeline::lower_package_to_ssa(&p).map(|_| ());
        let accepted = matches!(name, "pure-call" | "pure-block" | "stdio" | "import");
        assert_eq!(new.is_ok(), accepted, "{name}: {new:?}");
    }
}

#[test]
fn source_bool_binding_shadows_keep_lexical_values() {
    for (name, body) in [
        (
            "binding",
            "#let true = false; #let n = #if true { 1i32 } #else { 37i32 };",
        ),
        (
            "pattern",
            "#let n = #match false { true => #if true { 1i32 } #else { 37i32 }, };",
        ),
        ("parameter", "#let n = pick false;"),
        (
            "grouped-binding",
            "#let true = false; #let n = #if (true) { 1i32 } #else { 37i32 };",
        ),
        (
            "false-binding",
            "#let false = true; #let n = #if false { 37i32 } #else { 1i32 };",
        ),
        (
            "false-pattern",
            "#let n = #match true { false => #if false { 37i32 } #else { 1i32 }, };",
        ),
    ] {
        let source = format!(
            "#fn pick : (true : bool) -> i32 {{ #if true {{ 1i32 }} #else {{ 37i32 }} }} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit n; () }}"
        );
        let p = package(&source);
        let new =
            crate::compiler_pipeline::lower_package_to_ssa(&p).and_then(|m| m.package_elf(&p.manifest));
        let new = new.unwrap();
        let new = source_audit_run(&new, &format!("bool-shadow-{name}-new")).unwrap();
        assert_eq!(new.0.code(), Some(37));
        assert!(new.1.is_empty() && new.2.is_empty());
    }
}

#[test]
fn source_bool_named_imports_preserve_initialization_and_capture_phase() {
    for (name, definitions, body) in [
        (
            "root",
            "#use source_ssa::true; #fn true : bool { false }",
            "#let n = #if true { 1i32 } #else { 37i32 };",
        ),
        (
            "capture",
            "#use source_ssa::true; #fn true : bool { false } #fn choose : (u : ()) -> i32 { #if true { 1i32 } #else { 37i32 } }",
            "#let n = choose ();",
        ),
        (
            "ordered",
            "#use source_ssa::true; #use source_ssa::false; #fn true : bool { false } #fn false : bool { true }",
            "#let n = #if false { 1i32 } #else { 37i32 };",
        ),
        (
            "before-initialization",
            "#use source_ssa::true; #fn true : bool { #let n = choose (); i32_eq n 37i32 } #fn choose : (u : ()) -> i32 { #if true { 37i32 } #else { 1i32 } }",
            "#let n = choose ();",
        ),
        (
            "local-shadow",
            "#use source_ssa::true; #fn true : bool { false } #fn choose : (u : ()) -> i32 { #let true = false; #if true { 1i32 } #else { 37i32 } }",
            "#let n = choose ();",
        ),
        (
            "recursive-capture",
            "#use source_ssa::true; #fn true : bool { false } #fn choose : (n : i32) -> i32 { #if i32_eq n 0i32 { #if true { 1i32 } #else { 37i32 } } #else { choose (i32_sub n 1i32) } }",
            "#let n = choose 3i32;",
        ),
        (
            "unused-trapping-argument",
            "#use source_ssa::true; #fn true : bool { i32_eq (i32_div 1i32 0i32) 0i32 } #fn choose : (ignored : bool) -> i32 { #if false { 1i32 } #else { 37i32 } }",
            "#let n = choose true;",
        ),
        (
            "unselected-trapping-capture",
            "#use source_ssa::true; #fn true : bool { i32_eq (i32_div 1i32 0i32) 0i32 } #fn choose : (u : ()) -> i32 { #if false { #if true { 1i32 } #else { 2i32 } } #else { 37i32 } }",
            "#let n = choose ();",
        ),
    ] {
        let source = format!(
            "{definitions} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit n; () }}"
        );
        let p = package(&source);
        let new =
            crate::compiler_pipeline::lower_package_to_ssa(&p).and_then(|m| m.package_elf(&p.manifest));
        let new = new.unwrap();
        let new = source_audit_run(&new, &format!("bool-import-{name}-new")).unwrap();
        assert_eq!(new.0.code(), Some(37));
        assert!(new.1.is_empty() && new.2.is_empty());
    }
}

#[test]
#[ignore = "actual FIFO short input in both startup modes"]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_safetensors_fifo_inputs_have_explicit_outputs() {
    use neco_rs_parser::{ParsedRoot, parse_root};
    use std::{os::unix::fs::PermissionsExt, process::Command};
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../tests/testcases/std-safetensors-short-read");
    let ParsedRoot::Package(p) = parse_root(&root).unwrap() else {
        panic!("fixture package");
    };
    let p = crate::cli::select_binary_from_package(p, &PathBuf::from("std-safetensors-short-read"))
        .unwrap();
    let dir = std::env::temp_dir().join(format!(
        "neco-fifo-contracts-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir(&dir).unwrap();
    let header = br#"{"b":{"dtype":"F32","shape":[1],"data_offsets":[8,12]},"a":{"dtype":"F32","shape":[2],"data_offsets":[0,8]}}"#;
    let mut payload = (header.len() as u64).to_le_bytes().to_vec();
    payload.extend_from_slice(header);
    for value in [1.0f32, -2.5, 3.0] {
        payload.extend_from_slice(&value.to_le_bytes());
    }
    let data = dir.join("payload");
    std::fs::write(&data, payload).unwrap();
    let runner = dir.join("fifo.py");
    std::fs::write(
        &runner,
        r#"import errno,json,os,subprocess,sys,time
from pathlib import Path
binary,cwd,data=sys.argv[1:]
pipe=Path(cwd)/'fixture.safetensors'
os.mkfifo(pipe)
p=subprocess.Popen([binary],cwd=cwd,stdout=subprocess.PIPE,stderr=subprocess.PIPE)
deadline=time.monotonic()+10
while True:
 try:
  fd=os.open(pipe,os.O_WRONLY|os.O_NONBLOCK); break
 except OSError as e:
  if e.errno!=errno.ENXIO: raise
  if p.poll() is not None or time.monotonic()>deadline:
   p.kill(); p.communicate(); raise RuntimeError('reader did not open FIFO')
  time.sleep(.01)
try:
 for byte in Path(data).read_bytes():
  os.write(fd,bytes([byte])); time.sleep(.001)
finally:
 os.close(fd)
try:
 out,err=p.communicate(timeout=10)
except subprocess.TimeoutExpired:
 p.kill(); p.communicate(); raise
print(json.dumps({'exit':p.returncode,'stdout':list(out),'stderr':list(err)},sort_keys=True))
if p.returncode!=42 or out or err: raise RuntimeError('unexpected FIFO result')
"#,
    )
    .unwrap();
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let mut p = p.clone();
        p.manifest.native_link_mode = mode;
        let new = normal_package_bytes(&p).unwrap();
        let mut records = Vec::new();
        {
            let (backend, bytes) = ("checked", new);
            let path = dir.join(format!("{mode:?}-{backend}"));
            std::fs::write(&path, bytes).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            let cwd = dir.join(format!("cwd-{mode:?}-{backend}"));
            std::fs::create_dir(&cwd).unwrap();
            let output = command_output(
                Command::new("python3")
                    .arg(&runner)
                    .arg(&path)
                    .arg(&cwd)
                    .arg(&data),
            );
            assert!(output.status.success(), "{mode:?} {backend}: {output:?}");
            eprintln!(
                "FIFO CONTRACT {mode:?} {backend}: {}",
                String::from_utf8_lossy(&output.stdout)
            );
            records.push(output.stdout);
        }
        assert_eq!(records.len(), 1);
        assert_eq!(
            records[0],
            b"{\"exit\": 42, \"stderr\": [], \"stdout\": []}\n"
        );
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn source_numeric_arguments_accept_pure_calls_in_all_widths() {
    for (ty, literal, result) in [
        ("i32", "37i32", "n"),
        ("i64", "37i64", "i32_from_i64 n"),
        ("f32", "37.0f32", "i32_from_f32 n"),
        ("u8", "37u8", "i32_from_u8 n"),
    ] {
        for bound in [false, true] {
            let expression = if bound { "value" } else { "(value ())" };
            let binding = if bound { "#let value = value ();" } else { "" };
            let zero = if ty == "f32" {
                "0.0f32".into()
            } else {
                format!("0{ty}")
            };
            let source = format!(
                "#fn value : (u : ()) -> {ty} {{ {literal} }} #entrypoint main; #fn main : () #with IO {{ {binding} #let n = {ty}_add {expression} {zero}; #let _ : () <- IO::sys_exit ({result}); () }}"
            );
            let p = package(&source);
            let bytes =
                normal_package_bytes(&p).unwrap_or_else(|e| panic!("{ty} bound={bound}: {e}"));
            let result = source_audit_run(&bytes, &format!("numeric-width-{ty}-{bound}")).unwrap();
            assert_eq!(result.0.code(), Some(37));
            assert!(result.1.is_empty() && result.2.is_empty());
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_copy_nested_patterns_select_matching_arm() {
    for (name, expression) in [
        (
            "nested",
            "#let value = Outer::outer (Inner::box 37i32); #match value { Outer::outer Inner::box n => n, }",
        ),
        (
            "shallow",
            "#let value = Outer::outer (Inner::box 37i32); #match value { Outer::outer child => #match child { Inner::box n => n, }, }",
        ),
        (
            "inline",
            "#match (Outer::outer (Inner::box 37i32)) { Outer::outer Inner::box n => n, }",
        ),
        (
            "fallback",
            "#let value = Outer::outer (Inner::box 37i32); #match value { Outer::outer Inner::box n => 1i32, _ => 37i32, }",
        ),
    ] {
        // Keep the fallback semantically reachable under nested coverage.
        let extra = if name == "fallback" {
            "other : Inner,"
        } else {
            ""
        };
        let source = format!(
            "#type Inner : Type[0] {{ box : i32 -> Inner, {extra} }} #type Outer : Type[0] {{ outer : Inner -> Outer, }} #entrypoint main; #fn main : () #with IO {{ #let n = {{ {expression} }}; #let _ : () <- IO::sys_exit n; () }}"
        );
        let p = package(&source);
        let module = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap();
        let bytes = module.package_elf(&p.manifest).unwrap();
        let result = source_audit_run(&bytes, &format!("copy-pattern-{name}")).unwrap();
        assert_eq!(
            result.0.code(),
            Some(if name == "fallback" { 1 } else { 37 }),
            "{name}"
        );
        assert!(result.1.is_empty() && result.2.is_empty());
    }
}
