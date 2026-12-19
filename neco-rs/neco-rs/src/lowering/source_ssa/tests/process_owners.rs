use super::*;

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_unit_process_boundary_preserves_globals_in_both_startups() {
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let source = "#use source_ssa::seed; #fn seed : ArrayVL i32 { arrayvl_new i32 1i32 } #entrypoint main; #fn main : () { () }";
        let mut p = package(source);
        p.manifest.native_link_mode = mode;
        let module = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap();
        let bytes = module.package_elf(&p.manifest).unwrap();
        assert_eq!(
            source_audit_run(&bytes, "unit-global-process")
                .unwrap()
                .0
                .code(),
            Some(0)
        );
    }
    // A reference back to the entry declaration gets its ordinary returning
    // body. Only the artifact's entry purpose contains an implicit process exit.
    let source = "#use source_ssa::main; #entrypoint main; #fn main : () { () }";
    let p = package(source);
    let module = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap();
    let exits = module
        .module
        .functions
        .iter()
        .filter(|f| {
            f.blocks
                .iter()
                .any(|b| matches!(b.terminator, Some(c::Terminator::NonReturning { .. })))
        })
        .collect::<Vec<_>>();
    assert_eq!(exits.len(), 1);
    assert!(exits[0].name.contains("@entry"));
    let ordinary = module
        .module
        .functions
        .iter()
        .find(|f| f.name.starts_with("source_ssa::main::<"))
        .unwrap();
    assert!(
        ordinary
            .blocks
            .iter()
            .any(|b| matches!(b.terminator, Some(c::Terminator::Return { .. })))
    );
    execute_module(module, source, 0);
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_global_array_captures_keep_call_and_snapshot_phases() {
    let cases = [
        (
            "grouped-argument",
            "#fn size : (a : ArrayVL i32) -> i32 { #let (a,n) = array_len a; array_free a; n }",
            "size (seed)",
            1,
        ),
        (
            "grouped-capture",
            "#fn size : (u : ()) -> i32 { #let (a,n) = array_len (seed); array_free a; n }",
            "size ()",
            1,
        ),
        (
            "initializer-shadow",
            "",
            "#let (a,n) = array_len seed; array_free a; n",
            1,
        ),
        (
            "argument",
            "#fn size : (a : ArrayVL i32) -> i32 { #let (a,n) = array_len a; array_free a; n }",
            "size seed",
            1,
        ),
        (
            "recursive-argument",
            "#fn size : (a : ArrayVL i32) -> (n : i32) -> i32 { #if i32_eq n 0i32 { #let (a,k) = array_len a; array_free a; k } #else { size a (i32_sub n 1i32) } }",
            "size seed 4i32",
            1,
        ),
        (
            "unused-capture",
            "#fn size : (take : bool) -> i32 { #if take { #let (a,n) = array_len seed; array_free a; n } #else { 37i32 } }",
            "size false",
            37,
        ),
        (
            "capture-owner-result",
            "#fn size : (u : ()) -> ArrayVL i32 { seed }",
            "#let a = size (); #let (a,n) = array_len a; array_free a; n",
            1,
        ),
        (
            "conditional-shadow",
            "#fn size : (u : ()) -> i32 { #let (a,n) = array_len seed; array_free a; n }",
            "#let seed = arrayvl_new i32 2i32; #let n = #if false { size () } #else { 37i32 }; array_free seed; n",
            37,
        ),
        (
            "selected-shadow",
            "#fn size : (u : ()) -> i32 { #let (a,n) = array_len seed; array_free a; n }",
            "#let seed = arrayvl_new i32 2i32; #let n = #if true { size () } #else { 37i32 }; array_free seed; n",
            2,
        ),
        (
            "dynamic-capture",
            "#fn size : (u : ()) -> i32 { #let (a,n) = array_len seed; array_free a; n }",
            "#let old = size (); #let seed = arrayvl_new i32 2i32; #let new = size (); array_free seed; i32_add old new",
            3,
        ),
    ];
    for (name, functions, expression, expected) in cases {
        let source = format!(
            "#use source_ssa::seed; #fn seed : ArrayVL i32 {{ arrayvl_new i32 1i32 }} {functions} #entrypoint main; #fn main : () #with IO {{ #let n = {{ {expression} }}; #let _ : () <- IO::sys_exit n; () }}"
        );
        let source = if name == "initializer-shadow" {
            source.replace(
                "#fn seed : ArrayVL i32 { arrayvl_new i32 1i32 }",
                "#fn seed : ArrayVL i32 { #let seed = arrayvl_new i32 1i32; seed }",
            )
        } else {
            source
        };
        let p = package(&source);
        let module =
            crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap_or_else(|e| panic!("new {name}: {e}"));
        if name == "recursive-argument" {
            let (index, specialized) = module
                .module
                .functions
                .iter()
                .enumerate()
                .find(|(_, f)| f.name.contains("@process"))
                .unwrap();
            assert!(matches!(
                module.module.types[specialized.signature.parameters[0].0],
                c::Type::ProcessAlias { .. }
            ));
            assert!(specialized.blocks.iter().flat_map(|b| &b.instructions).any(|i| matches!(i.operation, c::Operation::Call { function, .. } if function == c::FunctionId(index))));
        }
        execute_module(module, &source, expected);
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_global_array_clone_resize_and_allocation_failures_match() {
    use std::{os::unix::fs::PermissionsExt, process::Command};
    let cases = [
        (
            "clone",
            "arrayvl_new i32 1i32",
            "#let (a,b) = array_clone seed; #let a = array_set a 0i32 7i32; #let (a,x) = array_get a 0i32; #let (b,y) = array_get b 0i32; array_free a; array_free b; #let _ : () <- IO::sys_exit (i32_add x y); ()",
            7,
        ),
        (
            "resize",
            "#let a = arrayvl_new i32 1i32; array_set a 0i32 11i32",
            "#let a = arrayvl_resize seed 3i32; #let (a,n) = array_get a 0i32; array_free a; #let _ : () <- IO::sys_exit n; ()",
            11,
        ),
        (
            "alias-loop",
            "arrayvl_new i32 1i32",
            "#let a = #loop (a : ArrayVL i32 = seed) (i : i32 = 0i32) { #if i32_eq i 1i32 { #break a; }; #continue (arrayvl_resize a 2i32) (i32_add i 1i32); }; #let (a,n) = array_len a; array_free a; #let _ : () <- IO::sys_exit n; ()",
            2,
        ),
        (
            "join-new",
            "arrayvl_new i32 1i32",
            "#let a = #if false { seed } #else { arrayvl_new i32 2i32 }; #let (a,n) = array_len a; array_free a; #let _ : () <- IO::sys_exit n; ()",
            2,
        ),
        (
            "join-reverse",
            "arrayvl_new i32 1i32",
            "#let a = #if false { arrayvl_new i32 2i32 } #else { seed }; #let (a,n) = array_len a; array_free a; #let _ : () <- IO::sys_exit n; ()",
            1,
        ),
        (
            "io-read-error",
            "arrayvl_new u8 3i32",
            "#let fd <- IO::stdout; #let (a,n) <- IO::sys_read fd seed 1i32; array_free a; #let _ : () <- IO::sys_exit (i32_add n 46i32); ()",
            37,
        ),
        (
            "io-eof",
            "arrayvl_new u8 3i32",
            "#let fd <- IO::stdin; #let (a,n) <- IO::sys_read fd seed 3i32; array_free a; #let _ : () <- IO::sys_exit n; ()",
            0,
        ),
        (
            "io-write",
            "#let a = arrayvl_new u8 3i32; #let a = array_set a 0i32 65u8; #let a = array_set a 1i32 66u8; array_set a 2i32 67u8",
            "#let fd <- IO::stdout; #let (a,n) <- IO::sys_write fd seed 3i32; array_free a; #let _ : () <- IO::sys_exit n; ()",
            3,
        ),
        (
            "conditional",
            "arrayvl_new i32 1i32",
            "#let n = take false; #let (a,k) = array_len seed; array_free a; #let _ : () <- IO::sys_exit (i32_add n k); ()",
            38,
        ),
        (
            "ignored-tail",
            "arrayvl_new i32 1i32",
            "ignored (); #let (a,n) = array_len seed; array_free a; #let _ : () <- IO::sys_exit n; ()",
            1,
        ),
        (
            "metadata-capture",
            "Info { kind = meta i32, data = arrayvl_new i32 1i32 }",
            "#let n = take true; #let _ : () <- IO::sys_exit n; ()",
            1,
        ),
        (
            "metadata",
            "Info { kind = meta i32, data = arrayvl_new i32 1i32 }",
            "#let (a,n) = array_len seed.data; array_free a; #let _ : () <- IO::sys_exit n; ()",
            1,
        ),
    ];
    let dir = std::env::temp_dir().join(format!("neco-global-array-fault-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    for (name, initializer, body, expected) in cases {
        let ty = if name.starts_with("metadata") {
            "Info"
        } else if name.starts_with("io-") {
            "ArrayVL u8"
        } else {
            "ArrayVL i32"
        };
        let source = format!(
            "#fn meta : (T : Type[0]) -> Type[0] {{ T }} #struct Info : Type[0] {{ kind : Type[0], data : ArrayVL i32, }} #use source_ssa::seed; #fn seed : {ty} {{ {initializer} }} #fn take : (yes : bool) -> i32 {{ #if yes {{ #let (a,n) = array_len seed; array_free a; n }} #else {{ 37i32 }} }} #fn release : (u : ()) -> () {{ array_free seed }} #fn ignored : (u : ()) -> () #with IO {{ release () }} #entrypoint main; #fn main : () #with IO {{ {body} }}"
        );
        // Metadata has its own compatible declarations; unused declarations
        // still pass the normal checker rather than being silently discarded.
        let source = if name.starts_with("metadata") {
            source
                .replace("array_len seed;", "array_len seed.data;")
                .replace("array_free seed }", "array_free seed.data }")
        } else {
            source
        };
        let p = package(&source);
        let new_module =
            crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap_or_else(|e| panic!("new {name}: {e}"));
        let new = new_module.package_elf(&p.manifest).unwrap();
        let mut records = vec![];
        for (backend, bytes) in [("checked", new)] {
            let path = dir.join(format!("{name}-{backend}"));
            std::fs::write(&path, bytes).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            let mut backend_records = vec![];
            for fail in 0..=if matches!(name, "clone" | "resize" | "alias-loop" | "join-new") {
                2
            } else {
                1
            } {
                let live = if fail == 2 || (name == "join-new" && fail == 0) {
                    1
                } else {
                    0
                };
                let output = command_output(
                    Command::new("python3")
                        .arg(
                            PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                                .join("../../tests/testcases/owned-memory/trace.py"),
                        )
                        .arg(&path)
                        .arg(fail.to_string())
                        .arg(live.to_string()),
                );
                assert!(
                    output.status.success(),
                    "{name} {backend} fail={fail}: {output:?}"
                );
                let record = String::from_utf8(output.stdout).unwrap();
                eprintln!("GLOBAL FAULT {name} {backend} fail={fail}: {record}");
                if fail == 0 {
                    assert!(
                        record.contains(&format!("\"exit\": {expected}")),
                        "{record}"
                    );
                    assert!(record.contains(&format!("\"live\": {live}")), "{record}");
                } else {
                    assert!(record.contains("\"signal\": 4"), "{record}");
                }
                backend_records.push(record);
            }
            records.push(backend_records);
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_recursive_global_array_captures_have_correct_abi() {
    for (name, function, call) in [
        (
            "capture",
            "#fn size : (n : i32) -> i32 { #if i32_eq n 0i32 { #let (a,k) = array_len seed; array_free a; k } #else { size (i32_sub n 1i32) } }",
            "size 4i32",
        ),
        (
            "argument",
            "#fn size : (a : ArrayVL i32) -> (n : i32) -> i32 { #if i32_eq n 0i32 { #let (a,k) = array_len a; array_free a; k } #else { size a (i32_sub n 1i32) } }",
            "size seed 4i32",
        ),
    ] {
        let source = format!(
            "#use source_ssa::seed; #fn seed : ArrayVL i32 {{ arrayvl_new i32 1i32 }} {function} #entrypoint main; #fn main : () #with IO {{ #let _ : () <- IO::sys_exit ({call}); () }}"
        );
        let p = package(&source);
        let new =
            crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap_or_else(|e| panic!("new {name}: {e}"));
        c::verify_owned(&new.module).unwrap();
        let bytes = new.package_elf(&p.manifest).unwrap();
        let new = source_audit_run(&bytes, &format!("recursive-global-{name}-new")).unwrap();
        assert_eq!(new.0.code(), Some(1));
        assert!(new.1.is_empty() && new.2.is_empty());
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_global_byte_io_preserves_aliases_errors_eof_and_output() {
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        for (name, body, expected, stdout) in [
            (
                "read-error",
                "#let (a,n) <- IO::sys_read IO::stdout seed 1i32; array_free a; #let _ : () <- IO::sys_exit (i32_add n 46i32); ()",
                37,
                b"".as_slice(),
            ),
            (
                "eof",
                "#let (a,n) <- IO::sys_read IO::stdin seed 3i32; array_free a; #let _ : () <- IO::sys_exit n; ()",
                0,
                b"".as_slice(),
            ),
            (
                "zero-write",
                "#let (a,n) <- IO::sys_write IO::stdout seed 0i32; array_free a; #let _ : () <- IO::sys_exit n; ()",
                0,
                b"".as_slice(),
            ),
            (
                "write",
                "#let (a,n) <- IO::sys_write IO::stdout seed 3i32; array_free a; #let _ : () <- IO::sys_exit n; ()",
                3,
                b"ABC".as_slice(),
            ),
        ] {
            let source = format!(
                "#use source_ssa::seed; #fn seed : ArrayVL u8 {{ #let a = arrayvl_new u8 3i32; #let a = array_set a 0i32 65u8; #let a = array_set a 1i32 66u8; array_set a 2i32 67u8 }} #entrypoint main; #fn main : () #with IO {{ {body} }}"
            );
            let source = if name == "eof" {
                source.replace(
                    "{ #let (a,n) <- IO::sys_read IO::stdin",
                    "{ #let fd <- IO::stdin; #let (a,n) <- IO::sys_read fd",
                )
            } else {
                source
                    .replace(
                        "{ #let (a,n) <- IO::sys_read IO::stdout",
                        "{ #let fd <- IO::stdout; #let (a,n) <- IO::sys_read fd",
                    )
                    .replace(
                        "{ #let (a,n) <- IO::sys_write IO::stdout",
                        "{ #let fd <- IO::stdout; #let (a,n) <- IO::sys_write fd",
                    )
            };
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let new = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap();
            assert!(
                new.module
                    .functions
                    .iter()
                    .flat_map(|f| &f.blocks)
                    .flat_map(|b| &b.instructions)
                    .any(|i| matches!(i.operation, c::Operation::ProcessIo { .. }))
            );
            let new = new.package_elf(&p.manifest).unwrap();
            let new = source_audit_run(&new, &format!("global-byte-{name}-new")).unwrap();
            assert_eq!(new.0.code(), Some(expected));
            assert_eq!(new.1, stdout);
            assert!(new.2.is_empty());
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_process_rc_and_adt_captures_preserve_runtime_results() {
    for (name, declarations, result, expected) in [
        (
            "rc-read",
            "#fn seed : Rc i32 { rc_new i32 37i32 } #fn consume : (u : ()) -> i32 { #let (a,n) = rc_read i32 seed; rc_release i32 a; n }",
            "consume ()",
            37,
        ),
        (
            "rc-share",
            "#fn seed : Rc i32 { rc_new i32 37i32 } #fn consume : (u : ()) -> i32 { #let (a,b) = rc_share i32 seed; #let (b,n) = rc_read i32 b; rc_release i32 a; rc_release i32 b; n }",
            "consume ()",
            37,
        ),
        (
            "adt-capture",
            "#type Bag : Type[0] { bag : ArrayVL i32 -> Bag, } #fn seed : Bag { Bag::bag (arrayvl_new i32 1i32) } #fn consume : (u : ()) -> i32 { #match seed { Bag::bag a => { #let (a,n) = array_len a; array_free a; n }, } }",
            "consume ()",
            1,
        ),
        (
            "adt-rc",
            "#type Bag : Type[0] { bag : Rc i32 -> Bag, } #fn seed : Bag { Bag::bag (rc_new i32 37i32) } #fn consume : (u : ()) -> i32 { #match seed { Bag::bag a => { #let (a,n) = rc_read i32 a; rc_release i32 a; n }, } }",
            "consume ()",
            37,
        ),
        (
            "rc-adt",
            "#bind_builtin \"rc_read:Bag\" #as bag_read; #type Bag : Type[0] { bag : Rc i32 -> Bag, } #fn seed : Rc Bag { rc_new Bag (Bag::bag (rc_new i32 37i32)) } #fn consume : (u : ()) -> i32 { #let (r,b) = bag_read seed; rc_release Bag r; #match b { Bag::bag a => { #let (a,n) = rc_read i32 a; rc_release i32 a; n }, } }",
            "consume ()",
            37,
        ),
    ] {
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let source = format!(
                "#use source_ssa::seed; {declarations} #entrypoint main; #fn main : () #with IO {{ #let _ : () <- IO::sys_exit ({result}); () }}"
            );
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let new = crate::compiler_pipeline::lower_package_to_ssa(&p)
                .unwrap_or_else(|e| panic!("new {name}: {e}"));
            let new = new.package_elf(&p.manifest).unwrap();
            let new = source_audit_run(&new, &format!("process-{name}-new")).unwrap();
            assert_eq!(new.0.code(), Some(expected));
            assert!(new.1.is_empty() && new.2.is_empty());
        }
    }
}

#[test]
fn source_process_graph_results_are_explicit() {
    let cases = [
        (
            "mixed-tuple",
            "#let p = (seed, arrayvl_new i32 2i32); #let (a,b) = p; #let (a,n) = array_len a; #let (b,k) = array_len b; array_free a; array_free b; #let _ : () <- IO::sys_exit (i32_add n k); ()",
        ),
        (
            "mixed-tuple-join",
            "#let p = #if true { (seed, arrayvl_new i32 2i32) } #else { (arrayvl_new i32 3i32, seed) }; #let (a,b) = p; #let (a,n) = array_len a; #let (b,k) = array_len b; array_free a; array_free b; #let _ : () <- IO::sys_exit (i32_add n k); ()",
        ),
        (
            "ordinary-loop-alias",
            "#let a = #loop (a : ArrayVL i32 = arrayvl_new i32 2i32) (i : i32 = 0i32) { #if i32_eq i 1i32 { #break a; }; array_free a; #continue seed 1i32; }; #let (a,n) = array_len a; array_free a; #let _ : () <- IO::sys_exit n; ()",
        ),
        (
            "owner-argument-result",
            "#let a = identity seed; #let (a,n) = array_len a; array_free a; #let _ : () <- IO::sys_exit n; ()",
        ),
        (
            "recursive-owner-argument-result",
            "#let a = recurse seed 3i32; #let (a,n) = array_len a; array_free a; #let _ : () <- IO::sys_exit n; ()",
        ),
        (
            "global-owner-recursive-result",
            "#let a = capture 3i32; #let (a,n) = array_len a; array_free a; #let _ : () <- IO::sys_exit n; ()",
        ),
    ];
    for (name, body) in cases {
        let source = format!(
            "#use source_ssa::seed; #fn seed : ArrayVL i32 {{ arrayvl_new i32 1i32 }} #fn identity : (a : ArrayVL i32) -> ArrayVL i32 {{ a }} #fn recurse : (a : ArrayVL i32) -> (n : i32) -> ArrayVL i32 {{ #if i32_eq n 0i32 {{ a }} #else {{ recurse a (i32_sub n 1i32) }} }} #fn capture : (n : i32) -> ArrayVL i32 {{ #if i32_eq n 0i32 {{ seed }} #else {{ capture (i32_sub n 1i32) }} }} #entrypoint main; #fn main : () #with IO {{ {body} }}"
        );
        let p = package(&source);
        let new =
            crate::compiler_pipeline::lower_package_to_ssa(&p).and_then(|m| m.package_elf(&p.manifest));
        let new = new.unwrap_or_else(|e| panic!("{name}: {e}"));
        assert_eq!(
            source_audit_run(&new, name).unwrap().0.code(),
            Some(if name.starts_with("mixed-tuple") {
                3
            } else {
                1
            })
        );
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_process_mixed_graphs_keep_fresh_fields_and_recursive_return_abis() {
    let cases = [
        (
            "parameter-shadow",
            "#fn peek : (u : ()) -> i32 { #let (a,n) = array_len seed; array_free a; n } #fn relay : (seed : ArrayVL i32) -> i32 { #let n = peek (); array_free seed; n }",
            "#let n = relay (arrayvl_new i32 2i32); #let a = arrayvl_new i32 n; #let b = arrayvl_new i32 2i32;",
            4,
        ),
        (
            "loop-shadow",
            "#fn peek : (u : ()) -> i32 { #let (a,n) = array_len seed; array_free a; n }",
            "#let a = #loop (seed : ArrayVL i32 = arrayvl_new i32 2i32) (i : i32 = 0i32) { #if i32_eq i 1i32 { #break seed; }; #let n = peek (); array_free seed; #continue (arrayvl_new i32 n) 1i32; }; #let b = arrayvl_new i32 2i32;",
            4,
        ),
        ("tuple", "", "#let (a,b) = (seed,arrayvl_new i32 2i32);", 3),
        (
            "tuple-join-yes",
            "",
            "#let (a,b) = #if true { (seed,arrayvl_new i32 2i32) } #else { (arrayvl_new i32 3i32,seed) };",
            3,
        ),
        (
            "tuple-join-no",
            "",
            "#let (a,b) = #if false { (seed,arrayvl_new i32 2i32) } #else { (arrayvl_new i32 3i32,seed) };",
            4,
        ),
        (
            "struct",
            "",
            "#let Pair { first = a, second = b } = Pair { first = seed, second = arrayvl_new i32 2i32 };",
            3,
        ),
        (
            "struct-join",
            "",
            "#let Pair { first = a, second = b } = #if false { Pair { first = seed, second = arrayvl_new i32 2i32 } } #else { Pair { first = arrayvl_new i32 3i32, second = seed } };",
            4,
        ),
        (
            "tuple-recursive",
            "#fn relay : (p : (ArrayVL i32, ArrayVL i32)) -> (n : i32) -> (ArrayVL i32, ArrayVL i32) { #if i32_eq n 0i32 { p } #else { relay p (i32_sub n 1i32) } }",
            "#let (a,b) = relay (seed,arrayvl_new i32 2i32) 3i32;",
            3,
        ),
        (
            "struct-recursive",
            "#fn relay : (p : Pair) -> (n : i32) -> Pair { #if i32_eq n 0i32 { p } #else { relay p (i32_sub n 1i32) } }",
            "#let Pair { first = a, second = b } = relay (Pair { first = seed, second = arrayvl_new i32 2i32 }) 3i32;",
            3,
        ),
        (
            "fresh-clone-result",
            "#fn create : (u : ()) -> ArrayVL i32 { #let (original,fresh) = array_clone seed; array_free original; fresh }",
            "#let a = create (); #let b = arrayvl_new i32 2i32;",
            3,
        ),
        (
            "loop-changes-descriptor",
            "",
            "#let a = #loop (a : ArrayVL i32 = arrayvl_new i32 2i32) (i : i32 = 0i32) { #if i32_eq i 1i32 { #break a; }; array_free a; #continue seed 1i32; }; #let b = arrayvl_new i32 2i32;",
            3,
        ),
        (
            "owner-recursive-result",
            "#fn relay : (a : ArrayVL i32) -> (n : i32) -> ArrayVL i32 { #if i32_eq n 0i32 { a } #else { relay a (i32_sub n 1i32) } }",
            "#let a = relay seed 3i32; #let b = arrayvl_new i32 2i32;",
            3,
        ),
    ];
    for (name, declarations, initial, expected) in cases {
        let source = format!(
            "#struct Pair : Type[0] {{ first : ArrayVL i32, second : ArrayVL i32, }} #use source_ssa::seed; #fn seed : ArrayVL i32 {{ arrayvl_new i32 1i32 }} {declarations} #entrypoint main; #fn main : () #with IO {{ {initial} #let (a,n) = array_len a; #let (b,k) = array_len b; array_free a; array_free b; #let _ : () <- IO::sys_exit (i32_add n k); () }}"
        );
        let p = package(&source);
        let new =
            crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap_or_else(|e| panic!("new {name}: {e}"));
        if name == "tuple" {
            assert!(new.module.types.iter().any(|ty| matches!(ty,c::Type::ProcessShape { fields,.. } if fields.len()==2 && new.module.ownership(fields[0])==c::Ownership::Copy && new.module.ownership(fields[1])==c::Ownership::Linear)), "fresh sibling must stay linear");
        }
        if name == "fresh-clone-result" {
            assert!(
                new.module
                    .functions
                    .iter()
                    .any(|f| f.name.contains("create")
                        && new.module.ownership(f.signature.result) == c::Ownership::Linear),
                "clone callback result must retain its unique body"
            );
        }
        let bytes = new.package_elf(&p.manifest).unwrap();
        let new = source_audit_run(&bytes, &format!("mixed-{name}-new")).unwrap();
        assert_eq!(new.0.code(), Some(expected));
        assert!(new.1.is_empty() && new.2.is_empty());
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_process_resource_cleanup_and_rc_counts_are_measured() {
    use std::os::unix::fs::PermissionsExt;
    use std::process::Command;
    let cases = [
        (
            "rc",
            "Rc i32",
            "rc_new i32 37i32",
            "#fn consume : (u : ()) -> i32 { #let (a,b) = rc_share i32 seed; #let (a,x) = rc_read i32 a; #let (b,y) = rc_read i32 b; rc_release i32 a; rc_release i32 b; i32_add x y }",
            74,
            1,
            1,
            1,
            2,
        ),
        (
            "adt",
            "Bag",
            "Bag::bag (rc_new i32 37i32) (rc_new i32 5i32)",
            "#fn consume : (u : ()) -> i32 { drop_bag seed }",
            42,
            3,
            2,
            0,
            2,
        ),
        (
            "recursive-callbacks",
            "Rc Bag",
            "rc_new Bag (Bag::bag (rc_new i32 37i32) (rc_new i32 5i32))",
            "#fn consume : (u : ()) -> i32 { #let (a,b) = rc_share Bag seed; #let (a,left) = bag_read a; #let (b,right) = bag_read b; rc_release Bag a; rc_release Bag b; i32_add (drop_bag left) (drop_bag right) }",
            84,
            6,
            3,
            5,
            8,
        ),
    ];
    let dir = std::env::temp_dir().join(format!(
        "neco-process-resource-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir(&dir).unwrap();
    let trace_root =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/owned-memory");
    for (name, ty, initializer, consume, expected, allocations, initializes, retains, releases) in
        cases
    {
        let source = format!(
            "#type Bag : Type[0] {{ bag : Rc i32 -> Rc i32 -> Bag, }} #bind_builtin \"rc_read:Bag\" #as bag_read; #fn drop_bag : (value : Bag) -> i32 {{ #match value {{ Bag::bag a b => {{ #let (a,x) = rc_read i32 a; #let (b,y) = rc_read i32 b; rc_release i32 a; rc_release i32 b; i32_add x y }}, }} }} #use source_ssa::seed; #fn seed : {ty} {{ {initializer} }} {consume} #entrypoint main; #fn main : () #with IO {{ #let _ : () <- IO::sys_exit (consume ()); () }}"
        );
        let p = package(&source);
        let new =
            crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap_or_else(|e| panic!("new {name}: {e}"));
        let new = new.package_elf(&p.manifest).unwrap();
        let mut records = vec![];
        for (backend, bytes) in [("checked", new)] {
            let path = dir.join(format!("{name}-{backend}"));
            std::fs::write(&path, bytes).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            let counts = command_output(
                Command::new("python3")
                    .arg(trace_root.join("trace-rc-counts.py"))
                    .arg(&path),
            );
            assert!(
                counts.status.success(),
                "Rc counts {name} {backend}: {counts:?}"
            );
            let counts = String::from_utf8(counts.stdout).unwrap();
            eprintln!("PROCESS RC COUNTS {name} {backend}: {counts}");
            for (field, value) in [
                ("exit", expected),
                ("allocations", allocations),
                ("frees", allocations),
                ("initializes", initializes),
                ("retains", retains),
                ("releases", releases),
            ] {
                assert!(
                    counts.contains(&format!("\"{field}\": {value}")),
                    "{name} {backend}: {counts}"
                );
            }
            let mut faults = vec![];
            for fail in 0..=allocations {
                let output = command_output(
                    Command::new("python3")
                        .arg(trace_root.join("trace.py"))
                        .arg(&path)
                        .arg(fail.to_string())
                        .arg(if fail == 0 {
                            "0".to_string()
                        } else {
                            (fail - 1).to_string()
                        }),
                );
                assert!(
                    output.status.success(),
                    "allocation fault {name} {backend} {fail}: {output:?}"
                );
                let record = String::from_utf8(output.stdout).unwrap();
                eprintln!("PROCESS ALLOCATION {name} {backend} fail={fail}: {record}");
                assert!(record.contains(if fail == 0 {
                    "\"live\": 0"
                } else {
                    "\"exit\": 101"
                }));
                faults.push(record);
            }
            records.push((counts, faults));
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_process_ignored_io_tails_preserve_caller_allocations() {
    use std::os::unix::fs::PermissionsExt;
    use std::process::Command;
    for (name, declaration, argument) in [
        (
            "array",
            "#fn ignored : (a : ArrayVL i32) -> () #with IO { array_free a }",
            "arrayvl_new i32 1i32",
        ),
        (
            "metadata-struct",
            "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], data : ArrayVL i32, } #fn ignored : (info : Info) -> () #with IO { array_free info.data }",
            "Info { kind = meta i32, data = arrayvl_new i32 1i32 }",
        ),
    ] {
        let source = format!(
            "{declaration} #entrypoint main; #fn main : () #with IO {{ ignored ({argument}); #let _ : () <- IO::sys_exit 37i32; () }}"
        );
        let p = package(&source);
        let new =
            crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap_or_else(|e| panic!("new {name}: {e}"));
        let new = new.package_elf(&p.manifest).unwrap();
        let mut records = vec![];
        for (backend, bytes) in [("checked", new)] {
            let path = std::env::temp_dir().join(format!(
                "neco-ignored-owner-{}-{name}-{backend}.elf",
                std::process::id()
            ));
            std::fs::write(&path, bytes).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            let output = command_output(
                Command::new("python3")
                    .arg(
                        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                            .join("../../tests/testcases/owned-memory/trace.py"),
                    )
                    .arg(&path)
                    .arg("0")
                    .arg("1"),
            );
            assert!(
                output.status.success(),
                "ignored owner {name} {backend}: {output:?}"
            );
            let record = String::from_utf8(output.stdout).unwrap();
            eprintln!("IGNORED OWNER {name} {backend}: {record}");
            for (field, value) in [("exit", 37), ("allocations", 1), ("frees", 0), ("live", 1)] {
                assert!(
                    record.contains(&format!("\"{field}\": {value}")),
                    "{record}"
                );
            }
            records.push(record);
            std::fs::remove_file(path).unwrap();
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_process_path_open_returns_the_same_global_descriptor() {
    let source = r#"#type PathBuf : Type[0] { path : ArrayVL u8 -> i32 -> PathBuf, }
        #use source_ssa::seed;
        #fn seed : PathBuf {
            #let a = arrayvl_new u8 10i32;
            #let a = array_set a 0i32 47u8; #let a = array_set a 1i32 100u8;
            #let a = array_set a 2i32 101u8; #let a = array_set a 3i32 118u8;
            #let a = array_set a 4i32 47u8; #let a = array_set a 5i32 110u8;
            #let a = array_set a 6i32 117u8; #let a = array_set a 7i32 108u8;
            #let a = array_set a 8i32 108u8;
            PathBuf::path a 9i32
        }
        #entrypoint main;
        #fn main : () #with IO {
            #let (path,fd) <- checked_open seed 0i32 0i32;
            #let bytes = arrayvl_new u8 1i32;
            #let (fd, bytes,eof) <- IO::sys_read fd bytes 1i32;
            array_free bytes;
            #let opened = i32_eq eof 0i32;
            #let _ <- IO::sys_close fd;
            #let n = #match path { PathBuf::path a n => { array_free a; n }, };
            #let _ : () <- IO::sys_exit (#if bool_and opened (i32_eq n 9i32) { 37i32 } #else { 1i32 });
            ()
        }"#;
    let owning_path = source
        .replace("#fn seed : PathBuf", "#fn seed : ArrayVL u8")
        .replace("PathBuf::path a 9i32", "a")
        .replace(
            "#let (path,fd) <- checked_open seed",
            "#let path = PathBuf::path seed 9i32; #let (path,fd) <- checked_open path",
        );
    for (name, source) in [("global", source), ("owning", owning_path.as_str())] {
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(source);
            p.manifest.native_link_mode = mode;
            let new = lower_with_result(&p).unwrap();
            assert!(
                new.module
                    .functions
                    .iter()
                    .flat_map(|f| &f.blocks)
                    .flat_map(|b| &b.instructions)
                    .any(|i| matches!(i.operation, c::Operation::ProcessIo { .. }))
            );
            if name == "owning" {
                assert!(new.module.functions.iter().flat_map(|f| &f.blocks).flat_map(|b| &b.instructions).any(|i| matches!(i.operation,c::Operation::ProcessIo { .. }) && matches!(&new.module.types[i.result.ty.0],c::Type::ProcessShape { fields, .. } if matches!(new.module.types[fields[0].0],c::Type::OwnedAdt { .. }) && new.module.ownership(fields[0]) == c::Ownership::Linear)),"open must return the same owning shell with descriptor child");
            }
            let new = new.package_elf(&p.manifest).unwrap();
            let new = source_audit_run(&new, &format!("process-open-{name}-{mode:?}-new")).unwrap();
            assert_eq!(new.0.code(), Some(37));
            assert!(new.1.is_empty() && new.2.is_empty());
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_owned_parent_payload_graphs_preserve_clone_and_drop() {
    let declarations = r#"
        #struct Cell : Type[0] { child : Rc i32, }
        #struct Mixed : Type[0] { child : Rc i32, data : Rc i32, }
        #bind_builtin "rc_read:Cell" #as cell_read;
        #bind_builtin "rc_read:Mixed" #as mixed_read;
        #type Bag : Type[0] { bag : Rc i32 -> Rc i32 -> Bag, }
        #bind_builtin "rc_read:Bag" #as bag_read;
        #fn bag_seed : Bag { Bag::bag (rc_new i32 37i32) (rc_new i32 5i32) }
        #fn create : (n : i32) -> (child : Rc i32) -> Rc Cell { #if i32_eq n 0i32 { rc_new Cell (Cell { child = child }) } #else { create (i32_sub n 1i32) child } }
        #fn create_bag : (n : i32) -> (child : Rc i32) -> Bag { #if i32_eq n 0i32 { Bag::bag child (rc_new i32 5i32) } #else { create_bag (i32_sub n 1i32) child } }
        #fn parent_seed : Rc Cell { rc_new Cell (Cell { child = seed }) }
        #use source_ssa::seed;
        #fn seed : Rc i32 { rc_new i32 37i32 }
    "#;
    for (name, body, expected) in [
        (
            "nested-release",
            "#let p = rc_new (Rc i32) seed; rc_release (Rc i32) p;",
            37,
        ),
        (
            "nested-share",
            "#let p = rc_new (Rc i32) seed; #let (p,q) = rc_share (Rc i32) p; rc_release (Rc i32) p; rc_release (Rc i32) q;",
            37,
        ),
        (
            "struct-release",
            "#let p = rc_new Cell (Cell { child = seed }); rc_release Cell p;",
            37,
        ),
        (
            "struct-read",
            "#let p = rc_new Cell (Cell { child = seed }); #let (p,c) = cell_read p; rc_release Cell p; #let (c,n) = rc_read i32 c.child; rc_release i32 c; #let _ : () <- IO::sys_exit n;",
            37,
        ),
        (
            "mixed-read",
            "#let a = rc_new i32 5i32; #let p = rc_new Mixed (Mixed { child = seed, data = a }); #let (p,c) = mixed_read p; rc_release Mixed p; #let Mixed { child = c, data = a } = c; #let (c,n) = rc_read i32 c; rc_release i32 c; #let (a,k) = rc_read i32 a; rc_release i32 a; #let _ : () <- IO::sys_exit (i32_add n k);",
            42,
        ),
        (
            "adt-read",
            "#let p = rc_new Bag (Bag::bag seed (rc_new i32 5i32)); #let (p,b) = bag_read p; rc_release Bag p; #let n = #match b { Bag::bag a b => { #let (a,x) = rc_read i32 a; #let (b,y) = rc_read i32 b; rc_release i32 a; rc_release i32 b; i32_add x y }, }; #let _ : () <- IO::sys_exit n;",
            42,
        ),
        (
            "global-adt-release",
            "#let p = rc_new Bag bag_seed; rc_release Bag p;",
            37,
        ),
        (
            "global-adt-read",
            "#let p = rc_new Bag bag_seed; #let (p,b) = bag_read p; rc_release Bag p; #let n = #match b { Bag::bag a b => { #let (a,x) = rc_read i32 a; #let (b,y) = rc_read i32 b; rc_release i32 a; rc_release i32 b; i32_add x y }, }; #let _ : () <- IO::sys_exit n;",
            42,
        ),
        (
            "parent-join-true",
            "#let p = #if true { rc_new Cell (Cell { child = seed }) } #else { rc_new Cell (Cell { child = rc_new i32 5i32 }) }; #let (p,c) = cell_read p; rc_release Cell p; #let (c,n) = rc_read i32 c.child; rc_release i32 c; #let _ : () <- IO::sys_exit n;",
            37,
        ),
        (
            "parent-join-false",
            "#let p = #if false { rc_new Cell (Cell { child = seed }) } #else { rc_new Cell (Cell { child = rc_new i32 5i32 }) }; #let (p,c) = cell_read p; rc_release Cell p; #let (c,n) = rc_read i32 c.child; rc_release i32 c; #let _ : () <- IO::sys_exit n;",
            5,
        ),
        (
            "parent-loop",
            "#let p = #loop (n : i32 = 0i32) (p : Rc Cell = rc_new Cell (Cell { child = rc_new i32 5i32 })) { #if i32_eq n 1i32 { #break p; }; rc_release Cell p; #continue 1i32 (rc_new Cell (Cell { child = seed })); }; #let (p,c) = cell_read p; rc_release Cell p; #let (c,n) = rc_read i32 c.child; rc_release i32 c; #let _ : () <- IO::sys_exit n;",
            37,
        ),
        (
            "parent-recursive",
            "#let p = create 3i32 seed; #let (p,c) = cell_read p; rc_release Cell p; #let (c,n) = rc_read i32 c.child; rc_release i32 c; #let _ : () <- IO::sys_exit n;",
            37,
        ),
        (
            "adt-recursive",
            "#let p = rc_new Bag (create_bag 3i32 seed); #let (p,b) = bag_read p; rc_release Bag p; #let n = #match b { Bag::bag a b => { #let (a,x) = rc_read i32 a; #let (b,y) = rc_read i32 b; rc_release i32 a; rc_release i32 b; i32_add x y }, }; #let _ : () <- IO::sys_exit n;",
            42,
        ),
        (
            "global-parent-read",
            "#let (p,c) = cell_read parent_seed; rc_release Cell p; #let (c,n) = rc_read i32 c.child; rc_release i32 c; #let _ : () <- IO::sys_exit n;",
            37,
        ),
        (
            "global-parent-share",
            "#let (p,q) = rc_share Cell parent_seed; #let (p,c) = cell_read p; rc_release Cell p; rc_release Cell q; #let (c,n) = rc_read i32 c.child; rc_release i32 c; #let _ : () <- IO::sys_exit n;",
            37,
        ),
        (
            "global-parent-join-false",
            "#let p = #if false { parent_seed } #else { rc_new Cell (Cell { child = rc_new i32 5i32 }) }; #let (p,c) = cell_read p; rc_release Cell p; #let (c,n) = rc_read i32 c.child; rc_release i32 c; #let _ : () <- IO::sys_exit n;",
            5,
        ),
    ] {
        let exit = if body.contains("IO::sys_exit") {
            ""
        } else {
            "#let _ : () <- IO::sys_exit 37i32;"
        };
        let imports = if name.starts_with("global-parent") {
            "#use source_ssa::parent_seed;"
        } else if name.starts_with("global-") {
            "#use source_ssa::bag_seed;"
        } else {
            ""
        };
        let body = body
            .replace("#if true", "#if i32_eq 0i32 0i32")
            .replace("#if false", "#if i32_eq 0i32 1i32");
        let source = format!(
            "{declarations} {imports} #entrypoint main; #fn main : () #with IO {{ {body} {exit} () }}"
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let new = crate::compiler_pipeline::lower_package_to_ssa(&p)
                .unwrap_or_else(|e| panic!("new {name}: {e}"));
            assert!(new.module.types.iter().enumerate().any(|(i,t)| matches!(t, c::Type::Resource { kind: c::ResourceKind::Rc { .. }, arguments } if new.module.source_identity(arguments[0]) != arguments[0] && new.module.ownership(c::TypeId(i)) == c::Ownership::Linear)), "owning parent must retain payload graph");
            let new = new.package_elf(&p.manifest).unwrap();
            let new = source_audit_run(&new, &format!("parent-{name}-new")).unwrap();
            assert_eq!(new.0.code(), Some(expected));
            assert!(new.1.is_empty() && new.2.is_empty());
        }
    }
}

#[test]
fn source_nested_io_descriptor_arguments_keep_existing_rejections() {
    for expression in ["IO::stdout", "(IO::stdout)", "IO::stderr", "(IO::stdin)"] {
        let source = format!(
            "#entrypoint main; #fn main : () #with IO {{ #let opened = i32_gte (file_descriptor_code {expression}) 0i32; #let _ : () <- IO::sys_exit (#if opened {{ 37i32 }} #else {{ 1i32 }}); () }}"
        );
        let p = package(&source);
        let new = crate::compiler_pipeline::lower_package_to_ssa(&p)
            .err()
            .expect("nested IO must retain rejection");
        assert!(new.to_string().contains("IO"), "{new}");
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_owned_parent_payload_faults_and_rc_counts_match() {
    use std::os::unix::fs::PermissionsExt;
    use std::process::Command;
    let declarations = "#type Bag : Type[0] { bag : Rc i32 -> Rc i32 -> Bag, } #fn drop_bag : (b : Bag) -> () { #match b { Bag::bag a b => { rc_release i32 a; rc_release i32 b; () }, } } #bind_builtin \"rc_read:Bag\" #as bag_read;";
    for (name, seed_type, seed, body, expected, allocations, initializes, retains, releases) in [
        (
            "nested-share",
            "Rc i32",
            "rc_new i32 37i32",
            "#let p = rc_new (Rc i32) seed; #let (p,q) = rc_share (Rc i32) p; rc_release (Rc i32) p; rc_release (Rc i32) q;",
            37,
            2,
            2,
            1,
            3,
        ),
        (
            "owning-adt-read",
            "Rc i32",
            "rc_new i32 37i32",
            "#let p = rc_new Bag (Bag::bag seed (rc_new i32 5i32)); #let (p,b) = bag_read p; rc_release Bag p; #let n = #match b { Bag::bag a b => { #let (a,x) = rc_read i32 a; #let (b,y) = rc_read i32 b; rc_release i32 a; rc_release i32 b; i32_add x y }, };",
            37,
            5,
            3,
            2,
            5,
        ),
        (
            "descriptor-adt-read",
            "Bag",
            "Bag::bag (rc_new i32 37i32) (rc_new i32 5i32)",
            "#let p = rc_new Bag seed; #let (p,b) = bag_read p; rc_release Bag p; #let n = #match b { Bag::bag a b => { #let (a,x) = rc_read i32 a; #let (b,y) = rc_read i32 b; rc_release i32 a; rc_release i32 b; i32_add x y }, };",
            37,
            5,
            3,
            2,
            5,
        ),
    ] {
        let cleanup = if seed_type == "Rc i32" {
            "rc_release i32 seed;"
        } else {
            "drop_bag seed;"
        };
        let source = format!(
            "{declarations} #use source_ssa::seed; #fn seed : {seed_type} {{ {seed} }} #entrypoint main; #fn main : () #with IO {{ {body} {cleanup} #let _ : () <- IO::sys_exit 37i32; () }}"
        );
        let p = package(&source);
        let new =
            crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap_or_else(|e| panic!("new {name}: {e}"));
        let new = new.package_elf(&p.manifest).unwrap();
        let dir = std::env::temp_dir().join(format!(
            "neco-parent-fault-{name}-{}-{}",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        ));
        std::fs::create_dir(&dir).unwrap();
        let tracer =
            PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/owned-memory");
        let mut records = vec![];
        for (backend, bytes) in [("checked", new)] {
            let path = dir.join(backend);
            std::fs::write(&path, bytes).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            // Rc descriptor tails distinguish these bodies from same-sized ADT shells.
            let output = command_output(
                Command::new("python3")
                    .arg(tracer.join("trace-rc-counts.py"))
                    .arg(&path),
            );
            assert!(
                output.status.success(),
                "counts {name} {backend}: {output:?}"
            );
            let counts = String::from_utf8(output.stdout).unwrap();
            eprintln!("PARENT COUNTS {name} {backend}: {counts}");
            for (field, value) in [
                ("exit", expected),
                ("allocations", allocations),
                ("frees", allocations),
                ("initializes", initializes),
                ("retains", retains),
                ("releases", releases),
            ] {
                assert!(
                    counts.contains(&format!("\"{field}\": {value}")),
                    "{counts}"
                );
            }
            let mut faults = vec![];
            for fail in 0..=allocations {
                let live = if fail == 0 { 0 } else { fail - 1 };
                let output = command_output(
                    Command::new("python3")
                        .arg(tracer.join("trace.py"))
                        .arg(&path)
                        .arg(fail.to_string())
                        .arg(live.to_string()),
                );
                assert!(
                    output.status.success(),
                    "fault {name} {backend} {fail}: {output:?}"
                );
                let record = String::from_utf8(output.stdout).unwrap();
                assert!(
                    record.contains(&format!(
                        "\"exit\": {}",
                        if fail == 0 { expected } else { 101 }
                    )),
                    "{record}"
                );
                eprintln!("PARENT FAULT {name} {backend} site={fail}: {record}");
                faults.push(record);
            }
            records.push((counts, faults));
        }
        std::fs::remove_dir_all(dir).unwrap();
    }
}

#[test]
#[ignore = "isolated recursive parent payload graph investigation with a child deadline"]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_recursive_parent_payload_graph_probe() {
    const CHILD: &str = "NECO_RS_RECURSIVE_PARENT_GRAPH_CHILD";
    if std::env::var_os(CHILD).is_some() {
        let source = if std::env::var(CHILD).as_deref() == Ok("union") {
            RECURSIVE_PARENT_UNION_SOURCE
        } else {
            RECURSIVE_PARENT_SOURCE
        };
        let p = package(source);
        eprintln!(
            "RECURSIVE PARENT NEW {:?}",
            crate::compiler_pipeline::lower_package_to_ssa(&p).map(|_| ())
        );
        return;
    }
    use std::process::{Command, Stdio};
    let path =
        std::env::temp_dir().join(format!("neco-recursive-parent-{}.log", std::process::id()));
    let mut child = Command::new(std::env::current_exe().unwrap())
        .args([
            "--exact",
            concat!(
                module_path!(),
                "::source_recursive_parent_payload_graph_probe"
            )
            .trim_start_matches("neco_rs::"),
            "--ignored",
            "--nocapture",
        ])
        .env(
            CHILD,
            std::env::var("NECO_RS_RECURSIVE_PARENT_GRAPH_CASE").unwrap_or_else(|_| "1".into()),
        )
        .stdout(Stdio::null())
        .stderr(std::fs::File::create(&path).unwrap())
        .spawn()
        .unwrap();
    let start = std::time::Instant::now();
    let outcome = loop {
        if let Some(status) = child.try_wait().unwrap() {
            break format!("status={status}");
        }
        if start.elapsed() >= std::time::Duration::from_secs(20) {
            child.kill().unwrap();
            child.wait().unwrap();
            break "unverified: child compilation deadline".into();
        }
        std::thread::sleep(std::time::Duration::from_millis(10));
    };
    eprintln!(
        "RECURSIVE PARENT {outcome}\n{}",
        std::fs::read_to_string(&path).unwrap()
    );
    std::fs::remove_file(path).unwrap();
}

const RECURSIVE_PARENT_SOURCE: &str = r#"
            #type Link : Type[0] { end : Link, node : Rc i32 -> Rc Link -> Link, }
            #use source_ssa::seed;
            #fn seed : Rc i32 { rc_new i32 37i32 }
            #fn build : (n : i32) -> Link {
                #if i32_eq n 0i32 { Link::end } #else {
                    Link::node seed (rc_new Link (build (i32_sub n 1i32)))
                }
            }
            #fn drop_link : (link : Link) -> () {
                #match link { Link::end => (), Link::node head tail => { rc_release i32 head; rc_release Link tail; () }, }
            }
            #entrypoint main;
            #fn main : () #with IO { drop_link (build 1i32); #let _ : () <- IO::sys_exit 37i32; () }
        "#;

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_recursive_parent_graphs_keep_finite_signatures_and_cleanup() {
    for n in [0, 1] {
        let source = RECURSIVE_PARENT_SOURCE.replace("build 1i32", &format!("build {n}i32"));
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let new = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap();
            assert!(new.module.types.iter().any(|t| matches!(t,c::Type::OwnedAdt { variants, .. } if variants.iter().any(|v| v.fields.iter().any(|f| matches!(new.module.types[f.0],c::Type::ProcessAlias { .. }))))));
            c::verify_owned(&new.module).unwrap();
            let new = new.package_elf(&p.manifest).unwrap();
            let new =
                source_audit_run(&new, &format!("recursive-parent-{n}-{mode:?}-new")).unwrap();
            assert_eq!(new.0.code(), Some(37));
            assert!(new.1.is_empty() && new.2.is_empty());
        }
    }
}

const RECURSIVE_PARENT_UNION_SOURCE: &str = r#"
    #type Link : Type[0] { end : Link, node : Rc i32 -> Rc i32 -> Rc Link -> Link, }
    #use source_ssa::seed;
    #fn seed : Rc i32 { rc_new i32 37i32 }
    #fn left : (n : i32) -> Link { #if i32_eq n 0i32 { Link::end } #else { Link::node seed (rc_new i32 5i32) (rc_new Link (left (i32_sub n 1i32))) } }
    #fn right : (n : i32) -> Link { #if i32_eq n 0i32 { Link::end } #else { Link::node (rc_new i32 5i32) seed (rc_new Link (right (i32_sub n 1i32))) } }
    #fn consume : (link : Link) -> i32 {
        #match link { Link::end => 0i32, Link::node a b tail => { #let (a,x) = rc_read i32 a; #let (b,y) = rc_read i32 b; rc_release i32 a; rc_release i32 b; rc_release Link tail; i32_add x y }, }
    }
    #entrypoint main;
    #fn main : () #with IO { #let link = #if true { left 1i32 } #else { right 1i32 }; #let _ : () <- IO::sys_exit (consume link); () }
"#;

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_recursive_parent_mask_unions_are_finite_and_exact() {
    for chosen in ["true", "false"] {
        let source = RECURSIVE_PARENT_UNION_SOURCE.replace(
            "#if true { left",
            &format!(
                "#if i32_eq 0i32 {}i32 {{ left",
                if chosen == "true" { 0 } else { 1 }
            ),
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let new = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap();
            assert!(new.module.types.iter().any(|t| matches!(t,c::Type::OwnedAdt { variants, .. } if variants.iter().any(|v| v.fields.len()==3 && matches!(new.module.types[v.fields[0].0],c::Type::ProcessAlias { .. }) && matches!(new.module.types[v.fields[1].0],c::Type::ProcessAlias { .. })))),"both required descriptor positions must survive the union");
            let new = new.package_elf(&p.manifest).unwrap();
            let new =
                source_audit_run(&new, &format!("recursive-union-{chosen}-{mode:?}-new")).unwrap();
            assert_eq!(new.0.code(), Some(42));
            assert!(new.1.is_empty() && new.2.is_empty());
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn shared_callees_preserve_contextual_owner_results() {
    // Each level has two edges to the same instance. A traversal per path
    // would revisit the bottom function exponentially many times. Separate
    // fresh and process-owned inputs must still have distinct results.
    let mut source = String::from(
        "#use source_ssa::seed;
         #fn seed : ArrayVL i32 { arrayvl_new i32 13i32 }
         #fn step0 : (a : ArrayVL i32) -> (b : bool) -> ArrayVL i32 { a }",
    );
    for level in 1..=7 {
        let prev = level - 1;
        source.push_str(&format!(
            "#fn step{level} : (a : ArrayVL i32) -> (b : bool) -> ArrayVL i32 {{
                #if b {{ step{prev} a false }} #else {{ step{prev} a true }}
            }}"
        ));
    }
    source.push_str(
        "#entrypoint main;
         #fn main : () #with IO {
             #let x = step7 seed true;
             #let y = step7 (arrayvl_new i32 29i32) false;
             #let (x,n) = array_len x;
             #let (y,m) = array_len y;
             array_free x;
             array_free y;
             #let _ <- IO::sys_exit (i32_add n m);
             ()
         }",
    );
    let p = package(&source);
    let module = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap();
    let elf = module.package_elf(&p.manifest).unwrap();
    assert_eq!(
        source_audit_run(&elf, "shared-callee-results")
            .unwrap()
            .0
            .code(),
        Some(42)
    );
}
