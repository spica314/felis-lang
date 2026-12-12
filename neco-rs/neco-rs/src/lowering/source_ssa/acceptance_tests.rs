#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_metadata_value_graph_acceptance_is_explicit() {
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #fn read : (info : Info) -> i32 { info.value } #fn identity : (T : Type[0]) -> (x : T) -> T { x }";
    for (name, definitions, body) in [
        (
            "bare-zero-result",
            "#fn zero : i32 { 37i32 }",
            "#let n = zero; #let _ : () <- IO::sys_exit n; ()",
        ),
        (
            "grouped-bare-zero-result",
            "#fn zero : i32 { 37i32 }",
            "#let n = (zero); #let _ : () <- IO::sys_exit n; ()",
        ),
        (
            "grouped-global-result",
            "#use source_ssa::zero; #fn zero : i32 { 37i32 }",
            "#let n = (zero); #let _ : () <- IO::sys_exit n; ()",
        ),
        (
            "global-metadata",
            "#use source_ssa::kind; #fn kind : Type[0] { meta i32 }",
            "#let k = kind; #let _ : () <- IO::sys_exit 37i32; ()",
        ),
        (
            "grouped-global-metadata",
            "#use source_ssa::kind; #fn kind : Type[0] { meta i32 }",
            "#let k = (kind); #let _ : () <- IO::sys_exit 37i32; ()",
        ),
        (
            "metadata-recursive-result",
            "#fn recur : (T : Type[0]) -> (info : Info) -> (n : i32) -> Info { #if i32_eq n 0i32 { info } #else { recur T info (i32_sub n 1i32) } }",
            "#let info = recur i32 (Info { kind = meta i32, value = 37i32 }) 2i32; #let _ : () <- IO::sys_exit (read info); ()",
        ),
        (
            "metadata-recursive-scalar",
            "#fn recur : (info : Info) -> (n : i32) -> i32 { #if i32_eq n 0i32 { info.value } #else { recur info (i32_sub n 1i32) } }",
            "#let info = Info { kind = meta i32, value = 37i32 }; #let _ : () <- IO::sys_exit (recur info 2i32); ()",
        ),
        (
            "metadata-tail-match",
            "#fn kind : (T : Type[0]) -> Type[0] { #match true { value => T, } }",
            "#let k = kind i32; #let _ : () <- IO::sys_exit 37i32; ()",
        ),
        (
            "metadata-tuple-projection",
            "",
            "#let (T,n) = (meta i32,37i32); #let _ : () <- IO::sys_exit n; ()",
        ),
        (
            "metadata-adt",
            "#type Choice : Type[0] { wrap : Info -> Choice, }",
            "#let choice = Choice::wrap (Info { kind = meta i32, value = 37i32 }); #let n = #match choice { Choice::wrap info => info.value, }; #let _ : () <- IO::sys_exit n; ()",
        ),
        (
            "metadata-unselected-adt",
            "#type Choice : Type[0] { wrap : Info -> Choice, }",
            "#let n = #if true { 37i32 } #else { #let choice = Choice::wrap (Info { kind = meta i32, value = 37i32 }); #match choice { Choice::wrap info => info.value, } }; #let _ : () <- IO::sys_exit n; ()",
        ),
        (
            "metadata-unselected-type-call",
            "",
            "#let n = #if true { 37i32 } #else { #let T = meta u8; 1i32 }; #let _ : () <- IO::sys_exit n; ()",
        ),
        (
            "metadata-field-argument",
            "",
            "#let info = Info { kind = meta i32, value = 37i32 }; #let n = identity info.kind 37i32; #let _ : () <- IO::sys_exit n; ()",
        ),
        (
            "metadata-unused-tail",
            "#fn ghost : (info : Info) -> Info #with IO { info }",
            "#let info = Info { kind = meta i32, value = 37i32 }; ghost info; #let _ : () <- IO::sys_exit 37i32; ()",
        ),
        (
            "higher-kind-unused",
            "#fn ignore : (F : Type[0] -> Type[0]) -> (n : i32) -> i32 { n }",
            "#let _ : () <- IO::sys_exit (ignore Rc 37i32); ()",
        ),
        (
            "higher-kind-used",
            "#fn keep : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> F T { x }",
            "#let r = keep Rc i32 (rc_new i32 37i32); #let (r,n) = rc_read i32 r; rc_release i32 r; #let _ : () <- IO::sys_exit n; ()",
        ),
    ] {
        let source = format!(
            "{prelude} {definitions} #entrypoint main; #fn main : () #with IO {{ {body} }}"
        );
        let p = package(&source);
        let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
        let result = source_audit_run(&bytes, name).unwrap();
        assert_eq!(result.0.code(), Some(37), "{name}");
        assert!(result.1.is_empty() && result.2.is_empty());
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_package_evaluation_phases_have_explicit_results() {
    for (name, source) in [
        (
            "unused-scalar",
            "#entrypoint main; #fn main : () #with IO { #let n = i32_div 1i32 0i32; #let _ : () <- IO::sys_exit 37i32; () }",
        ),
        (
            "unused-function-tail",
            "#entrypoint main; #fn value : (u : ()) -> i32 { i32_div 1i32 0i32 } #fn main : () #with IO { #let n = value (); #let _ : () <- IO::sys_exit 37i32; () }",
        ),
        (
            "unselected-io-capture",
            "#use source_ssa::seed; #entrypoint main; #fn seed : i32 { i32_div 1i32 0i32 } #fn choose : (u : ()) -> i32 #with IO { #if false { seed } #else { 37i32 } } #fn main : () #with IO { #let n : i32 <- choose (); #let _ : () <- IO::sys_exit n; () }",
        ),
        (
            "unselected-import-capture",
            "#use source_ssa::seed; #entrypoint main; #fn seed : i32 { i32_div 1i32 0i32 } #fn choose : (u : ()) -> i32 { #if false { seed } #else { 37i32 } } #fn main : () #with IO { #let _ : () <- IO::sys_exit (choose ()); () }",
        ),
        (
            "unused-import",
            "#use source_ssa::seed; #entrypoint main; #fn seed : i32 { i32_div 1i32 0i32 } #fn main : () #with IO { #let _ : () <- IO::sys_exit 37i32; () }",
        ),
        (
            "linear-import",
            "#use source_ssa::seed; #entrypoint main; #fn seed : ArrayVL i32 { arrayvl_new i32 1i32 } #fn main : () #with IO { #let (seed,n) = array_len seed; array_free seed; #let _ : () <- IO::sys_exit n; () }",
        ),
        (
            "linear-function-capture",
            "#use source_ssa::seed; #entrypoint main; #fn seed : ArrayVL i32 { arrayvl_new i32 1i32 } #fn consume : (u : ()) -> i32 { #let (a,n) = array_len seed; array_free a; n } #fn main : () #with IO { #let _ : () <- IO::sys_exit (consume ()); () }",
        ),
        (
            "repeated-linear-import",
            "#use source_ssa::seed; #entrypoint main; #fn seed : ArrayVL i32 { arrayvl_new i32 1i32 } #fn main : () #with IO { #let (a,n) = array_len seed; #let (b,m) = array_len seed; array_free a; array_free b; #let _ : () <- IO::sys_exit (i32_add n m); () }",
        ),
        (
            "metadata-import",
            "#use source_ssa::seed; #entrypoint main; #fn meta : (T : Type[0]) -> Type[0] { T } #fn seed : Type[0] { meta i32 } #fn main : () { () }",
        ),
        (
            "builtin-value",
            "#entrypoint main; #fn main : () { #let f = i32_add; () }",
        ),
        (
            "unused-linear-import",
            "#use source_ssa::seed; #entrypoint main; #fn seed : ArrayVL i32 { arrayvl_new i32 1i32 } #fn main : () { () }",
        ),
        (
            "type-call",
            "#entrypoint main; #fn meta : (T : Type[0]) -> Type[0] { T } #fn main : () { #let m = meta i32; () }",
        ),
        (
            "mixed-type-tuple",
            "#entrypoint main; #fn keep : (T : Type[0]) -> (Type[0],i32) { (T,37i32) } #fn main : () { #let pair = keep i32; () }",
        ),
        (
            "generic-struct",
            "#struct Box : (T : Type[0]) -> Type[0] { x : i32, } #entrypoint main; #fn main : () { #let box = Box { x = 37i32 }; () }",
        ),
    ] {
        let p = package(source);
        let expectation = match name {
            "builtin-value" => Err("unknown value"),
            "mixed-type-tuple" => Ok(0),
            "generic-struct" => Ok(0),
            "linear-import" | "linear-function-capture" => Ok(1),
            "repeated-linear-import" => Ok(2),
            "metadata-import" | "unused-linear-import" | "type-call" => Ok(0),
            _ => Ok(37),
        };
        match (expectation, normal_package_bytes(&p)) {
            (Ok(expected), Ok(bytes)) => assert_eq!(
                source_audit_run(&bytes, name).unwrap().0.code(),
                Some(expected),
                "{name}"
            ),
            (Err(diagnostic), Err(error)) => {
                assert!(error.to_string().contains(diagnostic), "{name}: {error}")
            }
            (Err(diagnostic), Ok(_)) => panic!("{name}: expected {diagnostic}"),
            (Ok(_), Err(error)) => panic!("{name}: {error}"),
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_global_owner_alias_snapshots_and_repeated_unmaps_are_measured() {
    use std::{os::unix::fs::PermissionsExt, process::Command};
    let cases = [
        (
            "grouped",
            "#let (a,n) = array_len (seed); array_free a; #let _ : () <- IO::sys_exit n; ()",
            1,
            1,
            0,
            0,
        ),
        (
            "grouped-repeat",
            "#let (a,n) = array_len (seed); #let (b,m) = array_len (seed); array_free a; array_free b; #let _ : () <- IO::sys_exit (i32_add n m); ()",
            2,
            2,
            0,
            1,
        ),
        (
            "capture",
            "#let _ : () <- IO::sys_exit (consume ()); ()",
            1,
            1,
            0,
            0,
        ),
        (
            "repeat",
            "#let (a,n) = array_len seed; #let (b,m) = array_len seed; array_free a; array_free b; #let _ : () <- IO::sys_exit (i32_add n m); ()",
            2,
            2,
            0,
            1,
        ),
        (
            "dynamic",
            "#let old = consume (); #let seed = arrayvl_new i32 2i32; #let new = consume (); array_free seed; #let _ : () <- IO::sys_exit (i32_add old new); ()",
            3,
            3,
            0,
            1,
        ),
        ("unused", "()", 0, 0, 1, 0),
        (
            "rebind",
            "#let (seed,n) = array_len seed; array_free seed; #let _ : () <- IO::sys_exit n; ()",
            1,
            1,
            0,
            0,
        ),
    ];
    let dir = std::env::temp_dir().join(format!(
        "neco-global-owner-observation-{}",
        std::process::id()
    ));
    std::fs::create_dir(&dir).unwrap();
    for (name, body, exit, frees, live, repeats) in cases {
        let source = format!(
            "#use source_ssa::seed; #fn seed : ArrayVL i32 {{ arrayvl_new i32 1i32 }} #fn consume : (u : ()) -> i32 {{ #let (a,n) = array_len seed; array_free a; n }} #entrypoint main; #fn main : () #with IO {{ {body} }}"
        );
        let p = package(&source);
        let new = crate::compiler_pipeline::lower_package_to_ssa(&p).and_then(|m| m.package_elf(&p.manifest));
        assert!(new.is_ok(), "{name}: {new:?}");
        let paths = vec![("checked", new)];
        for (backend, bytes) in paths {
            let binary = dir.join(format!("{name}-{backend}"));
            std::fs::write(&binary, bytes.unwrap()).unwrap();
            std::fs::set_permissions(&binary, std::fs::Permissions::from_mode(0o755)).unwrap();
            let output = command_output(
                Command::new("python3")
                    .arg(
                        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                            .join("../../tests/testcases/owned-memory/trace.py"),
                    )
                    .arg(&binary)
                    .arg("0")
                    .arg(live.to_string())
                    .env("NECO_RS_OBSERVE_GLOBAL_ALIASES", "1"),
            );
            assert!(output.status.success(), "{name} {backend}: {output:?}");
            let record = String::from_utf8(output.stdout).unwrap();
            eprintln!("GLOBAL {name} {backend}: {record}");
            for (key, value) in [
                ("allocations", if name == "dynamic" { 2 } else { 1 }),
                ("exit", exit),
                ("frees", frees),
                ("live", live),
                ("repeated_unmaps", repeats),
            ] {
                assert!(record.contains(&format!("\"{key}\": {value}")), "{record}");
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_frontend_metadata_tuples_and_control_preserve_positions() {
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, }";
    for (name, definitions, body, expected) in [
        (
            "struct-branch",
            "",
            "#let info = #if i32_eq 0i32 0i32 { Info { kind = meta i32, value = 37i32 } } #else { Info { kind = meta i32, value = 1i32 } }; #let _ : () <- IO::sys_exit info.value; ()",
            37,
        ),
        (
            "tuple-result",
            "#fn keep : (T : Type[0]) -> (Type[0],i32) { (T,37i32) }",
            "#let (T,n) = keep i32; #let _ : () <- IO::sys_exit n; ()",
            37,
        ),
        (
            "tuple-parameter",
            "#fn read : (pair : (Type[0],i32)) -> i32 { #let (T,n) = pair; n }",
            "#let _ : () <- IO::sys_exit (read (meta i32,37i32)); ()",
            37,
        ),
        (
            "nested-tuple",
            "",
            "#let ((T,n),(m,U)) = ((meta i32,37i32),(5i32,meta u8)); #let _ : () <- IO::sys_exit (i32_add n m); ()",
            42,
        ),
        (
            "tuple-branch",
            "",
            "#let (T,n) = #if i32_eq 0i32 1i32 { (meta i32,1i32) } #else { (meta i32,37i32) }; #let _ : () <- IO::sys_exit n; ()",
            37,
        ),
        (
            "type-only-tuple",
            "",
            "#let (T,U) = (meta i32,meta u8); #let _ : () <- IO::sys_exit 37i32; ()",
            37,
        ),
        (
            "struct-in-tuple",
            "",
            "#let (info,n) = (Info { kind = meta i32, value = 37i32 },5i32); #let _ : () <- IO::sys_exit (i32_add info.value n); ()",
            42,
        ),
        (
            "type-only-control",
            "#fn kind : (b : bool) -> Type[0] { #if b { meta i32 } #else { meta i32 } }",
            "#let T = kind false; #let _ : () <- IO::sys_exit 37i32; ()",
            37,
        ),
        (
            "dead-io-recursion",
            "#fn repeat : (u : ()) -> () #with IO { #if false { repeat (); }; () }",
            "repeat (); #let _ : () <- IO::sys_exit 37i32; ()",
            37,
        ),
        (
            "unselected-generic-trap",
            "#fn bad : (T : Type[0]) -> (u : ()) -> i32 { #loop { } }",
            "#let n = #if false { bad i32 () } #else { 37i32 }; #let _ : () <- IO::sys_exit n; ()",
            37,
        ),
    ] {
        let source = format!(
            "{prelude} {definitions} #entrypoint main; #fn main : () #with IO {{ {body} }}"
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
            let result = source_audit_run(&bytes, name).unwrap();
            assert_eq!(result.0.code(), Some(expected), "{name} {mode:?}");
            assert!(
                result.1.is_empty() && result.2.is_empty(),
                "{name} {mode:?}"
            );
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_metadata_adt_values_keep_checked_identity_and_field_handles() {
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #type Choice : Type[0] { wrap : Info -> Choice, none : Choice, } #fn keep : (choice : Choice) -> Choice { choice }";
    for (name, definitions, body) in [
        (
            "parameter-result",
            "",
            "#let choice = keep (Choice::wrap (Info { kind = meta i32, value = 37i32 })); #let n = #match choice { Choice::none => 1i32, Choice::wrap info => info.value, };",
        ),
        (
            "runtime-join",
            "",
            "#let choice = #if i32_eq 0i32 1i32 { Choice::wrap (Info { kind = meta i32, value = 1i32 }) } #else { Choice::wrap (Info { kind = meta i32, value = 37i32 }) }; #let n = #match choice { Choice::wrap info => info.value, Choice::none => 1i32, };",
        ),
        (
            "nested",
            "#type Outer : Type[0] { wrap : Choice -> Outer, }",
            "#let choice = Outer::wrap (Choice::wrap (Info { kind = meta i32, value = 37i32 })); #let n = #match choice { Outer::wrap Choice::none => 1i32, Outer::wrap Choice::wrap info => info.value, };",
        ),
        (
            "dynamic-distinct-variants-wrap",
            "",
            "#let choice = #if i32_eq 0i32 1i32 { Choice::none } #else { Choice::wrap (Info { kind = meta i32, value = 37i32 }) }; #let n = #match choice { Choice::none => 1i32, Choice::wrap info => info.value, };",
        ),
        (
            "dynamic-distinct-variants-none",
            "",
            "#let choice = #if i32_eq 0i32 0i32 { Choice::none } #else { Choice::wrap (Info { kind = meta i32, value = 1i32 }) }; #let n = #match choice { Choice::wrap info => info.value, Choice::none => 37i32, };",
        ),
        (
            "dynamic-variant-callee",
            "",
            "#let choice = keep (#if i32_eq 0i32 1i32 { Choice::none } #else { Choice::wrap (Info { kind = meta i32, value = 37i32 }) }); #let n = #match choice { Choice::none => 1i32, Choice::wrap info => info.value, };",
        ),
        (
            "literal-distinct-variants",
            "",
            "#let choice = #if false { Choice::none } #else { Choice::wrap (Info { kind = meta i32, value = 37i32 }) }; #let n = #match choice { Choice::none => 1i32, Choice::wrap info => info.value, };",
        ),
    ] {
        let source = format!(
            "{prelude} {definitions} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit n; () }}"
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
            let result = source_audit_run(&bytes, name).unwrap();
            assert_eq!(result.0.code(), Some(37), "{name} {mode:?}");
            assert!(result.1.is_empty() && result.2.is_empty());
        }
    }
}

#[test]
fn source_frontend_demand_keeps_all_arm_checks_and_static_metadata_boundaries() {
    for (name, source, diagnostic) in [
        (
            "unselected-type-error",
            "#entrypoint main; #fn main : () #with IO { #let n = #if true { 37i32 } #else { bool_not 1i32 }; #let _ : () <- IO::sys_exit n; () }",
            "error[ETYPE001]: type mismatch: expected bool, got i32",
        ),
        (
            "unselected-effect-error",
            "#fn bad : (u : ()) -> i32 { #if false { #let _ : () <- IO::sys_exit 1i32; 0i32 } #else { 37i32 } } #entrypoint main; #fn main : () #with IO { #let _ : () <- IO::sys_exit (bad ()); () }",
            "error[EEFFECT002]: <- requires IO or PTX",
        ),
        (
            "unselected-nested-io-position",
            "#entrypoint main; #fn main : () #with IO { #let n : i32 <- #if false { #let n : i32 <- i32_add (IO::argc ()) 1i32; n } #else { 37i32 }; #let _ : () <- IO::sys_exit n; () }",
            "effectful and must be used as a top-level statement",
        ),
        (
            "unselected-owner-error",
            "#entrypoint main; #fn main : () { #let a = arrayvl_new i32 1i32; #if true { array_free a; } #else { }; () }",
            "ownership:",
        ),
        (
            "runtime-type-result",
            "#fn meta : (T : Type[0]) -> Type[0] { T } #fn kind : (b : bool) -> Type[0] { #if b { meta i32 } #else { meta u8 } } #entrypoint main; #fn main : () { #let T = kind false; () }",
            "metadata result depends on runtime condition",
        ),
        (
            "runtime-tuple-types",
            "#fn meta : (T : Type[0]) -> Type[0] { T } #entrypoint main; #fn main : () { #let pair = #if i32_eq 0i32 0i32 { (meta i32,37i32) } #else { (meta u8,37i32) }; () }",
            "frontend value shapes differ",
        ),
        (
            "runtime-adt-same-tag-different-types",
            "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #type Choice : Type[0] { wrap : Info -> Choice, none : Choice, } #entrypoint main; #fn main : () { #let choice = #if i32_eq 0i32 0i32 { Choice::wrap (Info { kind = meta u8, value = 1i32 }) } #else { Choice::wrap (Info { kind = meta i32, value = 37i32 }) }; () }",
            "frontend value shapes differ",
        ),
    ] {
        let error = normal_package_bytes(&package(source))
            .err()
            .unwrap_or_else(|| panic!("{name} accepted"));
        assert!(error.to_string().contains(diagnostic), "{name}: {error}");
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_metadata_aggregates_return_owners_and_preserve_effect_faults() {
    use std::{os::unix::fs::PermissionsExt, process::Command};
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { #let a = arrayvl_new i32 2i32; array_free a; T } #struct Owned : Type[0] { kind : Type[0], values : ArrayVL i32, } #type Choice : Type[0] { wrap : Owned -> Choice, }";
    let dir = std::env::temp_dir().join(format!("neco-metadata-owner-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    for (name, definitions, body) in [
        (
            "tuple",
            "#fn keep : (pair : (Type[0],ArrayVL i32)) -> (Type[0],ArrayVL i32) { pair }",
            "#let (T,a) = keep (meta i32,arrayvl_new i32 1i32);",
        ),
        (
            "struct-join",
            "",
            "#let info = #if i32_eq 0i32 1i32 { Owned { kind = meta i32, values = arrayvl_new i32 3i32 } } #else { Owned { kind = meta i32, values = arrayvl_new i32 1i32 } }; #let Owned { kind = T, values = a } = info;",
        ),
        (
            "adt",
            "#fn keep : (choice : Choice) -> Choice { choice }",
            "#let choice = keep (Choice::wrap (Owned { kind = meta i32, values = arrayvl_new i32 1i32 })); #let info = #match choice { Choice::wrap info => info, }; #let Owned { kind = T, values = a } = info;",
        ),
        (
            "adt-selected-demand",
            "#type Selection : Type[0] { none : Selection, wrap : Owned -> Selection, } #fn bad : (T : Type[0]) -> (u : ()) -> Owned { bad (T,T) () }",
            "#let choice = Selection::wrap (Owned { kind = meta i32, values = arrayvl_new i32 1i32 }); #let info = #match choice { Selection::none => bad i32 (), Selection::wrap info => info, }; #let Owned { kind = T, values = a } = info;",
        ),
        (
            "adt-distinct-variants",
            "#type Selection : Type[0] { none : Selection, wrap : Owned -> Selection, }",
            "#let choice = #if i32_eq 0i32 1i32 { Selection::none } #else { Selection::wrap (Owned { kind = meta i32, values = arrayvl_new i32 1i32 }) }; #let info = #match choice { Selection::none => Owned { kind = meta i32, values = arrayvl_new i32 1i32 }, Selection::wrap info => info, }; #let Owned { kind = T, values = a } = info;",
        ),
        (
            "adt-join",
            "",
            "#let choice = #if i32_eq 0i32 1i32 { Choice::wrap (Owned { kind = meta i32, values = arrayvl_new i32 3i32 }) } #else { Choice::wrap (Owned { kind = meta i32, values = arrayvl_new i32 1i32 }) }; #let info = #match choice { Choice::wrap info => info, }; #let Owned { kind = T, values = a } = info;",
        ),
    ] {
        let source = format!(
            "{prelude} {definitions} #entrypoint main; #fn main : () #with IO {{ {body} #let (a,n) = array_len a; array_free a; #let _ : () <- IO::sys_exit n; () }}"
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
            let result = source_audit_run(&bytes, name).unwrap();
            assert_eq!(result.0.code(), Some(1), "{name} {mode:?}");
            assert!(result.1.is_empty() && result.2.is_empty());
            // Dynamic-loader mappings are outside this kernel-start allocation harness.
            if mode == NativeLinkMode::LibcStart {
                continue;
            }
            let binary = dir.join(format!("{name}-{mode:?}"));
            std::fs::write(&binary, bytes).unwrap();
            std::fs::set_permissions(&binary, std::fs::Permissions::from_mode(0o755)).unwrap();
            let allocations = if matches!(name, "adt-join" | "adt-distinct-variants") {
                3
            } else {
                2
            };
            for fail in 0..=allocations {
                // Fatal ADT-shell allocation failure retains the already-created
                // ordinary child, matching the existing Exit(101) heap contract.
                let live = if fail == 3 { 1 } else { 0 };
                let output = command_output(
                    Command::new("python3")
                        .arg(
                            PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                                .join("../../tests/testcases/owned-memory/trace.py"),
                        )
                        .arg(&binary)
                        .arg(fail.to_string())
                        .arg(live.to_string()),
                );
                assert!(
                    output.status.success(),
                    "{name} {mode:?} fail={fail}: {output:?}"
                );
                let record = String::from_utf8(output.stdout).unwrap();
                if fail == 0 {
                    for (key, expected) in [
                        ("exit", 1),
                        ("allocations", allocations),
                        ("frees", allocations),
                        ("live", 0),
                    ] {
                        assert!(
                            record.contains(&format!("\"{key}\": {expected}")),
                            "{name}: {record}"
                        );
                    }
                } else if fail == 3 {
                    for expected in [
                        "\"exit\": 101",
                        "\"attempts\": 3",
                        "\"frees\": 1",
                        "\"live\": 1",
                    ] {
                        assert!(record.contains(expected), "{name}: {record}");
                    }
                } else {
                    assert!(record.contains("\"signal\": 4"), "{name}: {record}");
                    assert!(
                        record.contains(&format!("\"attempts\": {fail}")),
                        "{name}: {record}"
                    );
                    assert!(
                        record.contains(&format!("\"frees\": {}", fail - 1)),
                        "{name}: {record}"
                    );
                    assert!(record.contains("\"live\": 0"), "{name}: {record}");
                }
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_frontend_metadata_uses_public_api_and_cli_in_both_startup_modes() {
    let projected_source = r#"
        #fn meta : (T : Type[0]) -> Type[0] { T }
        #struct Info : Type[0] { kind : Type[0], value : i32, }
        #fn identity : (T : Type[0]) -> (x : T) -> T { x }
        #fn dependent : (info : Info) -> (x : info.kind) -> info.kind { x }
        #fn constructor : (u : ()) -> (Type[0] -> Type[0]) { Rc }
        #fn ignore : (F : Type[0] -> Type[0]) -> (n : i32) -> i32 { n }
        #use frontend_metadata::seed;
        #fn seed : Rc Info { rc_new Info (Info { kind = meta i32, value = 37i32 }) }
        #fn captured : (n : i32) -> Rc Info { #if i32_eq n 0i32 { seed } #else { captured (i32_sub n 1i32) } }
        #fn recur : (info : Info) -> (n : i32) -> Info {
            #if i32_eq n 0i32 { info } #else {
                recur (Info { kind = info.kind, value = i32_add info.value 1i32 }) (i32_sub n 1i32)
            }
        }
        #entrypoint main;
        #fn main : () #with IO {
            #let info = recur (Info { kind = meta i32, value = 35i32 }) 2i32;
            #let value = identity info.kind info.value;
            #let loop_info = #loop (info : Info = Info { kind = meta i32, value = 35i32 }) (n : i32 = 2i32) {
                #if i32_eq n 0i32 { #break info; };
                #continue (Info { kind = info.kind, value = i32_add info.value 1i32 }) (i32_sub n 1i32);
            };
            #let loop_value = identity loop_info.kind loop_info.value;
            #let field_value = dependent info value;
            #let F = constructor ();
            #let kind_value = ignore F 37i32;
            #let r = captured 2i32;
            #let (r,capture_info) = rc_read Info r;
            #let capture_value = identity capture_info.kind capture_info.value;
            rc_release Info r;
            #let _ : () <- IO::sys_exit (#if bool_and (i32_eq field_value 37i32) (bool_and (i32_eq capture_value 37i32) (bool_and (i32_eq loop_value 37i32) (i32_eq kind_value 37i32))) { 0i32 } #else { 1i32 }); ()
        }
    "#;
    let source = r#"
        #fn meta : (T : Type[0]) -> Type[0] { T }
        #fn zero : i32 { 37i32 }
        #fn identity : (T : Type[0]) -> (x : T) -> T { x }
        #fn ignore : (F : Type[0] -> Type[0]) -> (n : i32) -> i32 { n }
        #fn pair : (T : Type[0]) -> (Type[0],i32) { (T,5i32) }
        #struct Info : Type[0] { kind : Type[0], value : i32, }
        #type Choice : Type[0] { wrap : Info -> Choice, none : Choice, }
        #fn keep : (choice : Choice) -> Choice { choice }
        #fn bad : (T : Type[0]) -> (u : ()) -> i32 { bad (T,T) () }
        #fn recur : (info : Info) -> (other : Info) -> (n : i32) -> Info { #if i32_eq n 0i32 { info } #else { recur other info (i32_sub n 1i32) } }
        #fn keep_rc : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> F T { x }
        #entrypoint main;
        #fn main : () #with IO {
            #let (T,n) = pair i32;
            #let choice = keep (Choice::wrap (Info { kind = meta i32, value = zero }));
            #let x = #match choice { Choice::none => 1i32, Choice::wrap info => info.value, };
            #let probe = #match keep (Choice::wrap (Info { kind = meta u8, value = 37i32 })) { Choice::none => bad i32 (), Choice::wrap info => info.value, };
            #let info = recur (Info { kind = meta i32, value = probe }) (Info { kind = meta i32, value = 1i32 }) 2i32;
            #let field = identity info.kind info.value;
            #let box_kind = ignore LeakBox 37i32;
            #let dynamic = #if i32_eq 0i32 1i32 { Choice::none } #else { Choice::wrap info };
            #let dynamic_value = #match dynamic { Choice::none => 1i32, Choice::wrap info => info.value, };
            #let r = keep_rc Rc i32 (rc_new i32 field);
            #let (r,value) = rc_read i32 r; rc_release i32 r;
            #let _ : () <- IO::sys_exit (#if bool_and (i32_eq (i32_add x n) 42i32) (bool_and (i32_eq value 37i32) (bool_and (i32_eq dynamic_value 37i32) (i32_eq box_kind 37i32))) { 0i32 } #else { 1i32 }); ()
        }
    "#;
    let demand_source = r#"
        #fn meta : (T : Type[0]) -> Type[0] { T }
        #struct Info : Type[0] { kind : Type[0], value : i32, }
        #type Choice : Type[0] { none : Choice, wrap : Info -> Choice, }
        #fn bad : (T : Type[0]) -> (u : ()) -> i32 { bad (T,T) () }
        #fn keep : (choice : Choice) -> Choice { choice }
        #entrypoint main;
        #fn main : () #with IO {
            #let n = #match keep (Choice::wrap (Info { kind = meta i32, value = 37i32 })) {
                Choice::none => bad i32 (), Choice::wrap info => info.value,
            };
            #let _ : () <- IO::sys_exit n; ()
        }
    "#;
    let dir = std::env::temp_dir().join(format!("neco-metadata-cli-{}-{}", std::process::id(),std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).unwrap().as_nanos()));
    std::fs::create_dir(&dir).unwrap();
    std::fs::create_dir(dir.join("src")).unwrap();
    std::fs::write(dir.join("src/main.fe"), source).unwrap();
    for mode in ["kernel-start", "libc-start"] {
        std::fs::write(dir.join("neco-package.json"), format!(r#"{{"name":"frontend_metadata","felis-bin-entrypoints":["src/main.fe"],"felis-test-entrypoints":["src/main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
        for (case, input, expected) in
            [("known-demand", demand_source, 37), ("combined", source, 0), ("projected",projected_source,0),
             ("contextual-capture", include_str!("../../../../../tests/testcases/contextual-metadata/capture-unused-type.fe"), 37),
             ("fresh-rc", include_str!("../../../../../tests/testcases/contextual-metadata/fresh-rc-result.fe"), 37),
             ("higher-order-kind", include_str!("../../../../../tests/testcases/contextual-metadata/higher-order-kind.fe"), 0),
             ("loop-widening", include_str!("../../../../../tests/testcases/contextual-metadata/loop-tag-widening.fe"), 37),
             ("recursive-constructor", include_str!("../../../../../tests/testcases/contextual-metadata/recursive-constructor-result.fe"), 37),
             ("loop-kind", include_str!("../../../../../tests/testcases/contextual-metadata/loop-kind.fe"), 37),
             ("fresh-kind", include_str!("../../../../../tests/testcases/contextual-metadata/fresh-kind.fe"), 37),
             ("linear-loop", include_str!("../../../../../tests/testcases/contextual-metadata/linear-loop.fe"), 37),
             ("local-annotation", include_str!("../../../../../tests/testcases/contextual-metadata/local-annotation.fe"), 37),
             ("contextual-allocation", include_str!("../../../../../tests/testcases/contextual-metadata/contextual-allocation.fe"), 37),
             ("fresh-child-ordinary", include_str!("../../../../../tests/testcases/contextual-metadata/fresh-child-ordinary.fe"), 37),
             ("fresh-child-alias", include_str!("../../../../../tests/testcases/contextual-metadata/fresh-child-alias.fe"), 37),
             ("fresh-child-mixed", include_str!("../../../../../tests/testcases/contextual-metadata/fresh-child-mixed.fe"), 37),
             ("array-proof", include_str!("../../../../../tests/testcases/contextual-metadata/array-proof.fe"), 37),
             ("binary-constructor", include_str!("../../../../../tests/testcases/contextual-metadata/binary-constructor.fe"), 37),
             ("linear-variant-loop", include_str!("../../../../../tests/testcases/contextual-metadata/linear-variant-loop.fe"), 37),
             ("type-capture", include_str!("../../../../../tests/testcases/contextual-metadata/type-capture.fe"), 37),
             ("array-runtime-join", include_str!("../../../../../tests/testcases/contextual-metadata/array-runtime-join.fe"), 37),
             ("global-array-proof", include_str!("../../../../../tests/testcases/recursive-evidence/global-array-proof.fe"), 37),
             ("higher-order-nominal", include_str!("../../../../../tests/testcases/recursive-evidence/higher-order-nominal.fe"), 37),
             ("recursive-array-result", include_str!("../../../../../tests/testcases/recursive-evidence/recursive-array-result.fe"), 37),
             ("recursive-loop-shape", include_str!("../../../../../tests/testcases/recursive-evidence/recursive-loop-shape.fe"), 37),
             ("recursive-tagged-rc", include_str!("../../../../../tests/testcases/recursive-evidence/recursive-tagged-rc.fe"), 37),
             ("recursive-type-capture", include_str!("../../../../../tests/testcases/recursive-evidence/recursive-type-capture.fe"), 37),
             ("higher-annotation", include_str!("../../../../../tests/testcases/recursive-evidence/higher-annotation.fe"), 37),
             ("recursive-loop-read", include_str!("../../../../../tests/testcases/recursive-evidence/recursive-loop-read.fe"), 37),
             ("recursive-parent-mixed", include_str!("../../../../../tests/testcases/recursive-evidence/recursive-parent-mixed.fe"), 37),
             ("recursive-parent-ordinary", include_str!("../../../../../tests/testcases/recursive-evidence/recursive-parent-ordinary.fe"), 37),
             ("recursive-result-type-use", include_str!("../../../../../tests/testcases/recursive-evidence/recursive-result-type-use.fe"), 37),
             ("recursive-type-effects", include_str!("../../../../../tests/testcases/recursive-evidence/recursive-type-effects.fe"), 37),
             ("recursive-type-two-contexts", include_str!("../../../../../tests/testcases/recursive-evidence/recursive-type-two-contexts.fe"), 37),
             ("higher-forward-shadow", include_str!("../../../../../tests/testcases/recursive-evidence/higher-forward-shadow.fe"), 37),
             ("higher-forward-constructor", include_str!("../../../../../tests/testcases/recursive-evidence/higher-forward-constructor.fe"), 37),
             ("recursive-parent-capture", include_str!("../../../../../tests/testcases/recursive-evidence/recursive-parent-capture.fe"), 37),
             ("higher-pattern-alias", include_str!("../../../../../tests/testcases/recursive-evidence/higher-pattern-alias.fe"), 37),
             ("higher-pattern-forward", include_str!("../../../../../tests/testcases/recursive-evidence/higher-pattern-forward.fe"), 37),
             ("higher-pattern-effects", include_str!("../../../../../tests/testcases/recursive-evidence/higher-pattern-effects.fe"), 37),
             ("global-loop-uniform-proof", include_str!("../../../../../tests/testcases/canonical-evidence/global-loop-uniform-proof.fe"), 37),
             ("recursive-array-writer", include_str!("../../../../../tests/testcases/canonical-evidence/recursive-array-writer.fe"), 37),
             ("dependent-type-result", include_str!("../../../../../tests/testcases/canonical-evidence/dependent-type-result.fe"), 37),
             ("disjoint-storage-roots", include_str!("../../../../../tests/testcases/canonical-evidence/disjoint-storage-roots.fe"), 37),
             ("recursive-captured-rc-read", include_str!("../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-read.fe"), 37),
             ("recursive-captured-rc-base", include_str!("../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-base.fe"), 37),
             ("recursive-captured-rc-loop", include_str!("../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-loop.fe"), 37),
             ("recursive-captured-rc-mutual", include_str!("../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-mutual.fe"), 37),
             ("recursive-captured-rc-fresh-or-base", include_str!("../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-fresh-or-base.fe"), 37),
             ("process-return-release", include_str!("../../../../../tests/testcases/canonical-evidence/process-return-release.fe"), 37),
             ("recursive-captured-rc-nested-break", include_str!("../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-nested-break.fe"), 37),
             ("recursive-captured-rc-nested-targets", include_str!("../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-nested-targets.fe"), 37),
             ("recursive-rc-parameter-origin", include_str!("../../../../../tests/testcases/canonical-evidence/recursive-rc-parameter-origin.fe"), 37),
             ("recursive-captured-rc-tail", include_str!("../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-tail.fe"), 37),
             ("type-result-argument-break-owner-flow", include_str!("../../../../../tests/testcases/canonical-evidence/type-result-argument-break-owner-flow.fe"), 37),
             ("type-result-block-break-owner-flow", include_str!("../../../../../tests/testcases/canonical-evidence/type-result-block-break-owner-flow.fe"), 37),
             ("type-result-statement-break-owner-flow", include_str!("../../../../../tests/testcases/canonical-evidence/type-result-statement-break-owner-flow.fe"), 37),
             ("type-result-branch-break-owner-flow", include_str!("../../../../../tests/testcases/canonical-evidence/type-result-branch-break-owner-flow.fe"), 37),
             ("kind-result-argument-break-owner-flow", include_str!("../../../../../tests/testcases/canonical-evidence/kind-result-argument-break-owner-flow.fe"), 37),
             ("type-result-condition-break-owner-flow", include_str!("../../../../../tests/testcases/canonical-evidence/type-result-condition-break-owner-flow.fe"), 37),
             ("type-result-field-break-owner-flow", include_str!("../../../../../tests/testcases/canonical-evidence/type-result-field-break-owner-flow.fe"), 37),
             ("type-result-normal-effect-owner-flow", include_str!("../../../../../tests/testcases/canonical-evidence/type-result-normal-effect-owner-flow.fe"), 37),
             ("type-result-argument-continue-owner-flow", include_str!("../../../../../tests/testcases/canonical-evidence/type-result-argument-continue-owner-flow.fe"), 37),
             ("type-result-argument-exit", include_str!("../../../../../tests/testcases/canonical-evidence/type-result-argument-exit.fe"), 37),
             ("nonzero-universe", include_str!("../../../../../tests/testcases/canonical-evidence/nonzero-universe.fe"), 37)]
        {
            std::fs::write(dir.join("src/main.fe"), input.replace("source_ssa::", "frontend_metadata::")).unwrap();
            let output = dir.join("api.elf");
            crate::compile_path_to_elf(&dir, &output).unwrap();
            let bytes = std::fs::read(&output).unwrap();
            let result = source_audit_run(&bytes, mode).unwrap();
            assert_eq!(result.0.code(), Some(expected), "{case} {mode}");
            assert!(result.1.is_empty() && result.2.is_empty());
            for command in ["build", "run", "test"] {
                // CLI test entrypoints require exit 0; the combined case checks
                // the exact 37 value before returning success to that harness.
                if command == "test" && expected != 0 {
                    continue;
                }
                let status = crate::run_cli(vec![
                    "neco-rs".into(),
                    command.into(),
                    dir.display().to_string(),
                ])
                .unwrap_or_else(|e| panic!("{case} {mode} {command}: {e}"));
                assert_eq!(
                    status,
                    if command == "run" { expected } else { 0 },
                    "{case} {mode} {command}"
                );
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_copy_metadata_provenance_supplies_concrete_type_arguments() {
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { #let a = arrayvl_new i32 2i32; array_free a; T } #struct Info : Type[0] { kind : Type[0], value : i32, } #struct Outer : Type[0] { info : Info, } #fn identity : (T : Type[0]) -> (x : T) -> T { x } #fn keep : (info : Info) -> Info { info } #fn recur : (info : Info) -> (n : i32) -> Info { #if i32_eq n 0i32 { info } #else { recur info (i32_sub n 1i32) } }";
    for (name, body) in [
        (
            "field",
            "#let info = Info { kind = meta i32, value = 37i32 }; #let n = identity info.kind 37i32;",
        ),
        (
            "unused-scalar-trap",
            "#let info = Info { kind = meta i32, value = i32_div 1i32 0i32 }; #let n = identity info.kind 37i32;",
        ),
        (
            "nested-field",
            "#let outer = Outer { info = Info { kind = meta i32, value = 37i32 } }; #let n = identity outer.info.kind 37i32;",
        ),
        (
            "callee-result",
            "#let info = keep (Info { kind = meta i32, value = 37i32 }); #let n = identity info.kind 37i32;",
        ),
        (
            "recursive-field-kind",
            "#let info = recur (Info { kind = meta i32, value = 37i32 }) 2i32; #let n = identity info.kind 37i32;",
        ),
        (
            "tuple-binding",
            "#let (T,n) = (meta i32,identity i32 37i32); #let n = identity T n;",
        ),
        (
            "type-binding-shadow",
            "#let T = meta u8; #let T = meta i32; #let n = identity T 37i32;",
        ),
        (
            "struct-destructure",
            "#let Info { kind = T, value = n } = Info { kind = meta i32, value = 37i32 }; #let n = identity T n;",
        ),
        (
            "runtime-same-type",
            "#let info = #if i32_eq 0i32 0i32 { Info { kind = meta i32, value = 1i32 } } #else { Info { kind = meta i32, value = 5i32 } }; #let n = identity info.kind 37i32;",
        ),
        (
            "builtin-payload",
            "#let info = Info { kind = meta i32, value = 37i32 }; #let r = rc_new info.kind 37i32; #let (r,n) = rc_read info.kind r; rc_release info.kind r;",
        ),
        (
            "builtin-element",
            "#let T = meta i32; #let a = arrayvl_new T 1i32; #let a = array_set a 0i32 37i32; #let (a,n) = array_get a 0i32; array_free a;",
        ),
    ] {
        let source = format!(
            "{prelude} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit n; () }}"
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
            let result = source_audit_run(&bytes, name).unwrap();
            assert_eq!(result.0.code(), Some(37), "{name} {mode:?}");
            assert!(result.1.is_empty() && result.2.is_empty());
        }
    }
}

#[test]
fn source_metadata_type_arguments_require_checked_kind_and_static_copy_provenance() {
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #fn identity : (T : Type[0]) -> (x : T) -> T { x }";
    for (name, definitions, body, diagnostic) in [
        (
            "runtime-varying-kind",
            "",
            "#let info = #if i32_eq 0i32 0i32 { Info { kind = meta i32, value = 37i32 } } #else { Info { kind = meta u8, value = 37i32 } }; #let n = identity info.kind 37i32;",
            "static frontend value provenance",
        ),
        (
            "bool-named-import",
            "#use source_ssa::true; #fn true : bool { false }",
            "#let info = #if true { Info { kind = meta i32, value = 37i32 } } #else { Info { kind = meta u8, value = 37i32 } }; #let n = identity info.kind 37i32;",
            "static frontend value provenance",
        ),
        (
            "wrong-field-kind",
            "",
            "#let info = Info { kind = meta i32, value = 37i32 }; #let n = identity info.value 37i32;",
            "must have Type kind",
        ),
        (
            "unknown-field",
            "",
            "#let info = Info { kind = meta i32, value = 37i32 }; #let n = identity info.missing 37i32;",
            "unknown field type argument",
        ),
        (
            "inline-field-effects",
            "",
            "#let n = identity (Info { kind = meta i32, value = 37i32 }).kind 37i32;",
            "initialized Copy binding",
        ),
        (
            "linear-field-projection",
            "#struct Owned : Type[0] { kind : Type[0], values : ArrayVL i32, }",
            "#let info = Owned { kind = meta i32, values = arrayvl_new i32 1i32 }; #let n = identity info.kind 37i32;",
            "requires a Copy binding",
        ),
        (
            "unknown-parameter-kind",
            "#fn read : (info : Info) -> i32 { identity info.kind 37i32 }",
            "#let n = read (Info { kind = meta i32, value = 37i32 });",
            "static frontend value provenance",
        ),
    ] {
        let source = format!(
            "{prelude} {definitions} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit n; () }}"
        );
        let error = normal_package_bytes(&package(&source))
            .err()
            .unwrap_or_else(|| panic!("{name} accepted"));
        assert!(error.to_string().contains(diagnostic), "{name}: {error}");
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_grouped_and_bare_io_calls_execute_their_effects_once() {
    for (name, signature, body) in [
        ("bare", "()", "noop;"),
        ("grouped-bare", "()", "(noop);"),
        ("bound-bare", "()", "#let _ : () <- noop;"),
        ("bound-grouped-bare", "()", "#let _ : () <- (noop);"),
        ("grouped-application", "(u : ()) -> ()", "(noop ());"),
        (
            "bound-grouped-application",
            "(u : ()) -> ()",
            "#let _ : () <- (noop ());",
        ),
    ] {
        let source = format!(
            "#fn noop : {signature} #with IO {{ #let fd : StandardDescriptor <- IO::stdout; #let _ : i32 <- IO::sys_write fd \"x\" 1i32; () }} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit 37i32; () }}"
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
            let result = source_audit_run(&bytes, name).unwrap();
            assert_eq!(result.0.code(), Some(37), "{name} {mode:?}");
            assert_eq!(result.1, b"x");
            assert!(result.2.is_empty());
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_metadata_type_argument_provenance_does_not_repeat_effects_or_force_scalars() {
    use std::{os::unix::fs::PermissionsExt, process::Command};
    let dir = std::env::temp_dir().join(format!(
        "neco-metadata-provenance-effects-{}",
        std::process::id()
    ));
    std::fs::create_dir(&dir).unwrap();
    for (name, body) in [
        (
            "reconstructed-result",
            "#let info = rebuilt (Info { kind = meta i32, value = 34i32 }) 3i32; #let n = identity info.kind info.value;",
        ),
        (
            "loop-result-evidence",
            "#let info = #loop (info : Info = Info { kind = meta i32, value = 34i32 }) (n : i32 = 3i32) { #if i32_eq n 0i32 { #break info; } #else { #continue (Info { kind = info.kind, value = i32_add info.value 1i32 }) (i32_sub n 1i32); }; }; #let n = identity info.kind info.value;",
        ),
        (
            "recursive-result",
            "#let info = recur (Info { kind = meta i32, value = 37i32 }) 3i32; #let n = identity info.kind info.value;",
        ),
        (
            "field",
            "#let info = Info { kind = meta i32, value = i32_div 1i32 0i32 }; #let n = identity info.kind 37i32;",
        ),
        (
            "type-binding",
            "#let T = meta i32; #let n = identity T 37i32;",
        ),
        (
            "tuple-binding",
            "#let (T,n) = (meta i32,37i32); #let n = identity T n;",
        ),
    ] {
        let mut source = format!(
            "#fn meta : (T : Type[0]) -> Type[0] {{ #let a = arrayvl_new i32 2i32; array_free a; T }} #struct Info : Type[0] {{ kind : Type[0], value : i32, }} #fn identity : (T : Type[0]) -> (x : T) -> T {{ x }} #fn recur : (info : Info) -> (n : i32) -> Info {{ #if i32_eq n 0i32 {{ info }} #else {{ recur info (i32_sub n 1i32) }} }} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit n; () }}"
        );
        source.push_str(" #fn rebuilt : (info : Info) -> (n : i32) -> Info { #if i32_eq n 0i32 { info } #else { rebuilt (Info { kind = info.kind, value = i32_add info.value 1i32 }) (i32_sub n 1i32) } }");
        let bytes = normal_package_bytes(&package(&source)).unwrap();
        let binary = dir.join(name);
        std::fs::write(&binary, bytes).unwrap();
        std::fs::set_permissions(&binary, std::fs::Permissions::from_mode(0o755)).unwrap();
        for fail in 0..=1 {
            let output = command_output(
                Command::new("python3")
                    .arg(
                        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                            .join("../../tests/testcases/owned-memory/trace.py"),
                    )
                    .arg(&binary)
                    .arg(fail.to_string()),
            );
            assert!(output.status.success(), "{name}: {output:?}");
            let record = String::from_utf8(output.stdout).unwrap();
            if fail == 0 {
                for expected in [
                    "\"exit\": 37",
                    "\"allocations\": 1",
                    "\"frees\": 1",
                    "\"live\": 0",
                ] {
                    assert!(record.contains(expected), "{name}: {record}");
                }
            } else {
                for expected in [
                    "\"signal\": 4",
                    "\"attempts\": 1",
                    "\"allocations\": 0",
                    "\"live\": 0",
                ] {
                    assert!(record.contains(expected), "{name}: {record}");
                }
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_known_constructor_demand_preserves_selected_pattern_identity() {
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #type Choice : Type[0] { none : Choice, wrap : Info -> Choice, } #type Outer : Type[0] { empty : Outer, nested : Choice -> Outer, } #fn bad : (T : Type[0]) -> (u : ()) -> i32 { bad (T,T) () } #fn keep : (choice : Choice) -> Choice { choice } #fn generic : (T : Type[0]) -> (x : T) -> T { x }";
    for (name, body) in [
        (
            "callee-result",
            "#let choice = keep (Choice::wrap (Info { kind = meta i32, value = 37i32 })); #let n = #match choice { Choice::none => bad i32 (), Choice::wrap info => info.value, };",
        ),
        (
            "generic-callee-result",
            "#let choice = generic Choice (Choice::wrap (Info { kind = meta i32, value = 37i32 })); #let n = #match choice { Choice::none => bad i32 (), Choice::wrap info => info.value, };",
        ),
        (
            "inline-second",
            "#let n = #match Choice::wrap (Info { kind = meta i32, value = 37i32 }) { Choice::none => bad i32 (), Choice::wrap info => info.value, };",
        ),
        (
            "binding",
            "#let choice = Choice::wrap (Info { kind = meta i32, value = 37i32 }); #let n = #match choice { Choice::none => bad i32 (), Choice::wrap info => info.value, };",
        ),
        (
            "shadow",
            "#let choice = Choice::none; #let choice = Choice::wrap (Info { kind = meta i32, value = 37i32 }); #let n = #match choice { Choice::none => bad i32 (), Choice::wrap info => info.value, };",
        ),
        (
            "tuple-snapshot",
            "#let (choice,old) = (Choice::wrap (Info { kind = meta i32, value = 37i32 }),Choice::none); #let choice = #match choice { Choice::wrap info => Choice::wrap info, Choice::none => old, }; #let n = #match choice { Choice::none => bad i32 (), Choice::wrap info => info.value, };",
        ),
        (
            "nested-third",
            "#let choice = Outer::nested (Choice::wrap (Info { kind = meta i32, value = 37i32 })); #let n = #match choice { Outer::empty => bad i32 (), Outer::nested Choice::none => bad i32 (), Outer::nested Choice::wrap info => info.value, };",
        ),
        (
            "runtime-same-tag",
            "#let choice = #if i32_eq 0i32 1i32 { Choice::wrap (Info { kind = meta i32, value = 1i32 }) } #else { Choice::wrap (Info { kind = meta i32, value = 37i32 }) }; #let n = #match choice { Choice::none => bad i32 (), Choice::wrap info => info.value, };",
        ),
        (
            "runtime-ordinary-tag",
            "#let choice = Outer::empty; #let n = #match choice { Outer::nested x => bad i32 (), Outer::empty => 37i32, };",
        ),
    ] {
        let source = format!(
            "{prelude} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit n; () }}"
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
            let result = source_audit_run(&bytes, name).unwrap();
            assert_eq!(result.0.code(), Some(37), "{name} {mode:?}");
            assert!(result.1.is_empty() && result.2.is_empty());
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_recursive_copy_metadata_results_use_finite_return_provenance() {
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #fn read : (info : Info) -> i32 { info.value }";
    for (name, definitions, body) in [
        (
            "reconstructed-field-evidence",
            "#fn recur : (info : Info) -> (n : i32) -> Info { #if i32_eq n 0i32 { info } #else { recur (Info { kind = info.kind, value = i32_add info.value 1i32 }) (i32_sub n 1i32) } } #fn identity : (T : Type[0]) -> (x : T) -> T { x }",
            "#let info = recur (Info { kind = meta i32, value = 35i32 }) 2i32; #let n = identity info.kind info.value;",
        ),
        (
            "nested-projected-result",
            "#struct Outer : Type[0] { info : Info, } #fn recur : (outer : Outer) -> (n : i32) -> Info { #if i32_eq n 0i32 { outer.info } #else { recur (Outer { info = Info { kind = outer.info.kind, value = i32_add outer.info.value 1i32 } }) (i32_sub n 1i32) } } #fn identity : (T : Type[0]) -> (x : T) -> T { x }",
            "#let info = recur (Outer { info = Info { kind = meta i32, value = 35i32 } }) 2i32; #let n = identity info.kind info.value;",
        ),
        (
            "projected-constructor-demand",
            "#type Choice : Type[0] { none : Choice, wrap : Info -> Choice, } #struct Outer : Type[0] { choice : Choice, } #fn recur : (outer : Outer) -> (n : i32) -> Choice { #if i32_eq n 0i32 { outer.choice } #else { recur outer (i32_sub n 1i32) } } #fn bad : (T : Type[0]) -> (u : ()) -> i32 { bad (T,T) () }",
            "#let choice = recur (Outer { choice = Choice::wrap (Info { kind = meta i32, value = 37i32 }) }) 2i32; #let n = #match choice { Choice::none => bad i32 (), Choice::wrap info => info.value, };",
        ),
        (
            "recursive-copy-capture",
            "#use source_ssa::seed; #fn seed : Info { Info { kind = meta i32, value = 37i32 } } #fn recur : (n : i32) -> Info { #if i32_eq n 0i32 { seed } #else { recur (i32_sub n 1i32) } } #fn identity : (T : Type[0]) -> (x : T) -> T { x }",
            "#let info = recur 2i32; #let n = identity info.kind info.value;",
        ),
        (
            "recursive-copy-capture-shadow",
            "#use source_ssa::seed; #fn seed : Info { Info { kind = meta i32, value = 1i32 } } #fn recur : (n : i32) -> Info { #if i32_eq n 0i32 { seed } #else { recur (i32_sub n 1i32) } } #fn ignore : (T : Type[0]) -> (n : i32) -> i32 { n }",
            "#let seed = Info { kind = meta u8, value = 37i32 }; #let info = recur 2i32; #let n = ignore info.kind info.value;",
        ),
        (
            "copy-capture-concrete-type-argument",
            "#use source_ssa::seed; #fn seed : Info { Info { kind = meta i32, value = 37i32 } } #fn ignore : (T : Type[0]) -> (n : i32) -> i32 { n } #fn keep : (u : ()) -> Info { #let info = seed; #let T = info.kind; #let _ = ignore T 37i32; info }",
            "#let info = keep (); #let n = info.value;",
        ),
        (
            "tuple-reconstruction",
            "#fn recur : (pair : (Type[0],i32)) -> (n : i32) -> (Type[0],i32) { #let (T,value) = pair; #if i32_eq n 0i32 { (T,value) } #else { recur (T,i32_add value 1i32) (i32_sub n 1i32) } } #fn identity : (T : Type[0]) -> (x : T) -> T { x }",
            "#let (T,value) = recur (meta i32,35i32) 2i32; #let n = identity T value;",
        ),
        (
            "self",
            "#fn recur : (info : Info) -> (n : i32) -> Info { #if i32_eq n 0i32 { info } #else { recur info (i32_sub n 1i32) } }",
            "#let info = recur (Info { kind = meta i32, value = 37i32 }) 4i32; #let n = read info;",
        ),
        (
            "tuple-whole-return",
            "#fn recur : (pair : (Type[0],i32)) -> (n : i32) -> (Type[0],i32) { #if i32_eq n 0i32 { pair } #else { recur pair (i32_sub n 1i32) } } #fn identity : (T : Type[0]) -> (x : T) -> T { x }",
            "#let (T,n) = recur (meta i32,37i32) 2i32; #let n = identity T n;",
        ),
        (
            "adt-whole-return",
            "#type Choice : Type[0] { none : Choice, wrap : Info -> Choice, } #fn recur : (choice : Choice) -> (n : i32) -> Choice { #if i32_eq n 0i32 { choice } #else { recur choice (i32_sub n 1i32) } }",
            "#let choice = recur (Choice::wrap (Info { kind = meta i32, value = 37i32 })) 2i32; #let n = #match choice { Choice::none => 1i32, Choice::wrap info => info.value, };",
        ),
        (
            "adt-multiple-origins",
            "#type Choice : Type[0] { none : Choice, wrap : Info -> Choice, } #fn recur : (left : Choice) -> (right : Choice) -> (n : i32) -> Choice { #if i32_eq n 0i32 { left } #else { recur right left (i32_sub n 1i32) } }",
            "#let choice = recur (Choice::wrap (Info { kind = meta i32, value = 37i32 })) Choice::none 2i32; #let n = #match choice { Choice::none => 1i32, Choice::wrap info => info.value, };",
        ),
        (
            "swapped-same-metadata",
            "#fn recur : (left : Info) -> (right : Info) -> (n : i32) -> Info { #if i32_eq n 0i32 { left } #else { recur right left (i32_sub n 1i32) } } #fn identity : (T : Type[0]) -> (x : T) -> T { x }",
            "#let info = recur (Info { kind = meta i32, value = 37i32 }) (Info { kind = meta i32, value = 1i32 }) 2i32; #let n = identity info.kind info.value;",
        ),
        (
            "mutual",
            "#fn even : (info : Info) -> (n : i32) -> Info { #if i32_eq n 0i32 { info } #else { odd info (i32_sub n 1i32) } } #fn odd : (info : Info) -> (n : i32) -> Info { #if i32_eq n 0i32 { info } #else { even info (i32_sub n 1i32) } }",
            "#let n = read (even (Info { kind = meta u8, value = 37i32 }) 5i32);",
        ),
        (
            "local-snapshot",
            "#fn recur : (info : Info) -> (n : i32) -> Info { #let saved = info; #if i32_eq n 0i32 { saved } #else { recur saved (i32_sub n 1i32) } }",
            "#let info = recur (Info { kind = meta u8, value = 37i32 }) 4i32; #let n = info.value;",
        ),
        (
            "two-parameters",
            "#fn recur : (left : Info) -> (right : Info) -> (n : i32) -> Info { #if i32_eq n 0i32 { right } #else { recur left right (i32_sub n 1i32) } }",
            "#let info = recur (Info { kind = meta i32, value = 1i32 }) (Info { kind = meta u8, value = 37i32 }) 4i32; #let n = info.value;",
        ),
        (
            "generic-identity",
            "#fn recur : (T : Type[0]) -> (x : T) -> (n : i32) -> T { #if i32_eq n 0i32 { x } #else { recur T x (i32_sub n 1i32) } }",
            "#let info = recur Info (Info { kind = meta u8, value = 37i32 }) 4i32; #let n = info.value;",
        ),
        (
            "binding-match",
            "#fn recur : (info : Info) -> (n : i32) -> Info { #match info { saved => #if i32_eq n 0i32 { saved } #else { recur saved (i32_sub n 1i32) }, } }",
            "#let info = recur (Info { kind = meta i32, value = 37i32 }) 4i32; #let n = info.value;",
        ),
    ] {
        let source = format!(
            "{prelude} {definitions} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit n; () }}"
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
            let result = source_audit_run(&bytes, name).unwrap();
            assert_eq!(result.0.code(), Some(37), "{name} {mode:?}");
            assert!(result.1.is_empty() && result.2.is_empty());
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_dependent_parameter_fields_have_checked_type_evidence() {
    let prelude="#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #fn dependent : (info : Info) -> (x : info.kind) -> info.kind { x }";
    for (name,body) in [
        ("direct","#let n = dependent (Info { kind = meta i32, value = 0i32 }) 37i32;"),
        ("separate-instances","#let a = dependent (Info { kind = meta u8, value = 0i32 }) 7u8; #let n = dependent (Info { kind = meta i32, value = 0i32 }) 37i32;"),
        ("linear-instance","#let r = dependent (Info { kind = meta (Rc i32), value = 0i32 }) (rc_new i32 37i32); #let (r,n) = rc_read i32 r; rc_release i32 r;"),
        ("deferred-unused-scalar","#let n = dependent (Info { kind = meta i32, value = i32_div 1i32 0i32 }) 37i32;"),
    ] {
        let source=format!("{prelude} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit n; () }}");
        for mode in [NativeLinkMode::KernelStart,NativeLinkMode::LibcStart] {
            let mut p=package(&source);p.manifest.native_link_mode=mode;
            let bytes=normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
            assert_eq!(source_audit_run(&bytes,name).unwrap().0.code(),Some(37));
        }
    }
    for body in [
        "#fn invalid : (info : Info) -> info.kind { 37i32 }",
        "#fn invalid : (info : Info) -> i32 { #let n = dependent info 37i32; n }",
        "#fn invalid : (x : info.kind) -> (info : Info) -> info.kind { x }",
        "#fn invalid : (info : Info) -> (x : info.value) -> info.value { x }",
        "#fn invalid : (info : Info) -> (x : info.kind) -> (info.kind,info.kind) { (x,x) }",
        "#fn invalid : (info : Info) -> (x : info.kind) -> info.kind { #let info = Info { kind = meta u8, value = 0i32 }; #let y : info.kind = x; y }",
    ] {
        let source=format!("{prelude} {body} #entrypoint main; #fn main : () {{ () }}");
        assert!(normal_package_bytes(&package(&source)).is_err(),"unconstrained declaration was accepted");
    }
    let source=format!("{prelude} #use source_ssa::seed; #fn seed : Info {{ Info {{ kind = meta i32, value = 0i32 }} }} #fn captured : (u : ()) -> i32 {{ dependent seed 37i32 }} #entrypoint main; #fn main : () #with IO {{ #let seed = Info {{ kind = meta u8, value = 0i32 }}; #let n = captured (); #let _ : () <- IO::sys_exit n; () }}");
    let diagnostic=normal_package_bytes(&package(&source)).unwrap_err().to_string();
    assert!(diagnostic.contains("expected u8, got i32"),"{diagnostic}");
}

#[test]
fn source_recursive_metadata_requires_unique_origin_and_safe_scalar_phase() {
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, }";
    for (name, definitions, body, diagnostic) in [
        (
            "different-origins",
            "#fn recur : (left : Info) -> (right : Info) -> (n : i32) -> Info { #if i32_eq n 0i32 { left } #else { recur right left (i32_sub n 1i32) } }",
            "#let info = recur (Info { kind = meta i32, value = 37i32 }) (Info { kind = meta u8, value = 1i32 }) 2i32;",
            "frontend value graph",
        ),
        (
            "unsafe-deferred-field",
            "#fn recur : (info : Info) -> (n : i32) -> Info { #if i32_eq n 0i32 { info } #else { recur info (i32_sub n 1i32) } }",
            "#let info = recur (Info { kind = meta i32, value = i32_div 1i32 0i32 }) 2i32;",
            "would force a deferred scalar",
        ),
    ] {
        let source = format!(
            "{prelude} {definitions} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit 37i32; () }}"
        );
        let error = normal_package_bytes(&package(&source))
            .unwrap_err()
            .to_string();
        assert!(error.contains(diagnostic), "{name}: {error}");
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_unary_rc_kind_arguments_preserve_application_and_ownership() {
    for (name, definitions, body) in [
        (
            "constructor-result-local-alias",
            "#fn constructor : (u : ()) -> (Type[0] -> Type[0]) { Rc } #fn keep : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> F T { x }",
            "#let F = constructor (); #let G = F; #let r = keep G i32 (rc_new i32 37i32); #let (r,n) = rc_read i32 r; rc_release i32 r;",
        ),
        (
            "nominal-constructor-result",
            "#type Maybe : Type[0] -> Type[0] { none : (T : Type[0]) -> Maybe T, some : (T : Type[0]) -> T -> Maybe T, } #fn constructor : (u : ()) -> (Type[0] -> Type[0]) { Maybe } #fn keep : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> F T { x }",
            "#let F = constructor (); #let choice = keep F i32 (Maybe::some i32 37i32); #let n = #match choice { Maybe::none _ => 1i32, Maybe::some _ n => n, };",
        ),
        (
            "constructor-tuple-result",
            "#fn constructor : (u : ()) -> (Type[0] -> Type[0],i32) { (Rc,37i32) } #fn keep : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> F T { x }",
            "#let (F,value) = constructor (); #let r = keep F i32 (rc_new i32 value); #let (r,n) = rc_read i32 r; rc_release i32 r;",
        ),
        (
            "generic-constructor-local-alias",
            "#fn keep : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> F T { x } #fn forward : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> F T { #let G = F; keep G T x }",
            "#let r = forward Rc i32 (rc_new i32 37i32); #let (r,n) = rc_read i32 r; rc_release i32 r;",
        ),
        (
            "constructor-struct-field",
            "#struct Factory : Type[0] { make : Type[0] -> Type[0], value : i32, } #fn constructor : (u : ()) -> Factory { Factory { make = Rc, value = 37i32 } } #fn keep : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> F T { x }",
            "#let factory = constructor (); #let r = keep factory.make i32 (rc_new i32 factory.value); #let (r,n) = rc_read i32 r; rc_release i32 r;",
        ),
        (
            "leakbox-unused",
            "#fn ignore : (F : Type[0] -> Type[0]) -> (n : i32) -> i32 { n }",
            "#let n = ignore LeakBox 37i32;",
        ),
        (
            "leakbox-used",
            "#fn keep : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> F T { x }",
            "#let r = keep LeakBox i32 (leak_box_new i32 37i32); #let n = leak_box_read i32 r;",
        ),
        (
            "leakbox-alias-recursion",
            "#bind_builtin \"LeakBox\" #as Box; #fn recur : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> (n : i32) -> F T { #if i32_eq n 0i32 { x } #else { recur F T x (i32_sub n 1i32) } }",
            "#let r = recur Box i32 (leak_box_new i32 37i32) 3i32; #let n = leak_box_read i32 r;",
        ),
        (
            "builtin-alias",
            "#bind_builtin \"Rc\" #as Shared; #fn keep : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> F T { x }",
            "#let r = keep Shared i32 (rc_new i32 37i32); #let (r,n) = rc_read i32 r; rc_release i32 r;",
        ),
        (
            "unused",
            "#fn ignore : (F : Type[0] -> Type[0]) -> (n : i32) -> i32 { n }",
            "#let n = ignore Rc 37i32;",
        ),
        (
            "used",
            "#fn keep : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> F T { x }",
            "#let r = keep Rc i32 (rc_new i32 37i32); #let (r,n) = rc_read i32 r; rc_release i32 r;",
        ),
        (
            "forward-kind",
            "#fn keep : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> F T { x } #fn forward : (G : Type[0] -> Type[0]) -> (U : Type[0]) -> (x : G U) -> G U { keep G U x }",
            "#let r = forward Rc i32 (rc_new i32 37i32); #let (r,n) = rc_read i32 r; rc_release i32 r;",
        ),
        (
            "applied-type-argument",
            "#fn identity : (T : Type[0]) -> (x : T) -> T { x } #fn keep : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> F T { identity (F T) x }",
            "#let r = keep Rc i32 (rc_new i32 37i32); #let (r,n) = rc_read i32 r; rc_release i32 r;",
        ),
        (
            "recursive-kind",
            "#fn recur : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> (n : i32) -> F T { #if i32_eq n 0i32 { x } #else { recur F T x (i32_sub n 1i32) } }",
            "#let r = recur Rc i32 (rc_new i32 37i32) 3i32; #let (r,n) = rc_read i32 r; rc_release i32 r;",
        ),
    ] {
        let source = format!(
            "{definitions} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit n; () }}"
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
            let result = source_audit_run(&bytes, name).unwrap();
            assert_eq!(result.0.code(), Some(37), "{name} {mode:?}");
            assert!(result.1.is_empty() && result.2.is_empty());
        }
    }
}

#[test]
fn source_kind_arguments_are_checked_in_every_declaration() {
    for (name, definitions, body, diagnostic) in [
        (
            "universe-domain",
            "#fn bad : (F : Type[1] -> Type[0]) -> i32 { 37i32 }",
            "#let n = bad Rc;",
            "kind mismatch",
        ),
        (
            "universe-result",
            "#fn bad : (F : Type[0] -> Type[1]) -> i32 { 37i32 }",
            "#let n = bad Rc;",
            "kind mismatch",
        ),
        (
            "nominal-shadow",
            "#type Rc : Type[0] { custom : Rc, } #fn ignore : (F : Type[0] -> Type[0]) -> (n : i32) -> i32 { n }",
            "#let n = ignore Rc 37i32;",
            "builtin type constructor identity",
        ),
        (
            "value-shadow",
            "#fn ignore : (F : Type[0] -> Type[0]) -> (n : i32) -> i32 { n }",
            "#let Rc = 1i32; #let n = ignore Rc 37i32;",
            "shadowed",
        ),
        (
            "scalar-kind",
            "#fn ignore : (F : Type[0] -> Type[0]) -> (n : i32) -> i32 { n }",
            "#let n = ignore i32 37i32;",
            "type constructor argument",
        ),
        (
            "domain",
            "#fn bad : (F : i32 -> Type[0]) -> i32 { 37i32 }",
            "",
            "kind parameter must be Type",
        ),
        (
            "arity",
            "#fn bad : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T T) -> F T T { x }",
            "",
            "kind/arity mismatch",
        ),
        (
            "unapplied",
            "#fn bad : (F : Type[0] -> Type[0]) -> (x : F) -> F { x }",
            "",
            "kind/arity mismatch",
        ),
        (
            "constructor-as-type",
            "#fn ignore : (T : Type[0]) -> (n : i32) -> i32 { n } #fn bad : (F : Type[0] -> Type[0]) -> i32 { ignore F 37i32 }",
            "",
            "kind/arity mismatch",
        ),
        (
            "scalar-type-applied",
            "#fn bad : (T : Type[0]) -> (x : T i32) -> T i32 { x }",
            "",
            "kind/arity mismatch",
        ),
        (
            "discard-owner",
            "#fn bad : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> () { #let _ = x; () }",
            "",
            "unconsumed owned",
        ),
        (
            "duplicate-owner",
            "#fn bad : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> (F T,F T) { (x,x) }",
            "",
            "moved",
        ),
    ] {
        let source = format!("{definitions} #entrypoint main; #fn main : () {{ {body} () }}");
        let error = normal_package_bytes(&package(&source))
            .unwrap_err()
            .to_string();
        assert!(error.contains(diagnostic), "{name}: {error}");
    }
}

#[test]
fn source_constructor_demand_retains_all_arm_checks_and_unknown_dispatch() {
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #type Choice : Type[0] { none : Choice, wrap : Info -> Choice, }";
    for (name, body, diagnostic) in [
        (
            "type",
            "#let n = #match Choice::wrap (Info { kind = meta i32, value = 37i32 }) { Choice::none => bool_not 1i32, Choice::wrap info => info.value, };",
            "error[ETYPE001]: type mismatch: expected bool, got i32",
        ),
        (
            "owner",
            "#let a = arrayvl_new i32 1i32; #let n = #match Choice::wrap (Info { kind = meta i32, value = 37i32 }) { Choice::none => 1i32, Choice::wrap info => { array_free a; info.value }, };",
            "ownership:",
        ),
        (
            "effect",
            "#let n = #match Choice::wrap (Info { kind = meta i32, value = 37i32 }) { Choice::none => { #let _ : () <- IO::sys_exit 1i32; 1i32 }, Choice::wrap info => info.value, };",
            "error[EEFFECT001]: IO expression must be bound with <-; memory operations do not hide argument effects",
        ),
    ] {
        let source = format!("{prelude} #entrypoint main; #fn main : () {{ {body} () }}");
        let error = normal_package_bytes(&package(&source))
            .unwrap_err()
            .to_string();
        assert!(error.contains(diagnostic), "{name}: {error}");
    }
    let source = "#type Choice : Type[0] { none : Choice, wrap : i32 -> Choice, } #fn choose : (b : bool) -> Choice { #if b { Choice::none } #else { Choice::wrap 37i32 } } #fn bad : (T : Type[0]) -> (u : ()) -> i32 { bad (T,T) () } #entrypoint main; #fn main : () #with IO { #let choice = choose false; #let n = #match choice { Choice::none => bad i32 (), Choice::wrap n => n, }; #let _ : () <- IO::sys_exit n; () }";
    let error = normal_package_bytes(&package(source))
        .unwrap_err()
        .to_string();
    assert!(
        error.contains("non-finite function specialization expansion"),
        "{error}"
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_recursive_rc_kind_abi_preserves_counts_and_heap_failure() {
    use std::{os::unix::fs::PermissionsExt, process::Command};
    let source = "#fn recur : (F : Type[0] -> Type[0]) -> (T : Type[0]) -> (x : F T) -> (n : i32) -> F T { #if i32_eq n 0i32 { x } #else { recur F T x (i32_sub n 1i32) } } #entrypoint main; #fn main : () #with IO { #let r = recur Rc i32 (rc_new i32 37i32) 3i32; #let (r,n) = rc_read i32 r; rc_release i32 r; #let _ : () <- IO::sys_exit n; () }";
    let dir = std::env::temp_dir().join(format!("neco-recursive-rc-kind-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    let binary = dir.join("fixture");
    std::fs::write(&binary, normal_package_bytes(&package(source)).unwrap()).unwrap();
    std::fs::set_permissions(&binary, std::fs::Permissions::from_mode(0o755)).unwrap();
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/owned-memory");
    let output = command_output(
        Command::new("python3")
            .arg(root.join("trace-rc-counts.py"))
            .arg(&binary),
    );
    assert!(output.status.success(), "{output:?}");
    let record = String::from_utf8(output.stdout).unwrap();
    for (field, value) in [
        ("exit", 37),
        ("allocations", 1),
        ("frees", 1),
        ("initializes", 1),
        ("retains", 0),
        ("releases", 1),
    ] {
        assert!(
            record.contains(&format!("\"{field}\": {value}")),
            "{record}"
        );
    }
    let output = command_output(
        Command::new("python3")
            .arg(root.join("trace.py"))
            .arg(&binary)
            .arg("1"),
    );
    assert!(output.status.success(), "{output:?}");
    let record = String::from_utf8(output.stdout).unwrap();
    for expected in [
        "\"exit\": 101",
        "\"attempts\": 1",
        "\"allocations\": 0",
        "\"live\": 0",
    ] {
        assert!(record.contains(expected), "{record}");
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_copy_metadata_loop_states_keep_static_fields_and_runtime_state() {
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #type Choice : Type[0] { none : Choice, wrap : Info -> Choice, }";
    for (name, body) in [
        (
            "break-field-type-evidence",
            "#let info = #loop (info : Info = Info { kind = meta i32, value = 37i32 }) { #break info; }; #let n = identity info.kind info.value;",
        ),
        (
            "backedge-field-type-evidence",
            "#let info = #loop (info : Info = Info { kind = meta i32, value = 33i32 }) (n : i32 = 4i32) { #if i32_eq n 0i32 { #break info; } #else { #continue Info { kind = info.kind, value = i32_add info.value 1i32 } (i32_sub n 1i32); }; }; #let n = identity info.kind info.value;",
        ),
        (
            "match-control-field-type-evidence",
            "#let info = #loop (info : Info = Info { kind = meta i32, value = 35i32 }) (n : i32 = 2i32) { #let step = #if i32_eq n 0i32 { Step::done } #else { Step::next }; #match step { Step::done => { #break info; }, Step::next => { #continue (Info { kind = info.kind, value = i32_add info.value 1i32 }) (i32_sub n 1i32); }, }; }; #let n = identity info.kind info.value;",
        ),
        (
            "zero-iterations",
            "#let info = #loop (info : Info = Info { kind = meta i32, value = 37i32 }) { #break info; }; #let n = info.value;",
        ),
        (
            "scalar-state",
            "#let info = #loop (info : Info = Info { kind = meta i32, value = 33i32 }) (n : i32 = 4i32) { #if i32_eq n 0i32 { #break info; } #else { #continue Info { kind = meta i32, value = i32_add info.value 1i32 } (i32_sub n 1i32); }; }; #let n = info.value;",
        ),
        (
            "variant-state",
            "#let choice = #loop (choice : Choice = #if i32_eq 0i32 1i32 { Choice::none } #else { Choice::wrap (Info { kind = meta i32, value = 37i32 }) }) (count : i32 = 2i32) { #if i32_eq count 0i32 { #break choice; }; #let next = #match choice { Choice::none => Choice::wrap (Info { kind = meta i32, value = 37i32 }), Choice::wrap info => Choice::none, }; #continue next (i32_sub count 1i32); }; #let n = #match choice { Choice::none => 1i32, Choice::wrap info => info.value, };",
        ),
        (
            "tuple-state",
            "#let (T,n) = #loop (pair : (Type[0],i32) = (meta i32,33i32)) (count : i32 = 4i32) { #let (T,n) = pair; #if i32_eq count 0i32 { #break (T,n); } #else { #continue (T,i32_add n 1i32) (i32_sub count 1i32); }; };",
        ),
    ] {
        let source = format!(
            "{prelude} #type Step : Type[0] {{ done : Step, next : Step, }} #fn identity : (T : Type[0]) -> (x : T) -> T {{ x }} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit n; () }}"
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
            let result = source_audit_run(&bytes, name).unwrap();
            assert_eq!(result.0.code(), Some(37), "{name} {mode:?}");
            assert!(result.1.is_empty() && result.2.is_empty());
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_rc_metadata_payloads_preserve_shapes_and_real_owner_handles() {
    use std::{os::unix::fs::PermissionsExt, process::Command};
    let dir = std::env::temp_dir().join(format!("neco-rc-metadata-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    let trace_root =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/owned-memory");
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #fn identity : (T : Type[0]) -> (x : T) -> T { x }";
    for (name, definitions, body) in [
        (
            "recursive-global-capture",
            "#use source_ssa::seed; #fn seed : Rc Info { rc_new Info (Info { kind = meta i32, value = 37i32 }) } #fn recur : (n : i32) -> Rc Info { #if i32_eq n 0i32 { seed } #else { recur (i32_sub n 1i32) } }",
            "#let r = recur 2i32; #let (r,info) = rc_read Info r; #let n = identity info.kind info.value; rc_release Info r;",
        ),
        (
            "read",
            "",
            "#let r = rc_new Info (Info { kind = meta i32, value = 37i32 }); #let (r,info) = rc_read Info r; #let n = identity info.kind info.value; rc_release Info r;",
        ),
        (
            "share",
            "",
            "#let r = rc_new Info (Info { kind = meta i32, value = 37i32 }); #let (r,s) = rc_share Info r; #let (s,info) = rc_read Info s; rc_release Info r; #let n = identity info.kind info.value; rc_release Info s;",
        ),
        (
            "global-capture",
            "#use source_ssa::seed; #fn seed : Rc Info { rc_new Info (Info { kind = meta i32, value = 37i32 }) } #fn peek : (u : ()) -> i32 { #let (r,info) = rc_read Info seed; #let n = identity info.kind info.value; rc_release Info r; n }",
            "#let n = peek ();",
        ),
        (
            "variant-storage",
            "#type Choice : Type[0] { none : Choice, wrap : Info -> Choice, }",
            "#let r = #if i32_eq 0i32 1i32 { rc_new Choice Choice::none } #else { rc_new Choice (Choice::wrap (Info { kind = meta i32, value = 37i32 })) }; #let (r,choice) = rc_read Choice r; #let n = #match choice { Choice::none => 1i32, Choice::wrap info => info.value, }; rc_release Choice r;",
        ),
        (
            "recursive",
            "#fn recur : (r : Rc Info) -> (n : i32) -> Rc Info { #if i32_eq n 0i32 { r } #else { recur r (i32_sub n 1i32) } }",
            "#let r = recur (rc_new Info (Info { kind = meta i32, value = 37i32 })) 4i32; #let (r,info) = rc_read Info r; #let n = identity info.kind info.value; rc_release Info r;",
        ),
        (
            "callee",
            "#fn keep : (r : Rc Info) -> Rc Info { r }",
            "#let r = keep (rc_new Info (Info { kind = meta i32, value = 37i32 })); #let (r,info) = rc_read Info r; #let n = identity info.kind info.value; rc_release Info r;",
        ),
    ] {
        let source = format!(
            "{prelude} {definitions} #entrypoint main; #fn main : () #with IO {{ {body} #let _ : () <- IO::sys_exit n; () }}"
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
            let result = source_audit_run(&bytes, name).unwrap();
            assert_eq!(result.0.code(), Some(37), "{name} {mode:?}");
            assert!(result.1.is_empty() && result.2.is_empty());
            if mode == NativeLinkMode::KernelStart {
                let binary = dir.join(name);
                std::fs::write(&binary, &bytes).unwrap();
                std::fs::set_permissions(&binary, std::fs::Permissions::from_mode(0o755)).unwrap();
                let output = command_output(
                    Command::new("python3")
                        .arg(trace_root.join("trace-rc-counts.py"))
                        .arg(&binary)
                        .arg(if name == "variant-storage" {
                            "40"
                        } else {
                            "32"
                        }),
                );
                assert!(output.status.success(), "{name}: {output:?}");
                let record = String::from_utf8(output.stdout).unwrap();
                for (field, expected) in [
                    ("exit", 37),
                    ("allocations", 1),
                    ("frees", 1),
                    ("initializes", 1),
                    ("retains", usize::from(name == "share")),
                    ("releases", if name == "share" { 2 } else { 1 }),
                ] {
                    assert!(
                        record.contains(&format!("\"{field}\": {expected}")),
                        "{name}: {record}"
                    );
                }
                let output = command_output(
                    Command::new("python3")
                        .arg(trace_root.join("trace.py"))
                        .arg(&binary)
                        .arg("1"),
                );
                assert!(output.status.success(), "{name}: {output:?}");
                let record = String::from_utf8(output.stdout).unwrap();
                for expected in [
                    "\"exit\": 101",
                    "\"attempts\": 1",
                    "\"allocations\": 0",
                    "\"live\": 0",
                ] {
                    assert!(record.contains(expected), "{name}: {record}");
                }
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn source_metadata_graphs_reject_unknown_edges_and_changing_invariants() {
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], value : i32, } #fn identity : (T : Type[0]) -> (x : T) -> T { x }";
    for (name, definitions, body, diagnostic) in [
        (
            "capture-kind-shadow",
            "#use source_ssa::seed; #fn seed : Info { Info { kind = meta i32, value = 37i32 } } #fn peek : (u : ()) -> i32 { #let info = seed; identity info.kind info.value }",
            "#let seed = Info { kind = meta u8, value = 37i32 }; #let n = peek ();",
            "expected u8, got i32",
        ),
        (
            "unsupported-normal-edge",
            "#fn recur : (info : Info) -> (n : i32) -> Info { #if i32_eq n 0i32 { info } #else { recur (Info { kind = meta u8, value = 1i32 }) (i32_sub n 1i32) } }",
            "#let info = recur (Info { kind = meta i32, value = 37i32 }) 1i32; #let n = identity info.kind 37i32;",
            "static frontend value provenance",
        ),
        (
            "loop-kind",
            "",
            "#loop (info : Info = Info { kind = meta i32, value = 37i32 }) { #continue (Info { kind = meta u8, value = 1i32 }); };",
            "loop backedge changes",
        ),
        (
            "rc-deferred-trap",
            "",
            "#let r = rc_new Info (Info { kind = meta i32, value = i32_div 1i32 0i32 }); rc_release Info r;",
            "would force a deferred scalar",
        ),
        (
            "rc-kind-join",
            "",
            "#let r = #if i32_eq 0i32 1i32 { rc_new Info (Info { kind = meta i32, value = 37i32 }) } #else { rc_new Info (Info { kind = meta u8, value = 37i32 }) }; rc_release Info r;",
            "frontend value shapes differ",
        ),
        (
            "uncalled-dependent-declaration",
            "#fn bad : (info : Info) -> i32 { identity info.kind 37i32 }",
            "",
            "static frontend value provenance",
        ),
    ] {
        let source =
            format!("{prelude} {definitions} #entrypoint main; #fn main : () {{ {body} () }}");
        let error = normal_package_bytes(&package(&source))
            .unwrap_err()
            .to_string();
        assert!(error.contains(diagnostic), "{name}: {error}");
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_metadata_joins_keep_actual_global_alias_masks() {
    use std::{os::unix::fs::PermissionsExt, process::Command};
    let source = "#fn meta : (T : Type[0]) -> Type[0] { #let a = arrayvl_new i32 2i32; array_free a; T } #struct Owned : Type[0] { kind : Type[0], values : ArrayVL i32, } #type Choice : Type[0] { wrap : Owned -> Choice, } #use source_ssa::seed; #fn seed : ArrayVL i32 { arrayvl_new i32 1i32 } #entrypoint main; #fn main : () #with IO { #let choice = #if i32_eq 0i32 1i32 { Choice::wrap (Owned { kind = meta i32, values = arrayvl_new i32 2i32 }) } #else { Choice::wrap (Owned { kind = meta i32, values = seed }) }; #let info = #match choice { Choice::wrap info => info, }; #let Owned { kind = T, values = a } = info; #let (a,n) = array_len a; array_free a; #let _ : () <- IO::sys_exit n; () }";
    let dir = std::env::temp_dir().join(format!("neco-metadata-alias-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let mut p = package(source);
        p.manifest.native_link_mode = mode;
        let bytes = normal_package_bytes(&p).unwrap();
        let result = source_audit_run(&bytes, "metadata-alias").unwrap();
        assert_eq!(result.0.code(), Some(1));
        assert!(result.1.is_empty() && result.2.is_empty());
        if mode == NativeLinkMode::KernelStart {
            let binary = dir.join("fixture");
            std::fs::write(&binary, &bytes).unwrap();
            std::fs::set_permissions(&binary, std::fs::Permissions::from_mode(0o755)).unwrap();
            let trace = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
                .join("../../tests/testcases/owned-memory/trace.py");
            for fail in 0..=3 {
                // Once initialized, a process-lifetime global alias survives a
                // fatal later allocation failure; this is not cleanup repair.
                let live = usize::from(fail >= 2);
                let output = command_output(
                    Command::new("python3")
                        .arg(&trace)
                        .arg(&binary)
                        .arg(fail.to_string())
                        .arg(live.to_string()),
                );
                assert!(output.status.success(), "fail={fail}: {output:?}");
                let record = String::from_utf8(output.stdout).unwrap();
                let expected = if fail == 0 {
                    vec![("exit", 1), ("allocations", 3), ("frees", 3), ("live", 0)]
                } else {
                    vec![
                        (
                            if fail == 3 { "exit" } else { "signal" },
                            if fail == 3 { 101 } else { 4 },
                        ),
                        ("attempts", fail),
                        ("allocations", fail - 1),
                        ("frees", usize::from(fail == 3)),
                        ("live", live),
                    ]
                };
                for (field, expected) in expected {
                    assert!(
                        record.contains(&format!("\"{field}\": {expected}")),
                        "fail={fail}: {record}"
                    );
                }
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_metadata_capture_type_arguments_use_the_actual_snapshot() {
    for (name, definitions, result) in [
        (
            "function-offset",
            "#fn identity : (u : ()) -> (T : Type[0]) -> (x : T) -> T { x }",
            "identity () info.kind info.value",
        ),
        (
            "builtin",
            "",
            "{ #let r = rc_new info.kind info.value; #let (r,n) = rc_read i32 r; rc_release i32 r; n }",
        ),
    ] {
        for kind in ["i32", "u8"] {
            let source = format!(
                "#fn meta : (T : Type[0]) -> Type[0] {{ T }} #struct Info : Type[0] {{ kind : Type[0], value : i32, }} {definitions} #use source_ssa::seed; #fn seed : Info {{ Info {{ kind = meta i32, value = 1i32 }} }} #fn peek : (u : ()) -> i32 {{ #let info = seed; {result} }} #entrypoint main; #fn main : () #with IO {{ #let seed = Info {{ kind = meta {kind}, value = 37i32 }}; #let n = peek (); #let _ : () <- IO::sys_exit n; () }}"
            );
            for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
                let mut p = package(&source);
                p.manifest.native_link_mode = mode;
                if kind == "u8" {
                    let error = normal_package_bytes(&p).unwrap_err().to_string();
                    assert!(
                        error.contains("expected u8, got i32"),
                        "{name} {mode:?}: {error}"
                    );
                } else {
                    let bytes = normal_package_bytes(&p).unwrap();
                    let result = source_audit_run(&bytes, name).unwrap();
                    assert_eq!(result.0.code(), Some(37), "{name} {mode:?}");
                    assert!(result.1.is_empty() && result.2.is_empty());
                }
            }
        }
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_rc_array_storage_does_not_invent_frontend_type_evidence() {
    let prelude = "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], child : Rc i32, } #bind_builtin \"rc_read:Info\" #as info_read; #use source_ssa::seed; #fn seed : Rc i32 { rc_new i32 37i32 }";
    let stored = "#let p = rc_new Info (Info { kind = meta i32, child = seed }); #let a = arrayvl_new (Rc Info) 1i32; #let a = array_set a 0i32 p; #let (a,p) = array_share_get a 0i32; array_free a;";
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let source = format!("{prelude} #entrypoint main; #fn main : () #with IO {{ {stored} rc_release Info p; rc_release i32 seed; #let _ : () <- IO::sys_exit 37i32; () }}");
        let mut p = package(&source);
        p.manifest.native_link_mode = mode;
        let bytes = normal_package_bytes(&p).unwrap();
        assert_eq!(source_audit_run(&bytes, "rc-array-metadata-storage").unwrap().0.code(), Some(37));
    }
    let source = format!("{prelude} #entrypoint main; #fn main : () #with IO {{ {stored} #let (p,info) = info_read p; rc_release Info p; #let (child,n) = rc_read i32 info.child; rc_release i32 child; rc_release i32 seed; #let _ : () <- IO::sys_exit n; () }}");
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let mut p = package(&source); p.manifest.native_link_mode = mode;
        let bytes = normal_package_bytes(&p).unwrap();
        assert_eq!(source_audit_run(&bytes,"rc-array-proved-storage").unwrap().0.code(),Some(37));
    }
    let source = source.replace("#let a = arrayvl_new (Rc Info) 1i32;", "#let a = slots;");
    let source = format!("#use source_ssa::slots; #fn slots : ArrayVL (Rc Info) {{ arrayvl_new (Rc Info) 1i32 }} {source}");
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let mut p = package(&source); p.manifest.native_link_mode = mode;
        let bytes = normal_package_bytes(&p).unwrap();
        assert_eq!(source_audit_run(&bytes,"rc-array-shared-proved-storage").unwrap().0.code(),Some(37));
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_rc_array_parent_alias_probe_runs_in_both_startups() {
    let prelude = "#use source_ssa::seed; #use source_ssa::slots; #fn seed : Rc i32 { rc_new i32 37i32 } #fn slots : ArrayVL (Rc (Rc i32)) { arrayvl_new (Rc (Rc i32)) 3i32 }";
    for container in ["slots", "arrayvl_new (Rc (Rc i32)) 3i32"] {
        let source = format!("{prelude} #entrypoint main; #fn main : () #with IO {{ #let parent = rc_new (Rc i32) seed; #let a = array_set ({container}) 2i32 parent; #let (a,parent) = array_share_get a 2i32; array_free a; rc_release (Rc i32) parent; #let (s,n) = rc_read i32 seed; rc_release i32 s; #let _ : () <- IO::sys_exit n; () }}");
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap();
            assert_eq!(source_audit_run(&bytes, "rc-array-parent-alias").unwrap().0.code(), Some(37));
        }
    }
}
