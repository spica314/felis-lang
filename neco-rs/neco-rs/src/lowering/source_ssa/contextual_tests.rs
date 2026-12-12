use super::*;
use std::{os::unix::fs::PermissionsExt, process::Command};

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_canonical_writer_and_universe_probes() {
    for source in [
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/global-loop-uniform-proof.fe"
        ),
        include_str!("../../../../../tests/testcases/canonical-evidence/nonzero-universe.fe"),
        include_str!("../../../../../tests/testcases/canonical-evidence/dependent-type-result.fe"),
        include_str!("../../../../../tests/testcases/canonical-evidence/recursive-array-writer.fe"),
    ] {
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{source}: {e}"));
            static NEXT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
            let path = std::env::temp_dir().join(format!(
                "neco-canonical-{}-{}.elf",
                std::process::id(),
                NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
            ));
            std::fs::write(&path, bytes).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            let output = command_output(&mut Command::new(&path));
            assert_eq!(output.status.code(), Some(37), "{mode:?}: {output:?}");
            std::fs::remove_file(path).unwrap();
        }
    }
}

#[test]
fn source_exact_universe_declarations_and_calls() {
    let prefix = "#fn id1 : (T : Type[1]) -> Type[1] { T } #fn id2 : (T : Type[2]) -> Type[2] { T } #fn up1 : Type[1] {Type[0]} #fn up2 : Type[2] {Type[1]} #struct HigherInfo : Type[0] {kind:Type[1],} #type UniverseTag : (U:Type[1]) -> Type[0] {value:(U:Type[1]) -> i32 -> UniverseTag U,}";
    for body in [
        "()",
        "#let T = id1 Type[0]; ()",
        "#let T = id2 Type[1]; ()",
        "#let T = up1; #let U = up2; ()",
    ] {
        let source = format!("{prefix} #entrypoint main; #fn main : () {{ {body} }}");
        normal_package_bytes(&package(&source)).unwrap_or_else(|e| panic!("{source}: {e}"));
    }
    let source = format!(
        "{prefix} #entrypoint main; #fn main : () {{ #let info = HigherInfo {{kind=up1}}; #let tag = UniverseTag::value Type[0] 37i32; () }}"
    );
    normal_package_bytes(&package(&source)).unwrap();
    let source = format!(
        "{prefix} #entrypoint main; #fn main : () #with IO {{ #let tag = UniverseTag::value Type[0] 37i32; #let n = #match tag {{UniverseTag::value U n => n,}}; #let _ : () <- IO::sys_exit n; () }}"
    );
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let mut p = package(&source);
        p.manifest.native_link_mode = mode;
        let bytes = normal_package_bytes(&p).unwrap();
        let (status, stdout, stderr) = source_audit_run(&bytes, "exact-universe-nominal").unwrap();
        assert_eq!(status.code(), Some(37));
        assert!(stdout.is_empty() && stderr.is_empty());
    }
    for source in [
        "#fn wrong : (T : Type[1]) -> Type[0] { T }",
        "#fn wrong : (T : Type[0]) -> Type[1] { T }",
        "#fn wrong : Type[1] { i32 }",
        "#fn wrong : () { #let T = id1 i32; () }",
        "#fn wrong : () { #let T = id1 Type[1]; () }",
        "#fn wrong : () { #let T = id2 Type[0]; () }",
        "#fn wrong : () { #let T = id0 Type[0]; () }",
        "#fn wrong : (r : Rc Type[0]) -> Rc Type[0] {r}",
        "#fn wrong : (r : Rc Type[1]) -> Rc Type[1] {r}",
        "#fn wrong : () { #let info = HigherInfo {kind=id0 i32}; () }",
        "#fn wrong : () { #let tag = UniverseTag::value i32 37i32; () }",
    ] {
        let source = format!(
            "{prefix} #fn id0 : (T : Type[0]) -> Type[0] {{ T }} {source} #entrypoint main; #fn main : () {{ () }}"
        );
        assert!(
            normal_package_bytes(&package(&source)).is_err(),
            "accepted {source}"
        );
    }
}

#[test]
fn source_type_result_annotations_use_checked_projection_equality() {
    let prefix = "#fn meta : (T : Type[0]) -> Type[0] {T} #struct Info : Type[0] {kind : Type[0],} #struct Other : Type[0] {kind : Type[0],} #fn select : (info : Info) -> Type[0] {info.kind} #fn same : (info : Info) -> (value : select info) -> select info {value}";
    let source = format!(
        "{prefix} #entrypoint main; #fn main : () {{ #let n = same (Info {{kind=meta i32}}) 37i32; #let b = same (Info {{kind=meta u8}}) 37u8; () }}"
    );
    normal_package_bytes(&package(&source)).unwrap();
    for declaration in [
        "#fn bad : (info : Info) -> select info {37i32}",
        "#fn bad : (info : Info) -> (other : Info) -> (value : select info) -> select other {value}",
        "#fn bad : (info : Other) -> (value : select info) -> select info {value}",
        "#fn bad : (value : select info) -> (info : Info) -> select info {value}",
        "#fn bad : () { #let x = same (Info {kind=meta u8}) 37i32; () }",
        "#fn bad : (info : Info) -> (value : select info) -> select info { #let info = Info {kind=meta i32}; #let n : select info = value; n }",
    ] {
        let source = format!("{prefix} {declaration} #entrypoint main; #fn main : () {{ () }}");
        assert!(
            normal_package_bytes(&package(&source)).is_err(),
            "accepted {declaration}"
        );
    }
}

#[test]
fn source_writer_equations_keep_conflicts_and_shadowed_bool_edges() {
    let source =
        include_str!("../../../../../tests/testcases/canonical-evidence/recursive-array-writer.fe");
    let write = "#let b = slots; #let b = array_set b 0i32 (rc_new Info (Info {kind=meta u8,child=seed})); array_free b;";
    for (name, source) in [
        (
            "conflicting-recursive-write",
            source.replace("kind=meta i32", "kind=meta u8"),
        ),
        (
            "different-global-alias",
            source.replace("{ #if i32_eq n", &format!("{{ {write} #if i32_eq n")),
        ),
        (
            "shadowed-false",
            source.replace(
                "{ #if i32_eq n",
                &format!("{{ #let false = bool_not true; #if false {{{write}}}; #if i32_eq n"),
            ),
        ),
    ] {
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            assert!(
                normal_package_bytes(&p).is_err(),
                "{name} {mode:?} accepted"
            );
        }
    }
    // A literal unselected arm remains checked but does not add a runtime writer.
    let source = source.replace(
        "{ #if i32_eq n",
        &format!("{{ #if false {{{write}}}; #if i32_eq n"),
    );
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let mut p = package(&source);
        p.manifest.native_link_mode = mode;
        let bytes = normal_package_bytes(&p).unwrap();
        let (status, stdout, stderr) = source_audit_run(&bytes, "writer-literal-false").unwrap();
        assert_eq!(status.code(), Some(37));
        assert!(stdout.is_empty() && stderr.is_empty());
    }
}

#[test]
fn source_context_growth_keeps_finite_rebinding_and_rejects_structural_growth() {
    let source = "#fn meta:(T:Type[0])->Type[0]{T} #fn pair:(T:Type[0])->Type[0]{meta (T,T)} #struct Info:Type[0]{kind:Type[0],} #use source_ssa::seed; #fn seed:Info{Info{kind=meta i32}} #fn grow:(n:i32)->i32{#let info=seed; #let seed=Info{kind=pair info.kind}; grow (i32_sub n 1i32)} #entrypoint main; #fn main:() #with IO{#let n=grow 1i32; #let _:() <- IO::sys_exit n; ()}";
    let error = normal_package_bytes(&package(source))
        .unwrap_err()
        .to_string();
    assert!(
        error.contains("non-finite contextual frontend evidence"),
        "{error}"
    );
    // This call graph is finite, although its generated program does not return.
    // The new binding is a constant snapshot, not a growing use of its predecessor.
    let source = source.replace("pair info.kind", "pair i32");
    normal_package_bytes(&package(&source)).unwrap();
    let source = source.replace(
        "grow (i32_sub n 1i32)}",
        "#if i32_eq n 0i32 {37i32} #else {grow (i32_sub n 1i32)}}",
    );
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let mut p = package(&source);
        p.manifest.native_link_mode = mode;
        let bytes = normal_package_bytes(&p).unwrap();
        let (status, stdout, stderr) =
            source_audit_run(&bytes, "finite-capture-rebinding").unwrap();
        assert_eq!(status.code(), Some(37));
        assert!(stdout.is_empty() && stderr.is_empty());
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_fresh_rc_and_linear_loop_counts_and_faults() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/owned-memory");
    let dir = std::env::temp_dir().join(format!("neco-contextual-counts-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    for (name, source) in [
        (
            "fresh",
            include_str!("../../../../../tests/testcases/contextual-metadata/fresh-kind.fe"),
        ),
        (
            "loop",
            include_str!("../../../../../tests/testcases/contextual-metadata/linear-loop.fe"),
        ),
    ] {
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut package = package(source);
            package.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&package).unwrap();
            let binary = dir.join(format!("{name}-{mode:?}"));
            std::fs::write(&binary, bytes).unwrap();
            std::fs::set_permissions(&binary, std::fs::Permissions::from_mode(0o755)).unwrap();
            if mode == NativeLinkMode::KernelStart {
                let output = command_output(
                    Command::new("python3")
                        .arg(root.join("trace-rc-counts.py"))
                        .arg(&binary)
                        .arg("32"),
                );
                assert!(output.status.success(), "{name} {mode:?}: {output:?}");
                let record = String::from_utf8(output.stdout).unwrap();
                for (field, expected) in [
                    ("exit", 37),
                    ("allocations", 1),
                    ("frees", 1),
                    ("initializes", 1),
                    ("retains", 0),
                    ("releases", 1),
                ] {
                    assert!(
                        record.contains(&format!("\"{field}\": {expected}")),
                        "{name} {mode:?}: {record}"
                    );
                }
            }
            let output = command_output(
                Command::new("python3")
                    .arg(root.join("trace.py"))
                    .arg(&binary)
                    .arg("1")
                    .arg("0")
                    .arg("--program-only"),
            );
            assert!(output.status.success(), "{name} {mode:?}: {output:?}");
            let record = String::from_utf8(output.stdout).unwrap();
            for (field, expected) in [
                ("exit", 101),
                ("attempts", 1),
                ("allocations", 0),
                ("frees", 0),
                ("live", 0),
            ] {
                assert!(
                    record.contains(&format!("\"{field}\": {expected}")),
                    "{name} {mode:?}: {record}"
                );
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn source_contextual_capture_reprepares_body_allocations() {
    let source =
        include_str!("../../../../../tests/testcases/contextual-metadata/contextual-allocation.fe")
            .replace("frontend_metadata::", "source_ssa::");
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/owned-memory");
    let dir = std::env::temp_dir().join(format!(
        "neco-contextual-allocations-{}",
        std::process::id()
    ));
    std::fs::create_dir(&dir).unwrap();
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let mut p = package(&source);
        p.manifest.native_link_mode = mode;
        let binary = dir.join(format!("{mode:?}"));
        std::fs::write(&binary, normal_package_bytes(&p).unwrap()).unwrap();
        std::fs::set_permissions(&binary, std::fs::Permissions::from_mode(0o755)).unwrap();
        for fail in 0..=2 {
            let output = command_output(
                Command::new("python3")
                    .arg(root.join("trace.py"))
                    .arg(&binary)
                    .arg(fail.to_string())
                    .arg("0")
                    .arg("--program-only")
                    .arg("--allocation-sites"),
            );
            assert!(output.status.success(), "{mode:?} {fail}: {output:?}");
            let record = String::from_utf8(output.stdout).unwrap();
            for (field, expected) in [
                (
                    if fail == 0 { "exit" } else { "signal" },
                    if fail == 0 { 37 } else { 4 },
                ),
                ("allocations", if fail == 0 { 2 } else { fail - 1 }),
                ("frees", if fail == 0 { 2 } else { fail - 1 }),
                ("live", 0),
            ] {
                assert!(
                    record.contains(&format!("\"{field}\": {expected}")),
                    "{mode:?} {fail}: {record}"
                );
            }
            let sites = String::from_utf8(output.stderr).unwrap();
            assert!(sites.contains("allocation-site 1 0 4"), "{sites}");
            if fail != 1 {
                assert!(sites.contains("allocation-site 2 0 1"), "{sites}");
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn source_recursive_metadata_parents_keep_actual_child_masks() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/owned-memory");
    let dir = std::env::temp_dir().join(format!("neco-contextual-parents-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    for (name, source, allocations, initializes, retains, releases) in [
        (
            "ordinary",
            include_str!(
                "../../../../../tests/testcases/contextual-metadata/fresh-child-ordinary.fe"
            ),
            3,
            3,
            1,
            4,
        ),
        (
            "alias",
            include_str!("../../../../../tests/testcases/contextual-metadata/fresh-child-alias.fe"),
            2,
            2,
            1,
            3,
        ),
        (
            "mixed",
            include_str!("../../../../../tests/testcases/contextual-metadata/fresh-child-mixed.fe"),
            2,
            2,
            1,
            3,
        ),
        (
            "array",
            include_str!("../../../../../tests/testcases/contextual-metadata/array-proof.fe"),
            3,
            2,
            2,
            4,
        ),
    ] {
        let source = source.replace("frontend_metadata::", "source_ssa::");
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let binary = dir.join(format!("{name}-{mode:?}"));
            std::fs::write(&binary, normal_package_bytes(&p).unwrap()).unwrap();
            std::fs::set_permissions(&binary, std::fs::Permissions::from_mode(0o755)).unwrap();
            if mode == NativeLinkMode::KernelStart {
                let output = command_output(
                    Command::new("python3")
                        .arg(root.join("trace-rc-counts.py"))
                        .arg(&binary)
                        .arg(if name == "mixed" { "32,40" } else { "32" }),
                );
                assert!(output.status.success(), "{name} {mode:?}: {output:?}");
                let record = String::from_utf8(output.stdout).unwrap();
                for (field, expected) in [
                    ("exit", 37),
                    ("allocations", allocations),
                    ("frees", allocations),
                    ("initializes", initializes),
                    ("retains", retains),
                    ("releases", releases),
                ] {
                    assert!(
                        record.contains(&format!("\"{field}\": {expected}")),
                        "{name} {mode:?}: {record}"
                    );
                }
            }
            for fail in 0..=allocations {
                let live = if fail == 0 { 0 } else { fail - 1 };
                let output = command_output(
                    Command::new("python3")
                        .arg(root.join("trace.py"))
                        .arg(&binary)
                        .arg(fail.to_string())
                        .arg(live.to_string())
                        .arg("--program-only"),
                );
                assert!(
                    output.status.success(),
                    "{name} {mode:?} {fail}: {output:?}"
                );
                let record = String::from_utf8(output.stdout).unwrap();
                let signal = name == "array" && fail == 3;
                for (field, expected) in [
                    (
                        if signal { "signal" } else { "exit" },
                        if fail == 0 {
                            37
                        } else if signal {
                            4
                        } else {
                            101
                        },
                    ),
                    (
                        "allocations",
                        if fail == 0 { allocations } else { fail - 1 },
                    ),
                    ("frees", if fail == 0 { allocations } else { 0 }),
                    ("live", live),
                ] {
                    assert!(
                        record.contains(&format!("\"{field}\": {expected}")),
                        "{name} {mode:?} {fail}: {record}"
                    );
                }
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn source_array_metadata_unknown_storage_stays_unknown_after_writes() {
    let source = r#"
        #fn meta : (T : Type[0]) -> Type[0] { T }
        #struct Info : Type[0] { kind : Type[0], value : i32, }
        #entrypoint main;
        #fn main : () #with IO {
            #let a = arrayvl_new (Rc Info) 1i32;
            #let a = array_set a 0i32 (rc_new Info (Info { kind = meta i32, value = 37i32 }));
            #let a = array_set a 0i32 (rc_new Info (Info { kind = meta u8, value = 37i32 }));
            #let a = array_set a 0i32 (rc_new Info (Info { kind = meta i32, value = 37i32 }));
            #let (a,r) = array_share_get a 0i32;
            array_free a;
            #let (r,info) = rc_read Info r;
            rc_release Info r;
            #let _ : () <- IO::sys_exit info.value; ()
        }
    "#;
    for read in ["rc_read", "rc_read_shared"] {
        let source = source.replace("rc_read Info", &format!("{read} Info"));
        let error = normal_package_bytes(&package(&source))
            .expect_err("unproved read accepted")
            .to_string();
        assert!(error.contains("frontend value graph"), "{read}: {error}");
    }
}

#[test]
fn source_metadata_recursive_loop_closes_a_finite_graph() {
    let source = r#"
        #fn meta : (T : Type[0]) -> Type[0] { T }
        #struct Info : Type[0] { kind : Type[0], value : i32, }
        #type Chain : Type[0] { end : Chain, link : Info -> Rc Chain -> Chain, }
        #entrypoint main;
        #fn main : () #with IO {
            #let r = #loop (r : Rc Chain = rc_new Chain Chain::end) (n : i32 = 2i32) {
                #if i32_eq n 0i32 { #break r; };
                #continue (rc_new Chain (Chain::link (Info { kind = meta i32, value = 37i32 }) r)) (i32_sub n 1i32);
            };
            rc_release Chain r;
            #let _ : () <- IO::sys_exit 37i32; ()
        }
    "#;
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let mut p = package(source);
        p.manifest.native_link_mode = mode;
        let bytes = normal_package_bytes(&p).unwrap();
        let result = source_audit_run(&bytes, "recursive-loop-graph").unwrap();
        assert_eq!(result.0.code(), Some(37));
        assert!(result.1.is_empty() && result.2.is_empty());
    }
}

#[test]
fn source_whole_type_capture_rechecking_rejects_wrong_payloads() {
    let source = include_str!("../../../../../tests/testcases/contextual-metadata/type-capture.fe")
        .replace("frontend_metadata::", "source_ssa::")
        .replace("(n : i32) -> i32 { n }", "(n : T) -> T { n }");
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let mut p = package(&source);
        p.manifest.native_link_mode = mode;
        let error = normal_package_bytes(&p)
            .expect_err("wrong captured Type accepted")
            .to_string();
        assert!(error.contains("expected u8, got i32"), "{mode:?}: {error}");
    }
}

#[test]
fn source_linear_variant_loop_observes_owner_returns_and_every_heap_failure() {
    let source =
        include_str!("../../../../../tests/testcases/contextual-metadata/linear-variant-loop.fe");
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/owned-memory");
    let dir = std::env::temp_dir().join(format!("neco-linear-variant-loop-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let mut p = package(source);
        p.manifest.native_link_mode = mode;
        let binary = dir.join(format!("{mode:?}"));
        std::fs::write(&binary, normal_package_bytes(&p).unwrap()).unwrap();
        std::fs::set_permissions(&binary, std::fs::Permissions::from_mode(0o755)).unwrap();
        // Empty shell, child Rc, payload shell and the existing owner-return
        // shell reconstruction are four distinct observed allocation sites.
        for (fail, allocations, frees, live) in [
            (0, 4, 4, 0),
            (1, 0, 0, 0),
            (2, 1, 1, 0),
            (3, 2, 1, 1),
            (4, 3, 2, 1),
        ] {
            let output = command_output(
                Command::new("python3")
                    .arg(root.join("trace.py"))
                    .arg(&binary)
                    .arg(fail.to_string())
                    .arg(live.to_string())
                    .arg("--program-only"),
            );
            assert!(output.status.success(), "{mode:?} {fail}: {output:?}");
            let record = String::from_utf8(output.stdout).unwrap();
            for (field, expected) in [
                ("exit", if fail == 0 { 37 } else { 101 }),
                ("allocations", allocations),
                ("frees", frees),
                ("live", live),
            ] {
                assert!(
                    record.contains(&format!("\"{field}\": {expected}")),
                    "{mode:?} {fail}: {record}"
                );
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_regular_evidence_graphs_preserve_layouts_counts_and_all_fault_sites() {
    fn record(output: std::process::Output) -> BTreeMap<String, i64> {
        assert!(output.status.success(), "{output:?}");
        let source = String::from_utf8(output.stdout).unwrap();
        source
            .trim()
            .strip_prefix('{')
            .unwrap()
            .strip_suffix('}')
            .unwrap()
            .split(',')
            .map(|entry| {
                let (key, value) = entry.split_once(':').unwrap();
                (
                    key.trim()
                        .strip_prefix('"')
                        .unwrap()
                        .strip_suffix('"')
                        .unwrap()
                        .to_owned(),
                    value.trim().parse().unwrap(),
                )
            })
            .collect()
    }
    let trace =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/owned-memory");
    let dir =
        std::env::temp_dir().join(format!("neco-regular-graph-counts-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    for (name, source, sizes, live, array_faults, counts) in [
        (
            "type-result-block-break-owner-flow",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/type-result-block-break-owner-flow.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "type-result-statement-break-owner-flow",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/type-result-statement-break-owner-flow.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "type-result-branch-break-owner-flow",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/type-result-branch-break-owner-flow.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "kind-result-argument-break-owner-flow",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/kind-result-argument-break-owner-flow.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "type-result-condition-break-owner-flow",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/type-result-condition-break-owner-flow.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "type-result-field-break-owner-flow",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/type-result-field-break-owner-flow.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "type-result-argument-continue-owner-flow",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/type-result-argument-continue-owner-flow.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "type-result-normal-effect-owner-flow",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/type-result-normal-effect-owner-flow.fe"
            ),
            &[8, 32, 1, 1, 32, 32, 32, 32][..],
            &[0, 1, 2, 2, 2, 3, 4, 5][..],
            &[3, 4][..],
            Some((3, 0, 3)),
        ),
        (
            "type-result-argument-break-owner-flow",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/type-result-argument-break-owner-flow.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "recursive-rc-parameter-origin",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/recursive-rc-parameter-origin.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "recursive-captured-rc-nested-break",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-nested-break.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "recursive-captured-rc-nested-targets",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-nested-targets.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "process-return-release",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/process-return-release.fe"
            ),
            &[8, 32][..],
            &[0, 1][..],
            &[][..],
            Some((1, 0, 1)),
        ),
        (
            "recursive-captured-rc-loop",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-loop.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "recursive-captured-rc-mutual",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-mutual.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "recursive-captured-rc-fresh-or-base",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-fresh-or-base.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "recursive-captured-rc-read",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-read.fe"
            ),
            &[8, 32, 32, 32, 32, 32, 24][..],
            &[0, 1, 2, 3, 4, 5, 6][..],
            &[][..],
            Some((3, 1, 4)),
        ),
        (
            "recursive-captured-rc-base",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-base.fe"
            ),
            &[8, 32, 8][..],
            &[0, 1, 2][..],
            &[][..],
            Some((1, 0, 1)),
        ),
        (
            "disjoint-storage-roots",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/disjoint-storage-roots.fe"
            ),
            &[8, 8, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[1, 2][..],
            Some((4, 2, 6)),
        ),
        (
            "recursive-captured-rc-tail",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-tail.fe"
            ),
            &[8, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "global-loop-uniform-proof",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/global-loop-uniform-proof.fe"
            ),
            &[8, 32, 32][..],
            &[0, 1, 2][..],
            &[1][..],
            Some((2, 2, 4)),
        ),
        (
            "recursive-array-writer",
            include_str!(
                "../../../../../tests/testcases/canonical-evidence/recursive-array-writer.fe"
            ),
            &[8, 32, 32, 32, 32][..],
            &[0, 1, 2, 3, 3][..],
            &[1][..],
            Some((4, 2, 6)),
        ),
        (
            "global-array-proof",
            include_str!("../../../../../tests/testcases/recursive-evidence/global-array-proof.fe"),
            &[8, 32, 32][..],
            &[0, 1, 2][..],
            &[1][..],
            Some((2, 2, 4)),
        ),
        (
            "higher-order-nominal",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/higher-order-nominal.fe"
            ),
            &[32, 16][..],
            &[0, 1][..],
            &[][..],
            Some((1, 0, 1)),
        ),
        (
            "recursive-array-result",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/recursive-array-result.fe"
            ),
            &[8, 32][..],
            &[0, 1][..],
            &[1][..],
            Some((1, 1, 2)),
        ),
        (
            "recursive-loop-shape",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/recursive-loop-shape.fe"
            ),
            &[8, 32, 24, 32, 24, 32][..],
            &[0, 1, 2, 3, 4, 5][..],
            &[][..],
            Some((3, 0, 3)),
        ),
        (
            "recursive-tagged-rc",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/recursive-tagged-rc.fe"
            ),
            &[8, 32, 24, 32, 24, 32, 24][..],
            &[0, 1, 2, 3, 4, 5, 6][..],
            &[][..],
            Some((3, 1, 4)),
        ),
        (
            "recursive-type-capture",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/recursive-type-capture.fe"
            ),
            &[1][..],
            &[0][..],
            &[1][..],
            None,
        ),
        (
            "higher-annotation",
            include_str!("../../../../../tests/testcases/recursive-evidence/higher-annotation.fe"),
            &[32, 16][..],
            &[0, 1][..],
            &[][..],
            Some((1, 0, 1)),
        ),
        (
            "recursive-loop-read",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/recursive-loop-read.fe"
            ),
            &[8, 32, 24, 32, 24, 32, 24][..],
            &[0, 1, 2, 3, 4, 5, 6][..],
            &[][..],
            Some((3, 1, 4)),
        ),
        (
            "recursive-parent-mixed",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/recursive-parent-mixed.fe"
            ),
            &[32, 32, 32, 8, 32, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 2, 3, 4, 5, 6, 7, 8][..],
            &[][..],
            Some((6, 2, 8)),
        ),
        (
            "recursive-parent-ordinary",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/recursive-parent-ordinary.fe"
            ),
            &[32, 32, 32, 8, 32, 32, 32, 32, 32, 32][..],
            &[0, 1, 2, 2, 3, 4, 5, 6, 7, 8][..],
            &[][..],
            Some((6, 2, 8)),
        ),
        (
            "recursive-result-type-use",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/recursive-result-type-use.fe"
            ),
            &[8, 32, 24, 32, 24, 32, 24][..],
            &[0, 1, 2, 3, 4, 5, 6][..],
            &[][..],
            Some((3, 1, 4)),
        ),
        (
            "recursive-type-effects",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/recursive-type-effects.fe"
            ),
            &[4, 4, 4, 1][..],
            &[0, 0, 0, 0][..],
            &[1, 2, 3, 4][..],
            None,
        ),
        (
            "recursive-type-two-contexts",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/recursive-type-two-contexts.fe"
            ),
            &[4, 1][..],
            &[0, 0][..],
            &[1, 2][..],
            None,
        ),
        (
            "recursive-parent-capture",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/recursive-parent-capture.fe"
            ),
            &[1, 1, 1, 8, 32, 24, 32, 24, 32, 24, 1][..],
            &[0, 0, 0, 0, 1, 2, 3, 4, 5, 6, 0][..],
            &[1, 2, 3, 11][..],
            Some((3, 1, 4)),
        ),
        (
            "higher-pattern-alias",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/higher-pattern-alias.fe"
            ),
            &[32, 16][..],
            &[0, 1][..],
            &[][..],
            Some((1, 0, 1)),
        ),
        (
            "higher-pattern-forward",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/higher-pattern-forward.fe"
            ),
            &[32, 16, 16][..],
            &[0, 1, 1][..],
            &[][..],
            Some((1, 0, 1)),
        ),
        (
            "higher-pattern-effects",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/higher-pattern-effects.fe"
            ),
            &[32, 16, 4][..],
            &[0, 1, 1][..],
            &[3][..],
            Some((1, 0, 1)),
        ),
    ] {
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let source = source.replace("frontend_metadata::", "source_ssa::");
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let path = dir.join(format!("{name}-{mode:?}"));
            std::fs::write(
                &path,
                normal_package_bytes(&p).unwrap_or_else(|error| panic!("{name}: {error}")),
            )
            .unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            let output = command_output(
                Command::new("python3")
                    .arg(trace.join("trace.py"))
                    .arg(&path)
                    .args(["0", "0", "--program-only", "--allocation-sites"]),
            );
            let sites = String::from_utf8(output.stderr.clone()).unwrap();
            assert_eq!(
                sites.lines().collect::<Vec<_>>(),
                sizes
                    .iter()
                    .zip(live)
                    .enumerate()
                    .map(|(i, (size, live))| format!("allocation-site {} {live} {size}", i + 1))
                    .collect::<Vec<_>>(),
                "{name} {mode:?}"
            );
            let normal = record(output);
            for (field, expected) in [
                ("exit", 37),
                ("allocations", sizes.len() as i64),
                ("frees", sizes.len() as i64),
                ("live", 0),
            ] {
                assert_eq!(
                    normal.get(field),
                    Some(&expected),
                    "{name} {mode:?}: {normal:?}"
                );
            }
            for (i, live) in live.iter().enumerate() {
                let site = i + 1;
                let result = record(command_output(
                    Command::new("python3")
                        .arg(trace.join("trace.py"))
                        .arg(&path)
                        .arg(site.to_string())
                        .arg(live.to_string())
                        .arg("--program-only"),
                ));
                for (field, expected) in [
                    (
                        if array_faults.contains(&site) {
                            "signal"
                        } else {
                            "exit"
                        },
                        if array_faults.contains(&site) { 4 } else { 101 },
                    ),
                    ("attempts", site as i64),
                    ("allocations", i as i64),
                    ("frees", i as i64 - live),
                    ("live", *live),
                ] {
                    assert_eq!(
                        result.get(field),
                        Some(&expected),
                        "{name} {mode:?} site {site}: {result:?}"
                    );
                }
            }
            if mode == NativeLinkMode::KernelStart
                && let Some((initializes, retains, releases)) = counts
            {
                let result = record(command_output(
                    Command::new("python3")
                        .arg(trace.join("trace-rc-counts.py"))
                        .arg(&path)
                        .arg("32"),
                ));
                for (field, expected) in [
                    ("exit", 37),
                    ("initializes", initializes),
                    ("retains", retains),
                    ("releases", releases),
                    ("allocations", sizes.len() as i64),
                    ("frees", sizes.len() as i64),
                ] {
                    assert_eq!(result.get(field), Some(&expected), "{name}: {result:?}");
                }
            }
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn source_regular_evidence_rejects_conflicts_alias_writers_and_kind_violations() {
    for (name, source, diagnostic) in [
        (
            "shared-poison",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/unproved/shared-poison.fe"
            ),
            "static frontend value provenance",
        ),
        (
            "shared-poison-recovery",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/unproved/shared-poison-recovery.fe"
            ),
            "static frontend value provenance",
        ),
        (
            "shared-other-alias",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/unproved/shared-other-alias.fe"
            ),
            "frontend value graph",
        ),
        (
            "shared-loop-poison",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/unproved/shared-loop-poison.fe"
            ),
            "static frontend value provenance",
        ),
        (
            "shared-branch-alias-poison",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/unproved/shared-branch-alias-poison.fe"
            ),
            "frontend value graph",
        ),
        (
            "higher-duplicate",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/unproved/higher-duplicate.fe"
            ),
            "reused",
        ),
        (
            "higher-drop",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/unproved/higher-drop.fe"
            ),
            "discarded",
        ),
        (
            "higher-wrong-kind",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/unproved/higher-wrong-kind.fe"
            ),
            "constructor argument",
        ),
        (
            "higher-domain",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/unproved/higher-domain.fe"
            ),
            "constructor argument",
        ),
        (
            "higher-result",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/unproved/higher-result.fe"
            ),
            "constructor argument",
        ),
        (
            "captured-parent-wrong-literal",
            include_str!(
                "../../../../../tests/testcases/recursive-evidence/unproved/captured-parent-wrong-literal.fe"
            ),
            "expected u8, got i32",
        ),
    ] {
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(source);
            p.manifest.native_link_mode = mode;
            let error = normal_package_bytes(&p)
                .err()
                .unwrap_or_else(|| panic!("{name} {mode:?} accepted"))
                .to_string();
            assert!(error.contains(diagnostic), "{name} {mode:?}: {error}");
        }
    }
}

#[test]
fn source_type_result_proofs_select_exact_arguments_in_multi_parameter_calls() {
    let prefix = "#fn meta : (T : Type[0]) -> Type[0] {T} #struct Info : Type[0] {kind : Type[0],} #fn select : (left : Info) -> (right : Info) -> Type[0] {right.kind} #fn same : (left : Info) -> (right : Info) -> (value : select left right) -> select left right {value}";
    let positive = format!(
        "{prefix} #entrypoint main; #fn main : () {{ #let n = same (Info {{kind=meta u8}}) (Info {{kind=meta i32}}) 37i32; () }}"
    );
    normal_package_bytes(&package(&positive)).unwrap();
    for declaration in [
        "#fn bad : (left : Info) -> (right : Info) -> select left right {37i32}",
        "#fn bad : (left : Info) -> (right : Info) -> (value : select left right) -> select right left {value}",
        "#fn bad : (left : Info) -> (value : select left right) -> (right : Info) -> select left right {value}",
        "#fn bad : () { #let n = same (Info {kind=meta i32}) (Info {kind=meta u8}) 37i32; () }",
        "#fn bad : (left : Info) -> (right : Info) -> (value : select left right) -> select left right { #let right = Info {kind=meta i32}; #let n : select left right = value; n }",
    ] {
        let source = format!("{prefix} {declaration} #entrypoint main; #fn main : () {{ () }}");
        assert!(
            normal_package_bytes(&package(&source)).is_err(),
            "accepted {declaration}"
        );
    }
}

#[test]
fn source_recursive_rc_case_order_does_not_confer_release_rights() {
    let mut saw_remap = false;
    for source in [
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-fresh-or-base.fe"
        ),
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-loop.fe"
        ),
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-read.fe"
        ),
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/recursive-captured-rc-base.fe"
        ),
    ] {
        let p = package(source);
        let mut lowered = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap();
        let mut changed = false;
        for ty in &mut lowered.module.types {
            if let c::Type::RcAlternative { handles, .. } = ty
                && handles.len() > 1
            {
                handles.reverse();
                changed = true;
            }
        }
        for function in &mut lowered.module.functions {
            for block in &mut function.blocks {
                for instruction in &mut block.instructions {
                    if let c::Operation::RcAlternativeRemap { cases, .. } =
                        &mut instruction.operation
                    {
                        let c::Type::RcAlternative { handles, .. } =
                            &lowered.module.types[instruction.result.ty.0]
                        else {
                            unreachable!()
                        };
                        cases.reverse();
                        for case in cases {
                            *case = handles.len() - 1 - *case;
                        }
                        saw_remap = true;
                    }
                }
            }
        }
        assert!(changed, "probe must exercise distinct actual graph cases");
        execute_module(lowered, source, 37);
    }
    assert!(saw_remap, "probe must exercise a case embedding");
}

#[test]
fn source_type_result_annotations_require_all_arguments_earlier_and_copy() {
    let prefix = "#struct Info : Type[0] {kind:Type[0],} #fn select_first : (left:Info) -> (right:Info) -> Type[0] {left.kind} #fn select_drop : (r:Rc i32) -> (info:Info) -> Type[0] {rc_release i32 r; info.kind}";
    for declaration in [
        "#fn bad : (left:Info) -> (value:select_first left right) -> (right:Info) -> select_first left right {value}",
        "#fn bad : (r:Rc i32) -> (info:Info) -> (value:select_drop r info) -> select_drop r info {rc_release i32 r; value}",
    ] {
        let source = format!("{prefix} {declaration} #entrypoint main; #fn main : () {{ () }}");
        assert!(
            normal_package_bytes(&package(&source)).is_err(),
            "accepted {declaration}"
        );
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_type_result_argument_break_preserves_normal_owner_edge() {
    let dir = std::env::temp_dir().join(format!(
        "neco-type-argument-break-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir(&dir).unwrap();
    for source in [
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/type-result-argument-exit.fe"
        ),
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/type-result-argument-continue-owner-flow.fe"
        ),
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/type-result-argument-break-owner-flow.fe"
        ),
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/type-result-block-break-owner-flow.fe"
        ),
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/type-result-statement-break-owner-flow.fe"
        ),
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/type-result-branch-break-owner-flow.fe"
        ),
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/kind-result-argument-break-owner-flow.fe"
        ),
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/type-result-condition-break-owner-flow.fe"
        ),
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/type-result-field-break-owner-flow.fe"
        ),
        include_str!(
            "../../../../../tests/testcases/canonical-evidence/type-result-normal-effect-owner-flow.fe"
        ),
    ] {
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(source);
            p.manifest.native_link_mode = mode;
            let path = dir.join(format!("{mode:?}"));
            std::fs::write(
                &path,
                normal_package_bytes(&p).unwrap_or_else(|error| panic!("{source}: {error}")),
            )
            .unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            let output = command_output(&mut Command::new(&path));
            assert_eq!(output.status.code(), Some(37), "{mode:?}: {output:?}");
            assert!(output.stdout.is_empty());
            assert!(output.stderr.is_empty());
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn source_type_result_control_keeps_unused_and_unselected_arm_checks() {
    let source = include_str!(
        "../../../../../tests/testcases/canonical-evidence/type-result-argument-break-owner-flow.fe"
    );
    for source in [
        source.replace("kind=meta u8", "kind=37i32"),
        format!("{source} #fn wrong : Type[0] {{37i32}}"),
        format!(
            "{source} #fn wrong : (r:Rc Chain) -> () {{#let T=pick ({{rc_release Chain r; rc_release Chain r; 0i32}}); ()}}"
        ),
        format!("{source} #fn wrong : () {{#if true {{()}} #else {{#let bad:i32=1u8; ()}}; ()}}"),
    ] {
        assert!(
            normal_package_bytes(&package(&source)).is_err(),
            "accepted {source}"
        );
    }
}
