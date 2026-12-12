#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{fs, os::unix::fs::symlink, path::Path, process::Command};

fn package(
    temp: &Path,
    mode: &str,
    declarations: &str,
    body: &str,
    reverse: bool,
) -> std::path::PathBuf {
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let root = temp.join("package");
    fs::create_dir(&root).unwrap();
    fs::write(root.join("neco-package.json"), format!(
        "{{\"name\":\"name_probe\",\"felis-bin-entrypoints\":[\"main.fe\"],\"native-link-mode\":\"{mode}\"}}"
    )).unwrap();
    let modules = if reverse {
        "#pub #mod right; #pub #mod left;"
    } else {
        "#pub #mod left; #pub #mod right;"
    };
    fs::write(
        root.join("main.fe"),
        format!(
            "{modules} {declarations} #entrypoint main; #fn main : () #with IO {{ {body} () }}"
        ),
    )
    .unwrap();
    fs::write(
        root.join("left.fe"),
        "#pub #fn score : (n : i32) -> i32 { i32_add n 10i32 }",
    )
    .unwrap();
    fs::write(
        root.join("right.fe"),
        "#pub #fn score : (n : i32) -> i32 { i32_add n 20i32 }",
    )
    .unwrap();
    root
}

#[test]
fn resolved_builtin_identities_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        for reverse in [false, true] {
            let temp = runtime_temp_dir("resolved-identities");
            let builtin = "#bind_builtin \"i32_add\" #as sum_builtin; #bind_builtin \"array_get\" #as get_owned;";
            let functions = r#"
                #fn i32_add : (n : i32) -> i32 { std_core::primitive::i32::i32_add n 1000000i32 }
                #fn array_get : (n : i32) -> i32 { n }
                #fn parameter : (i32_add : i32) -> i32 { i32_add }
                #type Number : Type[0] { score : i32 -> Number, }
            "#;
            let declarations = if reverse {
                format!("{functions} {builtin}")
            } else {
                format!("{builtin} {functions}")
            };
            let root = package(
                &temp,
                mode,
                &declarations,
                r#"
                #let n = i32_add 7i32;
                #let a = arrayvl_new i32 1i32;
                #let a = array_set a 0i32 1000037i32;
                #let (a, x) = get_owned a 0i32;
                #let (a, y) = std_core::primitive::array::array_get a 0i32;
                array_free a;
                #let left = #package::left::score n;
                #let right = name_probe::right::score n;
                #let result = #match Number::score (sum_builtin n 1i32) { Number::score result => result, };
                #let i32_add = parameter (array_get 1000047i32);
                #let ok = #if i32_eq n 1000007i32 {
                    #if i32_eq result 1000008i32 {
                        #if i32_eq left 1000017i32 {
                            #if i32_eq right 1000027i32 {
                                #if i32_eq x 1000037i32 {
                                    #if i32_eq y 1000037i32 { i32_eq i32_add 1000047i32 } #else { false }
                                } #else { false }
                            } #else { false }
                        } #else { false }
                    } #else { false }
                } #else { false };
                #let z = std_core::primitive::i32::i32_add i32_add 1i32;
                #let q = #package::i32_add 8i32;
                #let code = #if ok { #if i32_eq z 1000048i32 { #if i32_eq q 1000008i32 { 42i32 } #else { 1i32 } } #else { 1i32 } } #else { 1i32 };
                #let _ : () <- IO::sys_exit code;
            "#,
                reverse,
            );
            let binary = compile_fixture(&root, "identities");
            let cli = temp.join("cli");
            assert_eq!(
                neco_rs::run_cli(vec![
                    "neco-rs".into(),
                    "build".into(),
                    root.display().to_string(),
                    "-o".into(),
                    cli.display().to_string()
                ])
                .unwrap(),
                0
            );
            assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
            for executable in [&binary, &cli] {
                let output = Command::new(executable).output().unwrap();
                assert_eq!(
                    output.status.code(),
                    Some(42),
                    "{mode} {reverse}: {output:?}"
                );
                assert!(output.stdout.is_empty() && output.stderr.is_empty());
            }
            cleanup_fixture_binary(&binary);
            fs::remove_dir_all(temp).unwrap();
        }
    }
}

#[test]
fn resolved_builtin_identities_reject_wrong_contracts_and_ambiguity() {
    for (declarations, body, diagnostic) in [
        (
            "#fn i32_add : (n : i32) -> i32 { n }",
            "#let n = i32_add 1u8;",
            "expected i32",
        ),
        (
            "#fn i32_add : (n : i32) -> i32 { n }",
            "#let n = std_core::primitive::i32::i32_add 1u8 2i32;",
            "expected i32",
        ),
        (
            "#fn i32_add : (n : i32) -> i32 #with IO { n } #fn pure : i32 { i32_add 1i32 }",
            "",
            "IO argument/call",
        ),
        (
            "#fn array_get : (a : ArrayVL i32) -> i32 { array_free a; 7i32 }",
            "#let a = arrayvl_new i32 1i32; #let n = array_get a; array_free a;",
            "first moved at",
        ),
        (
            "#fn array_get : (n : i32) -> i32 { n }",
            "#let a = arrayvl_new i32 1i32; #let (a, n) = std_core::primitive::array::array_get a 0i32;",
            "unconsumed",
        ),
        (
            "#use name_probe::left::score; #use name_probe::right::score;",
            "#let n = score 1i32;",
            "ambiguous function import",
        ),
        (
            "#use name_probe::right::score; #use name_probe::left::score;",
            "#let n = score 1i32;",
            "ambiguous function import",
        ),
        (
            "#bind_builtin \"i32_add\" #as score; #use name_probe::left::score;",
            "",
            "conflicts with a local declaration",
        ),
        (
            "#bind_builtin \"i32_add\" #as score; #fn score : (n : i32) -> i32 { n }",
            "",
            "duplicate function or builtin declaration",
        ),
        (
            "#fn score : (n : i32) -> i32 { n } #use name_probe::left::score;",
            "",
            "conflicts with a local declaration",
        ),
        (
            "#fn score : (n : i32) -> i32 { n } #fn score : (n : i32) -> i32 { n }",
            "",
            "duplicate function",
        ),
    ] {
        let temp = runtime_temp_dir("resolved-identities-reject");
        let root = package(&temp, "kernel-start", declarations, body, false);
        let output = temp.join("rejected");
        let error = neco_rs::compile_path_to_elf(&root, &output)
            .unwrap_err()
            .to_string();
        assert!(error.contains(diagnostic), "{declarations} {body}: {error}");
        assert!(!output.exists(), "rejected API call published ELF");
        assert!(
            neco_rs::run_cli(vec![
                "neco-rs".into(),
                "build".into(),
                root.display().to_string(),
                "-o".into(),
                output.display().to_string()
            ])
            .is_err()
        );
        assert!(!output.exists(), "rejected CLI call published ELF");
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn resolved_builtin_identities_module_import_uses_declaring_scope() {
    let temp = runtime_temp_dir("resolved-identities-import");
    let root = package(
        &temp,
        "kernel-start",
        "#use name_probe::left::score;",
        "#let score = 1i32; #let n = #package::left::score 1000007i32; #let code = #if i32_eq n 1000017i32 { 42i32 } #else { 1i32 }; #let _ <- IO::sys_exit code;",
        true,
    );
    let binary = compile_fixture(&root, "import");
    assert_eq!(Command::new(&binary).status().unwrap().code(), Some(42));
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn resolved_builtin_identities_zero_argument_import_is_exact() {
    for import in ["name_probe::right::score", "#package::right::score"] {
        let temp = runtime_temp_dir("resolved-identities-initializer");
        let root = package(
            &temp,
            "kernel-start",
            &format!("#use {import};"),
            "#let n = score; #let code = #if i32_eq n 1000027i32 { 42i32 } #else { 1i32 }; #let _ <- IO::sys_exit code;",
            false,
        );
        fs::write(root.join("left.fe"), "#pub #fn score : i32 { 1000017i32 }").unwrap();
        fs::write(root.join("right.fe"), "#pub #fn score : i32 { 1000027i32 }").unwrap();
        let binary = compile_fixture(&root, "initializer");
        assert_eq!(Command::new(&binary).status().unwrap().code(), Some(42));
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn resolved_builtin_identities_entrypoint_keeps_its_identity() {
    for entry in ["i32_add", "main"] {
        let temp = runtime_temp_dir("resolved-identities-entry");
        let root = package(
            &temp,
            "kernel-start",
            "",
            "#let _ <- IO::sys_exit 42i32;",
            true,
        );
        if entry == "i32_add" {
            let source = fs::read_to_string(root.join("main.fe")).unwrap();
            fs::write(
                root.join("main.fe"),
                source.replace(
                    "#entrypoint main; #fn main",
                    "#entrypoint i32_add; #fn i32_add",
                ),
            )
            .unwrap();
        } else {
            fs::write(
                root.join("right.fe"),
                "#pub #fn main : (n : i32) -> i32 { n }",
            )
            .unwrap();
        }
        let binary = compile_fixture(&root, "entry");
        assert_eq!(Command::new(&binary).status().unwrap().code(), Some(42));
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn resolved_builtin_identities_ptx_directives_select_their_module() {
    let temp = runtime_temp_dir("resolved-identities-ptx");
    let root = package(&temp, "kernel-start", "", "", true);
    for (module, value, binding) in [
        ("left", 1000017, "left_ptx"),
        ("right", 1000027, "right_ptx"),
    ] {
        fs::write(
            root.join(format!("{module}.fe")),
            format!(
                r#"
            #fn kernel : (view : DeviceView i32) -> DeviceView i32 #with PTX {{
                #let view <- device_set view tid_x {value}i32;
                view
            }}
            #compile_ptx kernel #to {binding};
        "#
            ),
        )
        .unwrap();
    }
    let binary = compile_fixture(&root, "ptx-module");
    let bytes = fs::read(&binary).unwrap();
    let embedded = String::from_utf8_lossy(&bytes);
    assert_eq!(embedded.matches(".visible .entry kernel").count(), 2);
    assert!(
        embedded.contains("1000017") && embedded.contains("1000027"),
        "{embedded}"
    );
    let cli = temp.join("cli");
    neco_rs::run_cli(vec![
        "neco-rs".into(),
        "build".into(),
        root.display().to_string(),
        "-o".into(),
        cli.display().to_string(),
    ])
    .unwrap();
    assert_eq!(bytes, fs::read(cli).unwrap());
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn resolved_builtin_identities_qualified_calls_bypass_local_values() {
    for (declarations, body) in [
        (
            "",
            "#let i32_add = 7i32; #let n = std_core::primitive::i32::i32_add i32_add 2i32; #let code = #if i32_eq n 9i32 { 42i32 } #else { 1i32 }; #let _ <- IO::sys_exit code;",
        ),
        (
            "#fn bad : (i32_add : i32) -> i32 { std_core::primitive::i32::i32_add i32_add 2i32 }",
            "#let n = bad 7i32; #let code = #if i32_eq n 9i32 { 42i32 } #else { 1i32 }; #let _ <- IO::sys_exit code;",
        ),
    ] {
        let temp = runtime_temp_dir("resolved-identities-call-namespace");
        let root = package(&temp, "kernel-start", declarations, body, false);
        let binary = compile_fixture(&root, "call-namespace");
        assert_eq!(Command::new(&binary).status().unwrap().code(), Some(42));
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn resolved_builtin_identities_imported_builtin_alias() {
    let temp = runtime_temp_dir("resolved-identities-builtin-import");
    let root = package(
        &temp,
        "kernel-start",
        "#use name_probe::left::sum_builtin; #fn i32_add : (n : i32) -> i32 { n }",
        "#let sum_builtin = 7i32; #let n = #package::left::sum_builtin sum_builtin 1000000i32; #let own = i32_add 9i32; #let code = #if i32_eq n 1000007i32 { #if i32_eq own 9i32 { 42i32 } #else { 1i32 } } #else { 1i32 }; #let _ <- IO::sys_exit code;",
        false,
    );
    fs::write(
        root.join("left.fe"),
        "#bind_builtin \"i32_add\" #as sum_builtin; #pub #use sum_builtin;",
    )
    .unwrap();
    let binary = compile_fixture(&root, "builtin-import");
    assert_eq!(Command::new(&binary).status().unwrap().code(), Some(42));
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn import_aliases_preserve_nominal_function_builtin_and_trait_identity() {
    for mode in ["kernel-start", "libc-start"] {
        for reverse in [false, true] {
            let temp = runtime_temp_dir("import-aliases");
            let imports = [
                "#use #package::left::score #as left_score;",
                "#use #package::right::score #as right_score;",
                "#use #package::left::Number #as Left;",
                "#use #package::right::Number #as Right;",
                "#use #package::left::Contract #as LeftContract;",
                "#use #package::right::Contract #as RightContract;",
                "#use #package::left::op #as add;",
                "#use #package::right::op #as sub;",
                "#use std_core::io::IO #as Output;",
                "#use std_core::primitive::i32::i32 #as Int;",
                "#use std_core::ptx::device_set #as store;",
            ];
            let imports = if reverse {
                imports.into_iter().rev().collect::<Vec<_>>()
            } else {
                imports.to_vec()
            }
            .join("\n");
            let root = package(
                &temp,
                mode,
                &format!(
                    "{imports}\n#fn identity : (t : Type[0]) -> (x : t) -> t {{ x }} #fn constrained : (t:Type[0])->(x:t)->t #requires LeftContract t #requires RightContract t {{x}} #fn kernel : (view:DeviceView i32)->DeviceView i32 #with PTX {{ #let n = add 1i32 2i32; #let view <- store view 0i32 n; view }} #compile_ptx kernel #to kernel_ptx;"
                ),
                r#"
                #let l = identity Left (Left::number 10i32);
                #let r = Right::number 20i32;
                #let x = #match l { Left::number x => x, };
                #let y = #match r { Right::number y => y, };
                #let result = constrained Int (add (left_score x) (right_score y));
                #let _ <- Output::sys_exit (sub result 28i32);
            "#,
                reverse,
            );
            for (module, op) in [("left", "i32_add"), ("right", "i32_sub")] {
                fs::write(
                    root.join(format!("{module}.fe")),
                    format!(
                        r#"
                    #pub #type Number : Type[0] {{ #pub number : i32 -> Number, }}
                    #pub #trait Contract : (t : Type[0]) -> Type[0] {{}}
                    #use std_core::primitive::i32::i32;
                    #impl Contract i32 {{}}
                    #bind_builtin "{op}" #as op; #pub #use op;
                    #pub #fn score : (x : i32) -> i32 {{ i32_add x 20i32 }}
                "#
                    ),
                )
                .unwrap();
            }
            let binary = compile_fixture(&root, "aliases");
            let ptx = fs::read(root.join(".neco/kernel.ptx")).unwrap();
            assert!(ptx.windows(10).any(|w| w == b"st.global."));
            let cli = temp.join("alias-cli");
            assert_eq!(
                neco_rs::run_cli(vec![
                    "neco-rs".into(),
                    "build".into(),
                    root.display().to_string(),
                    "-o".into(),
                    cli.display().to_string()
                ])
                .unwrap(),
                0
            );
            assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
            assert_eq!(ptx, fs::read(root.join(".neco/kernel.ptx")).unwrap());
            for exe in [&binary, &cli] {
                let output = Command::new(exe).output().unwrap();
                assert_eq!(output.status.code(), Some(42), "{mode}: {output:?}");
                assert!(output.stdout.is_empty() && output.stderr.is_empty());
            }
            cleanup_fixture_binary(&binary);
            fs::remove_dir_all(temp).unwrap();
        }
    }
}

#[test]
fn import_aliases_reject_conflicts_private_paths_missing_sources_and_modules() {
    for (declarations, left, diagnostic) in [
        (
            "#use #package::left::score #as same; #use #package::right::score #as same;",
            "#pub #fn score : (x:i32)->i32 {x}",
            "duplicate import alias",
        ),
        (
            "#use #package::left::score #as same; #fn same : i32 {0i32}",
            "#pub #fn score : (x:i32)->i32 {x}",
            "duplicate import alias",
        ),
        (
            "#use #package::left::score #as Same; #trait Same : (t:Type[0])->Type[0] {}",
            "#pub #fn score : (x:i32)->i32 {x}",
            "duplicate import alias",
        ),
        (
            "#use #package::left::score #as same;",
            "#fn score : (x:i32)->i32 {x}",
            "private declaration",
        ),
        ("#use #package::left::absent #as same;", "", "unknown name"),
        (
            "#use #package::left #as local;",
            "",
            "module aliases are unsupported",
        ),
        (
            "#use #package::left::score #as same; #use #package::right::score #as same;",
            "#pub #fn score : (x:i32)->i32 {x}",
            "duplicate import alias",
        ),
        (
            "#fn hidden : i32 {1i32} #pub #use hidden #as published;",
            "",
            "private source",
        ),
    ] {
        let temp = runtime_temp_dir("alias-reject");
        let root = package(&temp, "kernel-start", declarations, "", false);
        fs::write(root.join("left.fe"), left).unwrap();
        let error = compile_fixture_error(&root, "alias-reject");
        assert!(error.contains(diagnostic), "{declarations}: {error}");
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn import_aliases_cross_package_reexports_keep_source_identity_and_permissions() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("alias-workspace");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        fs::write(
            temp.join("neco-package.json"),
            r#"{"workspace":{"members":["origin","facade","app"],"default-member":"app"}}"#,
        )
        .unwrap();
        for (name, dependency) in [
            ("origin", ""),
            (
                "facade",
                ",\"dependencies\":{\"origin\":{\"workspace\":true}}",
            ),
            ("app", ",\"dependencies\":{\"facade\":{\"workspace\":true}}"),
        ] {
            fs::create_dir_all(temp.join(name).join("src")).unwrap();
            fs::write(temp.join(name).join("neco-package.json"), format!("{{\"name\":\"{name}\",\"felis-lib-entrypoint\":\"src/lib.fe\",\"felis-bin-entrypoints\":[\"src/main.fe\"],\"native-link-mode\":\"{mode}\"{dependency}}}")).unwrap();
            fs::write(
                temp.join(name).join("src/main.fe"),
                "#entrypoint main; #fn main : () {}",
            )
            .unwrap();
        }
        let origin = temp.join("origin/src/lib.fe");
        fs::write(&origin, "#pub #type Value : Type[0] { #pub value : i32 -> Value, } #pub #fn increment : (n:i32)->i32 {i32_add n 1i32} #pub #fn initialized : i32 {7i32}").unwrap();
        fs::write(temp.join("facade/src/lib.fe"), "#pub #use origin::Value #as PublicValue; #pub #use origin::increment #as plus_one; #pub #use origin::initialized #as initial;").unwrap();
        fs::write(temp.join("app/src/lib.fe"), "").unwrap();
        fs::write(temp.join("app/src/main.fe"), "#use facade::PublicValue #as Local; #use facade::plus_one #as next; #use facade::initial #as value; #entrypoint main; #fn main : () #with IO { #let x = Local::value (next 34i32); #let n = #match x { Local::value n => n, }; #let _ <- IO::sys_exit (i32_add n value); () }").unwrap();
        let binary = compile_fixture(&temp.join("app"), "alias-reexport");
        let result = Command::new(&binary).output().unwrap();
        assert_eq!(result.status.code(), Some(42), "{result:?}");
        cleanup_fixture_binary(&binary);
        // A facade may expose only the alias; the old name is absent.
        let app = temp.join("app/src/main.fe");
        let source = fs::read_to_string(&app).unwrap();
        fs::write(
            &app,
            source.replace("facade::plus_one", "facade::increment"),
        )
        .unwrap();
        assert!(
            compile_fixture_error(&temp.join("app"), "alias-old-name").contains("unknown name")
        );
        fs::write(&app, &source).unwrap();
        let source = fs::read_to_string(&origin).unwrap();
        fs::write(
            &origin,
            source.replace("#pub #fn increment", "#fn increment"),
        )
        .unwrap();
        assert!(
            compile_fixture_error(&temp.join("app"), "alias-private")
                .contains("private declaration")
        );
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn import_aliases_keep_struct_types_distinct_and_reexports_cannot_launder_privacy() {
    let temp = runtime_temp_dir("alias-struct");
    let root = package(
        &temp,
        "kernel-start",
        "#use #package::left::Record #as Left; #use #package::right::Record #as Right; #use #package::left::score #as public_score; #pub #use public_score;",
        "#let l = Left { value = 10i32 }; #let r = Right { value = 32i32 }; #let _ <- IO::sys_exit (i32_add l.value r.value);",
        false,
    );
    for module in ["left", "right"] {
        fs::write(
            root.join(format!("{module}.fe")),
            "#pub #struct Record : Type[0] {#pub value:i32,} #pub #fn score : (x:i32)->i32 {x}",
        )
        .unwrap();
    }
    let binary = compile_fixture(&root, "alias-struct");
    assert_eq!(Command::new(&binary).status().unwrap().code(), Some(42));
    cleanup_fixture_binary(&binary);
    let main = root.join("main.fe");
    let valid = fs::read_to_string(&main).unwrap();
    fs::write(
        &main,
        valid.replace("#entrypoint", "#fn wrong : (x:Right)->Left {x} #entrypoint"),
    )
    .unwrap();
    assert!(compile_fixture_error(&root, "alias-distinct").contains("expected"));
    fs::write(&main, valid.replace("#pub #mod left;", "#mod left;")).unwrap();
    assert!(compile_fixture_error(&root, "alias-private-module").contains("private module"));
    fs::write(&main, &valid).unwrap();
    fs::write(
        root.join("left.fe"),
        "#pub #struct Record : Type[0] {#pub value:i32,} #fn score : (x:i32)->i32 {x}",
    )
    .unwrap();
    assert!(compile_fixture_error(&root, "alias-private-export").contains("private declaration"));
    fs::write(&main, "#fn hidden : i32 {1i32} #use hidden #as exported; #pub #use exported; #entrypoint main; #fn main : () {()}").unwrap();
    let error = compile_fixture_error(&root, "alias-local-export");
    assert!(error.contains("private source"), "{error}");
    for (module, builtin) in [("left", "i32_add"), ("right", "i32_sub")] {
        fs::write(
            root.join(format!("{module}.fe")),
            format!("#bind_builtin \"{builtin}\" #as op; #pub #use op;"),
        )
        .unwrap();
    }
    fs::write(&main, "#pub #mod left; #pub #mod right; #entrypoint main; #fn main : () #with IO { #let _ <- IO::sys_exit (op 1i32 2i32); () }").unwrap();
    let error = compile_fixture_error(&root, "alias-ambiguous-builtin");
    assert!(error.contains("builtin `op` unavailable"), "{error}");
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn lexical_call_names_reject_noncallable_locals_before_publication() {
    let cases = [
        (
            "let",
            "",
            "#let score = 1i32; #let n = score 1i32;",
            "score",
        ),
        (
            "parameter",
            "#fn unused : (score:i32) -> i32 {score 1i32}",
            "",
            "score",
        ),
        (
            "tuple",
            "",
            "#let (score,x) = (1i32,2i32); #let n = score x;",
            "score",
        ),
        (
            "struct",
            "#struct Pair : Type[0] {value:i32,}",
            "#let Pair {value=score} = Pair {value=1i32}; #let n = score 1i32;",
            "score",
        ),
        (
            "match",
            "#type Token : Type[0] {number:i32 -> Token,}",
            "#let n = #match Token::number 1i32 {Token::number score => score 1i32,};",
            "score",
        ),
        (
            "guard",
            "#type Token : Type[0] {number:i32 -> Token,}",
            "#let n = #match Token::number 1i32 {Token::number score #if i32_eq (score 1i32) 0i32 => 1i32, Token::number x => x,};",
            "score",
        ),
        (
            "loop",
            "",
            "#let n = #loop (score:i32=1i32) {#break score 1i32;};",
            "score",
        ),
        (
            "builtin",
            "",
            "#let i32_add = 1i32; #let n = i32_add 1i32 2i32;",
            "i32_add",
        ),
        (
            "builtin-parameter",
            "#fn bad : (i32_add : i32) -> i32 {i32_add i32_add 2i32}",
            "",
            "i32_add",
        ),
        (
            "trait-impl",
            "#use std_core::primitive::i32::i32; #trait Inspect : (t : Type[0]) -> Type[0] { inspect : t -> i32, } #impl Inspect i32 { #fn inspect : (score : i32) -> i32 {score 1i32} }",
            "",
            "score",
        ),
        (
            "builtin-alias",
            "#bind_builtin \"i32_add\" #as add;",
            "#let add = 1i32; #let n = add 1i32 2i32;",
            "add",
        ),
        (
            "unselected",
            "",
            "#let score = 1i32; #let n = #if true {0i32} #else {score 1i32};",
            "score",
        ),
        (
            "generic",
            "#fn unused : (t:Type[0]) -> (score:t) -> i32 {score 1i32}",
            "",
            "score",
        ),
        (
            "metadata",
            "#fn bad : (score : Type[0]) -> i32 {score 1i32}",
            "",
            "score",
        ),
        (
            "owner",
            "",
            "#let score = arrayvl_new i32 1i32; #let n = score 1i32; array_free score;",
            "score",
        ),
        (
            "ptx",
            "#fn kernel : (score:i32) -> i32 #with PTX {score 1i32} #compile_ptx kernel #to image;",
            "",
            "score",
        ),
    ];
    for mode in ["kernel-start", "libc-start"] {
        for (label, declarations, body, local) in cases {
            let temp = runtime_temp_dir("lexical-call-reject");
            let declarations = format!("#use name_probe::left::score; {declarations}");
            let root = package(&temp, mode, &declarations, body, false);
            let output = temp.join("rejected");
            let api = neco_rs::compile_path_to_elf(&root, &output)
                .unwrap_err()
                .to_string();
            let cli = neco_rs::run_cli(vec![
                "neco-rs".into(),
                "build".into(),
                root.display().to_string(),
                "-o".into(),
                output.display().to_string(),
            ])
            .unwrap_err()
            .to_string();
            assert_eq!(api, cli, "{mode} {label}");
            assert!(
                api.contains(&format!("local binding `{local}` defined at ")),
                "{mode} {label}: {api}"
            );
            assert!(api.contains("is not callable at"), "{mode} {label}: {api}");
            assert!(
                !output.exists(),
                "{mode} {label}: rejected call published ELF"
            );
            assert!(!root.join(".neco/kernel.ptx").exists());
            fs::remove_dir_all(temp).unwrap();
        }
    }
}

#[test]
fn lexical_call_names_keep_initializer_and_qualified_scope_identity() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("lexical-call-scope");
        let root = package(
            &temp,
            mode,
            "#use name_probe::left::score #as imported; #fn single : (x:i32) -> i32 {x}",
            r#"
            #let score = {#let imported = imported 1i32; imported};
            #let again = imported 2i32;
            #let single = single 3i32;
            #let qualified = #package::single single;
            #let score = #loop (imported:i32=imported 4i32) {#break i32_add imported score;};
            #let score = i32_add score again;
            #let score = i32_add score qualified;
            #let _ <- IO::sys_exit score;
            "#,
            false,
        );
        let binary = compile_fixture(&root, "lexical-scope");
        let cli = temp.join("cli");
        assert_eq!(
            neco_rs::run_cli(vec![
                "neco-rs".into(),
                "build".into(),
                root.display().to_string(),
                "-o".into(),
                cli.display().to_string()
            ])
            .unwrap(),
            0
        );
        assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
        for executable in [&binary, &cli] {
            let output = Command::new(executable).output().unwrap();
            assert_eq!(output.status.code(), Some(40), "{mode}: {output:?}");
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
        }
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}
