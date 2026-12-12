#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{
    fs,
    os::unix::fs::symlink,
    path::{Path, PathBuf},
    process::Command,
};
fn package(temp: &Path, mode: &str, source: &str) -> PathBuf {
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let root = temp.join("app");
    fs::create_dir(&root).unwrap();
    fs::write(root.join("neco-package.json"), format!(r#"{{"name":"alias_app","felis-bin-entrypoints":["main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
    fs::write(root.join("main.fe"), source).unwrap();
    root
}
const IMPORT: &str = "#use std_core::primitive::i32::i32; #use std_core::primitive::array::ArrayVL; #use std_core::primitive::rc::Rc;";
#[test]
fn type_aliases_closed_types_cpu_ptx_and_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("type-aliases");
        let root = package(
            &temp,
            mode,
            &format!(
                r#"
            {IMPORT}
            #use std_core::ptx::DeviceView;
            #use std_core::option::Option;
            #use std_core::primitive::bool::bool;
            #type_alias Word = i32;
            #type_alias Empty = ();
            #type_alias Maybe = Option Word;
            #type_alias Flag = bool;
            #fn flag : (x:Flag)->Flag {{x}}
            #fn maybe : (x:Word)->Maybe {{Option::some Word x}}
            #type_alias Pair = (Word, Word);
            #type_alias Buffer = ArrayVL Word;
            #type_alias OwnerResult = (Buffer, Pair);
            #type_alias View = DeviceView Word;
            #type_alias Kind = Type[0];
            #fn identity : (x:Word) -> i32 {{x}}
            #fn transfer : (a:Buffer)->OwnerResult {{ (a, (20i32, identity 22i32)) }}
            #fn shadow : (Word:Kind)->(x:Word)->Word {{x}}
            #fn kernel : (view:View)->View #with PTX {{ #let view <- device_set view 0i32 42i32; view }}
            #compile_ptx kernel #to code;
            #entrypoint main;
            #fn main : Empty #with IO {{
                #let a = arrayvl_new Word 1i32;
                #let (a, pair) = transfer a;
                array_free a;
                #let (x,y) = pair;
                #let y = #match maybe y {{ Option::none _ => 0i32, Option::some _ n => n, }};
                #let _ <- IO::sys_exit (i32_add x (shadow i32 y)); ()
            }}"#
            ),
        );
        let binary = compile_fixture(&root, "type-aliases");
        let cli = temp.join("cli");
        neco_rs::run_cli(vec![
            "neco-rs".into(),
            "build".into(),
            root.display().to_string(),
            "-o".into(),
            cli.display().to_string(),
        ])
        .unwrap();
        assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
        assert!(
            fs::read_to_string(root.join(".neco/kernel.ptx"))
                .unwrap()
                .contains("st.global")
        );
        for exe in [&binary, &cli] {
            let out = Command::new(exe).output().unwrap();
            assert_eq!(out.status.code(), Some(42), "{out:?}");
            assert!(out.stdout.is_empty() && out.stderr.is_empty());
        }
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}
#[test]
fn type_aliases_reject_invalid_unused_declarations_and_owner_misuse() {
    for (declaration, body, expected) in [
        ("#type_alias A = A;", "", "cyclic"),
        ("#type_alias A = B; #type_alias B = A;", "", "cyclic"),
        ("#type_alias A = Missing;", "", "unknown name"),
        ("#type_alias A = 37i32;", "", "closed type"),
        (
            "#fn fake : Type[0] {i32} #type_alias A = fake;",
            "",
            "closed type",
        ),
        (
            "#fn fake : (t:Type[0])->Type[0] {t} #type_alias A = fake i32;",
            "",
            "closed type",
        ),
        ("#type_alias A = i32; #type_alias A = i32;", "", "duplicate"),
        (
            "#type_alias A = i32; #struct A : Type[0] {}",
            "",
            "duplicate",
        ),
        (
            "#struct Hidden : Type[0] {} #pub #type_alias A = Hidden;",
            "",
            "private",
        ),
        (
            "#struct Hidden : Type[0] {} #type_alias A = Hidden; #pub #use A;",
            "",
            "private",
        ),
        (
            "#struct Generic : (t:Type[0])->Type[0] { value:t, } #type_alias A = Generic;",
            "",
            "argument count",
        ),
        (
            "#type_alias A = ArrayVL i32;",
            "#let a = arrayvl_new i32 1i32; #let b : A = a; array_free a; array_free b;",
            "reused",
        ),
        (
            "#type_alias A = ArrayVL i32; #fn forget : (a:A)->() {()}",
            "",
            "unconsumed",
        ),
    ] {
        let temp = runtime_temp_dir("type-alias-negative");
        let root = package(
            &temp,
            "kernel-start",
            &format!("{IMPORT} {declaration} #entrypoint main; #fn main : () {{ {body} () }}"),
        );
        let error = compile_fixture_error(&root, "alias-invalid");
        assert!(error.contains(expected), "{declaration}: {error}");
        assert!(!root.join(".neco/kernel.ptx").exists());
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn type_aliases_nominal_identity_imports_reexports_and_privacy() {
    let temp = runtime_temp_dir("type-alias-modules");
    let root = package(
        &temp,
        "kernel-start",
        r#"
        #pub #mod left; #pub #mod right; #pub #mod facade;
        #use #package::facade::Public #as Local;
        #use #package::left::Record #as Left; #use #package::right::Record #as Right;
        #use std_core::primitive::i32::i32;
        #fn identity : (x:Local)->Local {x}
        #entrypoint main;
        #fn main : () #with IO { #let x = identity (Left {value=42i32}); #let n = x.value; #let _ <- IO::sys_exit n; () }
    "#,
    );
    let main = root.join("main.fe");
    let source = fs::read_to_string(&main).unwrap();
    fs::write(&main, &source).unwrap();
    fs::write(root.join("left.fe"),format!(r#"{IMPORT} #pub #struct Record : Type[0] {{#pub value:i32,}} #pub #type_alias Public = Record;"#)).unwrap();
    fs::write(
        root.join("right.fe"),
        format!(r#"{IMPORT} #pub #struct Record : Type[0] {{#pub value:i32,}}"#),
    )
    .unwrap();
    fs::write(root.join("facade.fe"), "#pub #use #package::left::Public;").unwrap();
    let binary = compile_fixture(&root, "alias-nominal");
    assert_eq!(Command::new(&binary).status().unwrap().code(), Some(42));
    cleanup_fixture_binary(&binary);
    fs::write(&main, source.replace("identity (Left", "identity (Right")).unwrap();
    let error = compile_fixture_error(&root, "alias-distinct");
    assert!(
        error.contains("expected")
            && error.contains("Public")
            && error.contains("expands to")
            && error.contains("Span"),
        "{error}"
    );
    fs::write(
        root.join("hidden.fe"),
        "#pub #use #package::left::Public #as Renamed;",
    )
    .unwrap();
    fs::write(
        &main,
        format!("#mod hidden; #use #package::hidden::Renamed; {source}"),
    )
    .unwrap();
    assert!(compile_fixture_error(&root, "alias-unused-private-facade").contains("private module"));
    fs::write(
        &main,
        format!("#use #package::left::Public; #use #package::left::Public; {source}"),
    )
    .unwrap();
    assert!(compile_fixture_error(&root, "alias-unused-duplicate").contains("ambiguous"));
    fs::write(&main, &source).unwrap();
    let left = fs::read_to_string(root.join("left.fe")).unwrap();
    fs::write(
        root.join("left.fe"),
        left.replace("#pub #type_alias", "#type_alias"),
    )
    .unwrap();
    assert!(compile_fixture_error(&root, "alias-private").contains("private"));
    fs::write(root.join("left.fe"), &left).unwrap();
    fs::write(&main, source.replace("#pub #mod left", "#mod left")).unwrap();
    assert!(compile_fixture_error(&root, "alias-private-module").contains("private module"));
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn type_aliases_share_trait_target_identity() {
    let temp = runtime_temp_dir("alias-impl");
    let root = package(
        &temp,
        "kernel-start",
        &format!(
            r#"{IMPORT}
        #struct Value : Type[0] {{n:i32,}} #type_alias Same = Value;
        #trait Contract : (t:Type[0])->Type[0] {{}}
        #impl Contract Value {{}} #impl Contract Same {{}}
        #entrypoint main; #fn main : () {{()}}
    "#
        ),
    );
    let error = compile_fixture_error(&root, "alias-impl-duplicate");
    assert!(
        error.contains("duplicate") || error.contains("overlap"),
        "{error}"
    );
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn type_aliases_public_string_and_fixed_array_fixture() {
    let root = repo_root().join("tests/testcases/type-aliases");
    assert_eq!(run_fixture_status(&root, "type-aliases").code(), Some(42));
}

#[test]
fn type_aliases_cross_package_facade_preserves_closed_types() {
    let temp = runtime_temp_dir("type-alias-workspace");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    fs::write(
        temp.join("neco-package.json"),
        r#"{"workspace":{"members":["origin","facade","app"],"default-member":"app"}}"#,
    )
    .unwrap();
    for (name, deps) in [
        ("origin", "{}"),
        ("facade", r#"{"origin":{"workspace":true}}"#),
        ("app", r#"{"facade":{"workspace":true}}"#),
    ] {
        fs::create_dir_all(temp.join(name).join("src")).unwrap();
        fs::write(temp.join(name).join("neco-package.json"),format!(r#"{{"name":"{name}","felis-lib-entrypoint":"src/lib.fe","felis-bin-entrypoints":["src/main.fe"],"dependencies":{deps}}}"#)).unwrap();
        fs::write(
            temp.join(name).join("src/main.fe"),
            "#entrypoint main; #fn main : () {()}",
        )
        .unwrap();
    }
    fs::write(temp.join("origin/src/lib.fe"), format!("{IMPORT} #pub #type_alias Pair = (i32,i32); #pub #fn numbers : (x:i32)->Pair {{(x,22i32)}}")).unwrap();
    fs::write(
        temp.join("facade/src/lib.fe"),
        "#pub #use origin::Pair #as PublicPair; #pub #use origin::numbers;",
    )
    .unwrap();
    fs::write(temp.join("app/src/lib.fe"), "").unwrap();
    fs::write(
        temp.join("app/src/main.fe"),
        r#"
        #use facade::PublicPair #as Pair; #use facade::numbers;
        #use std_core::primitive::i32::i32;
        #type_alias Local = Pair;
        #fn identity : (x:Local)->(i32,i32) {x}
        #entrypoint main; #fn main : () #with IO {
            #let (x,y) = identity (numbers 20i32);
            #let _ <- IO::sys_exit (i32_add x y); ()
        }"#,
    )
    .unwrap();
    let binary = compile_fixture(&temp.join("app"), "alias-workspace");
    assert_eq!(Command::new(&binary).status().unwrap().code(), Some(42));
    cleanup_fixture_binary(&binary);
    let lib = temp.join("origin/src/lib.fe");
    let source = fs::read_to_string(&lib).unwrap();
    fs::write(&lib, source.replace("#pub #type_alias", "#type_alias")).unwrap();
    assert!(compile_fixture_error(&temp.join("app"), "alias-private-package").contains("private"));
    fs::remove_dir_all(temp).unwrap();
}
