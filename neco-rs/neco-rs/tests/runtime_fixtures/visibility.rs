#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{fs, os::unix::fs::symlink, process::Command};
fn package(mode: &str, declarations: &str, body: &str, module: &str) -> std::path::PathBuf {
    let temp = runtime_temp_dir("visibility");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let root = temp.join("app");
    fs::create_dir(&root).unwrap();
    fs::write(root.join("neco-package.json"), format!(r#"{{"name":"access_app","felis-bin-entrypoints":["main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
    fs::write(root.join("main.fe"), format!("#pub #mod model; {declarations} #entrypoint main; #fn main : () #with IO {{ {body} () }}")).unwrap();
    fs::write(root.join("model.fe"), module).unwrap();
    if module.contains("#pub #mod child;") {
        fs::create_dir(root.join("model")).unwrap();
        fs::write(root.join("model/child.fe"), "#use #package::model::Token; #pub #fn read : i32 {#package::model::token_code (Token::token (#package::model::hidden))}").unwrap();
    }
    root
}
const MODEL: &str = r#"
#use std_core::primitive::i32::i32;
#pub #mod child;
#pub #type Token : Type[0] { token : i32 -> Token, #pub public_token : i32 -> Token, }
#pub #struct Cell : Type[0] { hidden : i32, #pub visible : i32, }
#pub #struct Info : Type[0] { kind : Type[0], }
#fn meta : (t:Type[0]) -> Type[0] {t}
#pub #fn info_new : Info { Info {kind=meta i32} }
#bind_builtin "i32_add" #as hidden_add;
#type Secret : Type[0] { secret : Secret, }
#fn hidden : i32 { 42i32 }
#pub #fn token_new : Token { Token::token hidden }
#pub #fn token_code : (t:Token)->i32 { #match t {Token::token n => n, Token::public_token n => n,} }
#pub #fn cell_new : Cell { Cell {hidden=40i32,visible=2i32} }
#pub #fn cell_code : (c:Cell)->i32 { #let Cell {hidden=x,visible=y}=c; i32_add x y }
"#;
#[test]
fn visibility_abstract_factory_and_public_members_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        let root = package(
            mode,
            "#use #package::model::Token; #use #package::model::Cell;",
            "#let n = #package::model::token_code (#package::model::token_new); #let c = #package::model::cell_new; #let x = #package::model::cell_code c; #let p = #package::model::token_code (Token::public_token (#package::model::child::read)); #let _ <- IO::sys_exit (i32_add (i32_sub n x) p);",
            MODEL,
        );
        let binary = compile_fixture(&root, "visibility");
        let cli = root.join("cli");
        neco_rs::run_cli(vec![
            "neco-rs".into(),
            "build".into(),
            root.display().to_string(),
            "-o".into(),
            cli.display().to_string(),
        ])
        .unwrap();
        assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
        for executable in [&binary, &cli] {
            let output = Command::new(executable).output().unwrap();
            assert_eq!(output.status.code(), Some(42), "{output:?}");
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
        }
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(root.parent().unwrap()).unwrap();
    }
}
#[test]
fn visibility_rejects_private_paths_members_signatures_and_unused_imports() {
    for (declarations, body, module, expected) in [
        (
            "#fn shadow : (access_app:i32) -> i32 {access_app::model::hidden}",
            "",
            MODEL,
            "private declaration",
        ),
        (
            "",
            "#let n=#package::model::hidden_add 1i32 2i32;",
            MODEL,
            "private declaration",
        ),
        (
            "",
            "#let n=hidden_add 1i32 2i32;",
            MODEL,
            "private declaration",
        ),
        (
            "#use #package::model::Info; #fn unused : (info:Info) -> (x:info.kind) -> info.kind {x}",
            "",
            MODEL,
            "private member",
        ),
        (
            "",
            "#let info=#package::model::info_new; #let x:info.kind=37i32;",
            MODEL,
            "private member",
        ),
        (
            "",
            "#let info=#package::model::info_new; #let a=arrayvl_new info.kind 1i32; array_free a;",
            MODEL,
            "private member",
        ),
        (
            "#use #package::model::hidden;",
            "",
            MODEL,
            "private declaration",
        ),
        (
            "#use #package::model::hidden #as renamed;",
            "",
            MODEL,
            "private declaration",
        ),
        (
            "",
            "#let n=#package::model::hidden;",
            MODEL,
            "private declaration",
        ),
        (
            "#pub #use #package::model::hidden;",
            "",
            MODEL,
            "private declaration",
        ),
        (
            "#use #package::model::Token;",
            "#let t=Token::token 0i32; #package::model::token_code t;",
            MODEL,
            "private member",
        ),
        (
            "#use #package::model::Token; #fn unused : (t:Token)->i32 { #match t {Token::token n=>n,Token::public_token n=>n,} }",
            "",
            MODEL,
            "private member",
        ),
        (
            "#use #package::model::Cell;",
            "#let c=Cell {hidden=1i32,visible=2i32}; #package::model::cell_code c;",
            MODEL,
            "private member",
        ),
        (
            "",
            "#let c=#package::model::cell_new; #let n=c.hidden;",
            MODEL,
            "private member",
        ),
        (
            "#use #package::model::Cell;",
            "#let Cell {hidden=x,visible=y}=#package::model::cell_new;",
            MODEL,
            "private member",
        ),
        (
            "#use #package::model::Cell;",
            "#let n=#match #package::model::cell_new {Cell {hidden=x,visible=y}=>x,};",
            MODEL,
            "private member",
        ),
        (
            "",
            "",
            "#type Hidden : Type[0] {x:Hidden,} #pub #fn leak : Hidden {Hidden::x}",
            "private declaration",
        ),
        (
            "",
            "",
            "#type Hidden : Type[0] {x:Hidden,} #pub #struct Leak : Type[0] {#pub field:Hidden,}",
            "private declaration",
        ),
        (
            "",
            "",
            "#type Hidden : Type[0] {x:Hidden,} #pub #type Leak : Type[0] {#pub x:Hidden -> Leak,}",
            "private declaration",
        ),
        (
            "#use std_core::primitive::vec::Vec;",
            "#let v=Vec::vec u8 (arrayvl_new u8 1i32) 0i32; vec_free u8 v;",
            MODEL,
            "private member",
        ),
        (
            "#use std_core::string::String;",
            "#let s=String::string (vec_new u8 0i32); string_free s;",
            MODEL,
            "private member",
        ),
        (
            "#use std_core::path::PathBuf;",
            "#let p=PathBuf::path (arrayvl_new u8 1i32) 0i32; pathbuf_free p;",
            MODEL,
            "private member",
        ),
    ] {
        let root = package("kernel-start", declarations, body, module);
        let err = compile_fixture_error(&root, "visibility-reject");
        assert!(err.contains(expected), "{declarations} {body}: {err}");
        fs::remove_dir_all(root.parent().unwrap()).unwrap();
    }
}

#[test]
fn visibility_unaliased_cross_package_private_import_is_rejected() {
    let root = package("kernel-start", "#use external::hidden;", "", MODEL);
    let dep = root.parent().unwrap().join("external");
    fs::create_dir(&dep).unwrap();
    fs::write(
        dep.join("neco-package.json"),
        r#"{"name":"external","felis-lib-entrypoint":"lib.fe"}"#,
    )
    .unwrap();
    fs::write(dep.join("lib.fe"), "#fn hidden : i32 {42i32}").unwrap();
    fs::write(root.join("neco-package.json"), r#"{"name":"access_app","felis-bin-entrypoints":["main.fe"],"dependencies":{"external":{"workspace":true}}}"#).unwrap();
    fs::write(
        root.parent().unwrap().join("neco-package.json"),
        r#"{"workspace":{"members":["app","external"]}}"#,
    )
    .unwrap();
    let err = compile_fixture_error(&root, "private-dependency");
    assert!(err.contains("private declaration"), "{err}");
    fs::write(dep.join("lib.fe"), "#pub #fn hidden : i32 {42i32}").unwrap();
    let binary = compile_fixture(&root, "public-dependency");
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(root.parent().unwrap()).unwrap();
}
