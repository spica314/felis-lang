use std::path::{Path, PathBuf};

use neco_rs_parser::{NativeLinkMode, ParsedPackage, ParsedRoot, parse_root};

use crate::cli::select_binary_from_package;
use crate::compiler_pipeline::lower_package_to_ssa;

fn repo_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .expect("repo root")
}

fn selected_fixture_package(root: &Path, binary_name: &str) -> ParsedPackage {
    let ParsedRoot::Package(package) = parse_root(root).expect("fixture parses") else {
        panic!("expected package root");
    };
    select_binary_from_package(package, &PathBuf::from(binary_name)).expect("select binary")
}

fn parse_inline_binary_package(name: &str, source: &str) -> ParsedPackage {
    let source_path = PathBuf::from("src/main.fe");
    let (tokens, syntax) = neco_rs_parser::parse_source(source).expect("parse source");
    let root_dir = repo_root().join("tests/testcases").join(name);
    ParsedPackage {
        manifest_path: root_dir.join("neco-package.json"),
        root_dir,
        manifest: neco_rs_parser::PackageManifest {
            name: name.to_string(),
            dependencies: Vec::new(),
            felis_lib_entrypoint: None,
            felis_bin_entrypoints: vec![source_path.clone()],
            felis_test_entrypoints: Vec::new(),
            native_link_mode: NativeLinkMode::KernelStart,
            native_libraries: Vec::new(),
            native_library_sonames: Default::default(),
        },
        source_files: vec![neco_rs_parser::ParsedSourceFile {
            source: None,
            path: source_path,
            role: neco_rs_parser::SourceFileRole::BinaryEntrypoint,
            tokens,
            syntax: syntax.expect("source file syntax"),
        }],
    }
}

#[test]
fn lowers_exit_fixture_to_program() {
    let root = repo_root().join("tests/testcases/exit-42");
    let ParsedRoot::Package(package) = parse_root(&root).expect("fixture parses") else {
        panic!("expected package root");
    };

    let program = lower_package_to_ssa(&package).expect("lower fixture");
    assert_eq!(
        super::codegen_cli::run_source_module(&program, "exit-42"),
        42
    );
}

#[test]
fn rejects_workspace_dependency_without_workspace() {
    let root = repo_root().join("tests/testcases/workspace-dependency-without-workspace");
    let ParsedRoot::Package(package) = parse_root(&root).expect("fixture parses") else {
        panic!("expected package root");
    };

    let error = lower_package_to_ssa(&package)
        .err()
        .expect("lowering must reject workspace dependencies without workspace");
    assert!(
        error
            .to_string()
            .contains("`workspace: true` dependencies require a containing workspace"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_unknown_package_qualified_use() {
    let package = parse_inline_binary_package(
        "unknown-package-qualified-use",
        r#"
#use missing-package::default_value;
#entrypoint main;

#fn default_value : i32 {
    42i32
}

#fn main : () {
    ()
}
"#,
    );

    let error = lower_package_to_ssa(&package)
        .err()
        .expect("lowering must reject unknown package use");
    assert!(
        error
            .to_string()
            .contains("unknown package-qualified use `missing-package`"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_array_method_get() {
    let package = parse_inline_binary_package(
        "array-method-get",
        r#"
#use std_core::io::IO;
#use std_core::primitive::array::Array;
#use std_core::primitive::i32::i32;
#entrypoint main;

#fn main : () #with IO {
    #let array_ref : Array i32 1i32 <- IO::array_new i32 1i32;
    #let code : i32 = array_ref .> get 0i32;
    #let _ : () <- IO::sys_exit code;
    ()
}
"#,
    );

    let _error = lower_package_to_ssa(&package)
        .err()
        .expect("lowering must reject array `.> get`");
}

#[test]
fn rejects_array_method_set() {
    let package = parse_inline_binary_package(
        "array-method-set",
        r#"
#use std_core::io::IO;
#use std_core::primitive::array::Array;
#use std_core::primitive::i32::i32;
#entrypoint main;

#fn main : () #with IO {
    #let array_ref : Array i32 1i32 <- IO::array_new i32 1i32;
    array_ref .> set 0i32 42i32;
    ()
}
"#,
    );

    let _error = lower_package_to_ssa(&package)
        .err()
        .expect("lowering must reject array `.> set`");
}

#[test]
fn rejects_array_method_len() {
    let package = parse_inline_binary_package(
        "array-method-len",
        r#"
#use std_core::io::IO;
#use std_core::primitive::array::ArrayVL;
#use std_core::primitive::i32::i32;
#entrypoint main;

#fn main : () #with IO {
    #let arrayvl : ArrayVL i32 <- IO::arrayvl_new i32 1i32;
    #let code : i32 = arrayvl .> len;
    #let _ : () <- IO::sys_exit code;
    ()
}
"#,
    );

    let _error = lower_package_to_ssa(&package)
        .err()
        .expect("lowering must reject array `.> len`");
}

#[test]
fn rejects_duplicate_struct_fields() {
    let package = parse_inline_binary_package(
        "duplicate-struct-fields",
        r#"
#use std_core::io::IO;
#use std_core::primitive::i32::i32;
#entrypoint main;

#struct Span : Type[0] {
    start : i32,
    start : i32,
}

#fn main : () #with IO {
    #let _ : () <- IO::sys_exit 0i32;
    ()
}
"#,
    );

    let error = lower_package_to_ssa(&package)
        .err()
        .expect("lowering must reject duplicate struct fields");
    assert!(
        error
            .to_string()
            .contains("duplicate field `start` in struct `Span`"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_invalid_struct_kind_annotation() {
    let package = parse_inline_binary_package(
        "invalid-struct-kind",
        r#"
#use std_core::primitive::i32::i32;

#struct Point : i32 {
    x : i32,
}

#entrypoint main;

#fn main : () {
    ()
}
"#,
    );

    let error = lower_package_to_ssa(&package)
        .err()
        .expect("lowering must reject invalid struct kind");
    assert!(
        error
            .to_string()
            .contains("struct `Point` kind must end in `Type[0]`")
    );
}

#[test]
fn rejects_invalid_type_kind_annotation() {
    let package = parse_inline_binary_package(
        "invalid-type-kind",
        r#"
#use std_core::primitive::bool::bool;
#use std_core::primitive::i32::i32;

#type Value : bool {
    single : i32 -> Value,
}

#entrypoint main;

#fn main : () {
    ()
}
"#,
    );

    let error = lower_package_to_ssa(&package)
        .err()
        .expect("lowering must reject invalid type kind");
    assert!(
        error
            .to_string()
            .contains("type `Value` kind must end in `Type[0]`")
    );
}

#[test]
fn rejects_invalid_constructor_result_type() {
    let package = parse_inline_binary_package(
        "invalid-constructor-result-type",
        r#"
#use std_core::primitive::i32::i32;

#type Value : Type[0] {
    single : i32 -> Vaule,
}

#entrypoint main;

#fn main : () {
    ()
}
"#,
    );

    let error = lower_package_to_ssa(&package)
        .err()
        .expect("lowering must reject constructor typo");
    assert!(
        error
            .to_string()
            .contains("constructor `single` result type must be `Value`")
    );
}

#[test]
fn rejects_struct_and_type_name_collision() {
    let package = parse_inline_binary_package(
        "type-name-collision",
        r#"
#use std_core::primitive::i32::i32;

#type Token : Type[0] {
    value : i32 -> Token,
}

#struct Token : Type[0] {
    value : i32,
}

#entrypoint main;

#fn main : () {
    ()
}
"#,
    );

    let error = lower_package_to_ssa(&package)
        .err()
        .expect("lowering must reject type-name collision");
    assert!(
        error
            .to_string()
            .contains("type name `Token` is already used by an algebraic type")
    );
}

#[test]
fn rejects_duplicate_pure_functions() {
    let package = parse_inline_binary_package(
        "duplicate-pure-functions",
        r#"
#use std_core::io::IO;
#use std_core::primitive::i32::i32;
#entrypoint main;

#fn answer : i32 {
    1i32
}

#fn answer : i32 {
    2i32
}

#fn main : () #with IO {
    #let _ : () <- IO::sys_exit 0i32;
    ()
}
"#,
    );

    let error = lower_package_to_ssa(&package)
        .err()
        .expect("lowering must reject duplicate pure functions");
    assert!(
        error
            .to_string()
            .contains("duplicate function `answer` is not supported"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_duplicate_statement_functions() {
    let package = parse_inline_binary_package(
        "duplicate-statement-functions",
        r#"
#use std_core::io::IO;
#use std_core::primitive::i32::i32;
#entrypoint main;

#fn write_once : () #with IO {
    ()
}

#fn write_once : () #with IO {
    ()
}

#fn main : () #with IO {
    #let _ : () <- IO::sys_exit 0i32;
    ()
}
"#,
    );

    let error = lower_package_to_ssa(&package)
        .err()
        .expect("lowering must reject duplicate statement functions");
    assert!(
        error
            .to_string()
            .contains("duplicate function `write_once` is not supported"),
        "unexpected error: {error}"
    );
}

#[test]
fn lowers_recursive_pure_function_over_runtime_type_rc_value() {
    let root = repo_root().join("tests/testcases/type-rc-parser-basic");
    let package = selected_fixture_package(&root, "type-rc-parser-basic");

    lower_package_to_ssa(&package).expect("lowering recursive pure call");
}
