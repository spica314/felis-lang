use std::path::PathBuf;

use neco_rs_parser::{ParsedRoot, parse_root, parse_source};

fn repo_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .expect("repo root")
}

#[test]
fn parses_package_fixtures() {
    let root = repo_root().join("tests/testcases");
    let entries = std::fs::read_dir(&root).expect("testcases dir");

    for entry in entries {
        let path = entry.expect("testcase entry").path();
        if !path.join("neco-package.json").exists() {
            continue;
        }
        // These sources intentionally exercise syntax that the parser rejects.
        if path
            .file_name()
            .is_some_and(|name| name == "primitive-reference-mutability")
        {
            continue;
        }

        parse_root(&path)
            .unwrap_or_else(|error| panic!("fixture `{}` should parse: {error}", path.display()));
    }
}

#[test]
fn rejects_removed_reference_syntax_fixtures() {
    let source_dir = repo_root().join("tests/testcases/primitive-reference-mutability/src");
    for entry in std::fs::read_dir(&source_dir).expect("reference rejection fixture source dir") {
        let path = entry.expect("fixture source").path();
        let source = std::fs::read_to_string(&path).expect("fixture source contents");
        let error = parse_source(&source).expect_err("removed reference syntax must be rejected");
        assert!(
            error.to_string().contains("removed"),
            "unexpected diagnostic for {}: {error}",
            path.display()
        );
    }
}

#[test]
fn parses_std_workspace() {
    let parsed = parse_root(repo_root().join("std")).expect("std workspace parses");
    let ParsedRoot::Workspace(workspace) = parsed else {
        panic!("expected workspace root");
    };
    assert!(!workspace.packages.is_empty());
}

#[test]
fn rejects_duplicate_workspace_package_names() {
    let root = repo_root().join("tests/testcases/manifest-invalid/duplicate-package-names");
    let error = parse_root(&root).expect_err("workspace should reject duplicate package names");
    assert!(
        error
            .to_string()
            .contains("duplicate workspace package name `duplicate`"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_duplicate_dependency_entries() {
    let root = repo_root().join("tests/testcases/manifest-invalid/duplicate-dependency-entry");
    let error = parse_root(&root).expect_err("package should reject duplicate dependencies");
    assert!(
        error.to_string().contains("duplicate dependency `std`"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_duplicate_binary_entrypoint_paths() {
    let root = repo_root().join("tests/testcases/manifest-invalid/duplicate-bin-entrypoint-path");
    let error = parse_root(&root).expect_err("package should reject duplicate binary entrypoints");
    assert!(
        error
            .to_string()
            .contains("duplicate binary entrypoint path `src/main.fe`"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_unknown_manifest_fields() {
    let root = repo_root().join("tests/testcases/manifest-invalid/unknown-package-field");
    let error = parse_root(&root).expect_err("package should reject unknown manifest fields");
    assert!(
        error
            .to_string()
            .contains("manifest contains unknown field `felis-bin-entrypoint`"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_unknown_workspace_fields() {
    let root = repo_root().join("tests/testcases/manifest-invalid/unknown-workspace-field");
    let error = parse_root(&root).expect_err("workspace should reject unknown fields");
    assert!(
        error
            .to_string()
            .contains("`workspace` contains unknown field `member`"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_unknown_dependency_fields() {
    let root = repo_root().join("tests/testcases/manifest-invalid/unknown-dependency-field");
    let error = parse_root(&root).expect_err("package should reject unknown dependency fields");
    assert!(
        error
            .to_string()
            .contains("dependency entry contains unknown field `workspacce`"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_native_libraries_without_libc_start() {
    let root = repo_root().join("tests/testcases/manifest-invalid/native-libraries-kernel-start");
    let error = parse_root(&root).expect_err("package should reject ignored native libraries");
    assert!(
        error
            .to_string()
            .contains("`native-libraries` requires `native-link-mode` to be `libc-start`"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_absolute_workspace_member_paths() {
    let root = repo_root().join("tests/testcases/manifest-invalid/absolute-member-path");
    let error = parse_root(&root).expect_err("workspace should reject absolute member paths");
    assert!(
        error
            .to_string()
            .contains("workspace member path `/tmp/outside` must stay within the manifest root"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_parent_workspace_member_paths() {
    let root = repo_root().join("tests/testcases/manifest-invalid/parent-member-path");
    let error = parse_root(&root).expect_err("workspace should reject parent member paths");
    assert!(
        error
            .to_string()
            .contains("workspace member path `../outside` must stay within the manifest root"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_empty_workspace_member_paths() {
    let root = repo_root().join("tests/testcases/manifest-invalid/empty-member-path");
    let error = parse_root(&root).expect_err("workspace should reject empty member paths");
    assert!(
        error
            .to_string()
            .contains("workspace member path must not be empty"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_empty_workspace_members_lists() {
    let root = repo_root().join("tests/testcases/manifest-invalid/empty-members-list");
    let error = parse_root(&root).expect_err("workspace should reject empty members list");
    assert!(
        error
            .to_string()
            .contains("`workspace.members` must contain at least one path"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_entrypoint_paths_that_escape_package_roots() {
    let root = repo_root().join("tests/testcases/manifest-invalid/parent-entrypoint-path");
    let error = parse_root(&root).expect_err("package should reject escaping entrypoint paths");
    assert!(
        error
            .to_string()
            .contains("binary entrypoint path `../main.fe` must stay within the manifest root"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_empty_binary_entrypoint_paths() {
    let root = repo_root().join("tests/testcases/manifest-invalid/empty-bin-entrypoint-path");
    let error = parse_root(&root).expect_err("package should reject empty binary entrypoint paths");
    assert!(
        error
            .to_string()
            .contains("binary entrypoint path must not be empty"),
        "unexpected error: {error}"
    );
}

#[test]
fn parses_ascii_char_literals() {
    let source = r#"
#fn first_char : u8 {
    'A'
}

#fn newline_char : u8 {
    '\n'
}
"#;
    let (_, syntax) = parse_source(source).expect("source parses");
    let syntax = syntax.expect("source file");
    assert_eq!(syntax.items.len(), 2);
}

#[test]
fn rejects_non_ascii_char_literals() {
    let source = r#"
#fn non_ascii_char : u8 {
    'あ'
}
"#;
    let error = parse_source(source).expect_err("source should fail");
    assert!(
        error.to_string().contains("char literal must be ASCII"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_unterminated_block_comment() {
    let source = r#"
#fn main : i32 {
    42i32
}
/* missing close
"#;
    let error = parse_source(source).expect_err("source should fail");
    assert!(
        error.to_string().contains("unterminated block comment"),
        "unexpected error: {error}"
    );
}
