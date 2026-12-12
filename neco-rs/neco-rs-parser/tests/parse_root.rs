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

    let mut paths = Vec::new();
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
        paths.push(path);
    }
    paths.sort();
    for (path, result) in parse_fixture_paths(&paths) {
        result.unwrap_or_else(|error| panic!("fixture `{}` should parse: {error}", path.display()));
    }
}

// Each worker owns its parser state and only reads fixture inputs. No parsed
// result or artifact is reused, and every fixture is checked before reporting.
fn parse_fixture_paths(paths: &[PathBuf]) -> Vec<(PathBuf, neco_rs_parser::Result<()>)> {
    let workers = std::thread::available_parallelism()
        .map_or(1, usize::from)
        .min(8);
    let chunk_size = paths.len().div_ceil(workers).max(1);
    std::thread::scope(|scope| {
        let handles: Vec<_> = paths
            .chunks(chunk_size)
            .map(|chunk| {
                scope.spawn(move || {
                    chunk
                        .iter()
                        .map(|path| (path.clone(), parse_root(path).map(|_| ())))
                        .collect::<Vec<_>>()
                })
            })
            .collect();
        handles
            .into_iter()
            .flat_map(|handle| handle.join().expect("fixture parse worker panicked"))
            .collect()
    })
}

#[test]
fn fixture_parse_workers_keep_each_rejection_and_success() {
    let fixtures = repo_root().join("tests/testcases");
    let paths = [
        fixtures.join("i32-ops"),
        fixtures.join("manifest-invalid/duplicate-dependency-entry"),
        fixtures.join("manifest-invalid/unknown-package-field"),
        fixtures.join("panic-basic"),
    ];
    let results = parse_fixture_paths(&paths);
    assert_eq!(results.len(), paths.len());
    for ((path, result), expected) in results.into_iter().zip(paths.iter()) {
        assert_eq!(&path, expected);
        match path.file_name().unwrap().to_str().unwrap() {
            "duplicate-dependency-entry" => {
                assert!(
                    result
                        .unwrap_err()
                        .to_string()
                        .contains("duplicate dependency")
                );
            }
            "unknown-package-field" => {
                assert!(result.unwrap_err().to_string().contains("unknown field"));
            }
            _ => result.unwrap(),
        }
    }
    assert!(parse_fixture_paths(&[]).is_empty());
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

#[test]
fn validates_native_soname_fixtures() {
    let ParsedRoot::Package(package) =
        parse_root(repo_root().join("tests/testcases/native-sonames")).unwrap()
    else {
        panic!("package");
    };
    assert_eq!(
        package.manifest.native_sonames().unwrap(),
        ["libc.so.6", "libm.so.6", "libc.so.6"]
    );
    for (name, diagnostic) in [
        ("sonames-unknown", "has no known SONAME"),
        ("sonames-unlisted", "not listed"),
        ("sonames-empty", "must be nonempty"),
        ("sonames-nul", "no NUL"),
        ("sonames-slash", "path separators"),
        ("sonames-backslash", "path separators"),
        ("sonames-value-type", "must be a string"),
        ("sonames-object-type", "must be a JSON object"),
        ("libraries-nul", "bare linker library name"),
        ("sonames-workspace", "package-only fields"),
    ] {
        let path = repo_root()
            .join("tests/testcases/manifest-invalid")
            .join(name);
        let error = parse_root(&path).unwrap_err().to_string();
        assert!(error.contains(diagnostic), "{name}: {error}");
        assert!(error.contains("neco-package.json"), "{name}: {error}");
    }
}

#[test]
fn book_mathematical_sources_parse_without_claiming_proof_checking() {
    use neco_rs_parser::Item;
    // These are AST declaration inventories, not evidence of valid proofs.
    // Keep names (including duplicates) so equal counts cannot hide replacements
    // or a declaration being classified as the wrong kind of item.
    for (path, props, theorems) in [
        (
            "std/std_math/src/math/eq/eq.fe",
            &["Eq"][..],
            &["eq_congr", "eq_sym", "eq_trans", "eq_transport"][..],
        ),
        ("std/std_math/src/math/nat/nat.fe", &[][..], &[][..]),
        (
            "std/std_math/src/math/nat/nat_add.fe",
            &[][..],
            &[
                "nat_add_assoc",
                "nat_add_comm",
                "nat_add_x_succ_y_eq_succ_add_x_y",
                "nat_add_x_zero_eq_x",
                "nat_add_zero_x_eq_x",
            ][..],
        ),
    ] {
        let source = std::fs::read_to_string(repo_root().join(path)).unwrap();
        let (_, parsed) = parse_source(&source).unwrap();
        let items = parsed.unwrap().items;
        let mut actual_props = Vec::new();
        let mut actual_theorems = Vec::new();
        for item in &items {
            match item {
                Item::Prop(prop) => actual_props.push(prop.name.name.as_str()),
                Item::Theorem(theorem) => actual_theorems.push(theorem.name.name.as_str()),
                _ => {}
            }
        }
        actual_props.sort_unstable();
        actual_theorems.sort_unstable();
        assert_eq!(actual_props, props, "{path}: proposition declarations");
        assert_eq!(actual_theorems, theorems, "{path}: theorem declarations");
    }
}
