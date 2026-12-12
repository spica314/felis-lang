use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::{SystemTime, UNIX_EPOCH};

use neco_rs_parser::{NativeLinkMode, ParsedPackage, ParsedRoot, parse_root};

use crate::cli::{default_output_path, select_binary_from_package, set_output_executable};
use crate::{Error, run_cli};

fn repo_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .expect("repo root")
}

fn unique_temp_dir(name: &str) -> PathBuf {
    let unique = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .expect("system clock before unix epoch")
        .as_nanos();
    std::env::temp_dir().join(format!("neco-rs-test-{name}-{unique}"))
}

fn selected_fixture_package(root: &Path, binary_name: &str) -> ParsedPackage {
    let ParsedRoot::Package(package) = parse_root(root).expect("fixture parses") else {
        panic!("expected package root");
    };
    select_binary_from_package(package, &PathBuf::from(binary_name)).expect("select binary")
}

pub(super) fn parse_inline_binary_package(name: &str, source: &str) -> ParsedPackage {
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

pub(crate) fn source_bytes(program: &crate::lowering::source_ssa::SourceModule) -> Vec<u8> {
    let verified = crate::core_ir::verify(&program.module).unwrap();
    crate::core_ir::verify_owned(&program.module).unwrap();
    crate::codegen::common_ir::executable_with_data(&verified, program.entry, &program.data)
        .unwrap()
        .to_bytes()
        .unwrap()
}

pub(crate) fn source_image(
    program: &crate::lowering::source_ssa::SourceModule,
    abi: crate::codegen::EntryAbi,
) -> crate::codegen::ProgramImage {
    let verified = crate::core_ir::verify(&program.module).unwrap();
    crate::core_ir::verify_owned(&program.module).unwrap();
    crate::codegen::common_ir::image(&verified, program.entry, &program.data, abi).unwrap()
}

pub(super) fn run_source_module(
    program: &crate::lowering::source_ssa::SourceModule,
    name: &str,
) -> i32 {
    let temp_dir = unique_temp_dir(name);
    fs::create_dir_all(&temp_dir).unwrap();
    let output = temp_dir.join(name);
    fs::write(&output, source_bytes(program)).unwrap();
    set_output_executable(&output).unwrap();
    let result = super::common_ir_artifacts::command_output(&mut Command::new(&output));
    fs::remove_dir_all(temp_dir).unwrap();
    result.status.code().expect("process exit code")
}

#[test]
fn checked_source_internal_calls_use_isolated_typed_frames() {
    for (source, expected) in [
        (
            "#fn add_one : (x : i32) -> i32 { i32_add x 1i32 }",
            "add_one 41i32",
        ),
        (
            "#fn sum : (n : i32) -> i32 { #if i32_eq n 0i32 { 0i32 } #else { i32_add n (sum (i32_sub n 1i32)) } }",
            "i32_add (sum 4i32) 32i32",
        ),
        (
            "#fn mix : (n : i64) -> (b : u8) -> (c : bool) -> i64 { #if c { i64_add n (i64_from_u8 b) } #else { 1i64 } }",
            "i32_from_i64 (mix 40i64 2u8 true)",
        ),
        (
            "#fn read : (r : Rc i32) -> i32 { #let (r, n) = rc_read i32 r; rc_release i32 r; n }",
            "read (rc_new i32 42i32)",
        ),
    ] {
        let package = parse_inline_binary_package(
            "typed-calls",
            &format!(
                "{source} #entrypoint main; #fn main : () #with IO {{ #let n = {expected}; #let _ <- IO::sys_exit n; () }}"
            ),
        );
        let module = crate::compiler_pipeline::lower_package_to_ssa(&package).unwrap();
        assert_eq!(run_source_module(&module, "typed-calls"), 42);
    }
}

#[test]
fn defaults_output_into_package_neco_directory() {
    let root = repo_root().join("tests/testcases/workspace-basic/workspace-app");
    let package = selected_fixture_package(&root, "main");
    let output = default_output_path(&package);
    assert_eq!(output, root.join(".neco").join("main"));
}

#[test]
fn workspace_default_member_selects_only_default_builds() {
    use crate::cli::{select_package_for_build, select_package_for_default_build};
    let root = repo_root().join("projects/plamo-3-translate-0.8b");
    let parsed = parse_root(&root).unwrap();
    let package = select_package_for_default_build(parsed.clone()).unwrap();
    assert_eq!(package.manifest.name, "plamo-translate");
    assert_eq!(
        default_output_path(&package),
        root.join("plamo-translate/.neco/main")
    );
    let package =
        select_package_for_build(parsed.clone(), Path::new("plamo-load-check")).unwrap();
    assert_eq!(package.manifest.name, "plamo-load-check");
    let ParsedRoot::Workspace(mut workspace) = parsed else {
        panic!("workspace")
    };
    workspace.manifest.default_member = None;
    assert!(select_package_for_default_build(ParsedRoot::Workspace(workspace)).is_err());
}

#[test]
fn selects_longest_matching_binary_name() {
    let root = repo_root().join("tests/testcases/if");
    let package = selected_fixture_package(&root, "if-else-if-true");
    assert_eq!(
        package.manifest.felis_bin_entrypoints,
        vec![PathBuf::from("src/if-else-if-true.fe")]
    );
}

#[test]
fn run_cli_returns_target_exit_status() {
    let root = repo_root().join("tests/testcases/exit-42");
    let status = run_cli(vec![
        "neco-rs".to_string(),
        "run".to_string(),
        root.display().to_string(),
    ])
    .expect("run fixture");

    fs::remove_file(root.join(".neco/exit-42")).expect("cleanup output");
    fs::remove_dir(root.join(".neco")).expect("cleanup output dir");

    assert_eq!(status, 42);
}

#[test]
fn run_cli_selects_binary_by_bin_option() {
    let root = repo_root().join("tests/testcases/multi-bin-private-modules");
    let status = run_cli(vec![
        "neco-rs".to_string(),
        "run".to_string(),
        root.display().to_string(),
        "--bin".to_string(),
        "tool".to_string(),
    ])
    .expect("run fixture");

    fs::remove_file(root.join(".neco/tool")).expect("cleanup output");
    fs::remove_dir(root.join(".neco")).expect("cleanup output dir");

    assert_eq!(status, 7);
}

#[test]
fn test_cli_returns_zero_when_all_test_entrypoints_pass() {
    let root = repo_root().join("tests/testcases/neco-test-success");
    let status = run_cli(vec![
        "neco-rs".to_string(),
        "test".to_string(),
        root.display().to_string(),
    ])
    .expect("run test fixtures");

    fs::remove_dir_all(root.join(".neco")).expect("cleanup outputs");

    assert_eq!(status, 0);
}

#[test]
fn test_cli_returns_first_failing_test_status() {
    let root = repo_root().join("tests/testcases/neco-test-failure");
    let status = run_cli(vec![
        "neco-rs".to_string(),
        "test".to_string(),
        root.display().to_string(),
    ])
    .expect("run test fixtures");

    fs::remove_dir_all(root.join(".neco")).expect("cleanup outputs");

    assert_eq!(status, 42);
}

// Exercise selection through its existing caller boundary, including synthetic
// parsed roots whose missing modules must not trigger filesystem reads.
fn selection_package(name: &str, binaries: &[&str]) -> ParsedPackage {
    let mut package = parse_inline_binary_package(name, "#fn placeholder : () { () }");
    package.manifest.felis_bin_entrypoints = binaries.iter().map(PathBuf::from).collect();
    package.source_files.clear();
    package
}

fn selection_workspace(packages: Vec<ParsedPackage>, default: Option<&str>) -> ParsedRoot {
    let root_dir = repo_root().join("tests/testcases");
    ParsedRoot::Workspace(neco_rs_parser::ParsedWorkspace {
        manifest_path: root_dir.join("neco-package.json"),
        manifest: neco_rs_parser::WorkspaceManifest {
            members: packages
                .iter()
                .map(|p| PathBuf::from(&p.manifest.name))
                .collect(),
            default_member: default.map(PathBuf::from),
        },
        root_dir,
        packages,
    })
}

#[test]
fn selection_package_candidate_counts_and_output_matching() {
    use crate::cli::{select_package_for_build, select_package_for_default_build};
    let ambiguous = "package contains multiple binary entrypoints; choose an output path that identifies the target binary";
    for (binaries, output, expected) in [
        (vec![], "anything", Ok(vec![])),
        (vec!["src/one.fe"], "anything", Ok(vec!["src/one.fe"])),
        (
            vec!["src/tool.fe", "src/tool-extra.fe"],
            "my-tool-extra.out",
            Ok(vec!["src/tool-extra.fe"]),
        ),
        (vec!["src/one.fe", "src/two.fe"], "one-two", Err(ambiguous)),
        (vec!["src/one.fe", "src/two.fe"], "unknown", Err(ambiguous)),
    ] {
        let package = selection_package("selection", &binaries);
        let result =
            select_package_for_build(ParsedRoot::Package(package.clone()), Path::new(output));
        match expected {
            Ok(paths) => assert_eq!(
                result.unwrap().manifest.felis_bin_entrypoints,
                paths.iter().map(PathBuf::from).collect::<Vec<_>>()
            ),
            Err(message) => assert_eq!(
                result.unwrap_err().to_string(),
                Error::Unsupported(message.into()).to_string()
            ),
        }
        let default = select_package_for_default_build(ParsedRoot::Package(package));
        if binaries.len() > 1 {
            assert_eq!(
                default.unwrap_err().to_string(),
                Error::Unsupported(ambiguous.into()).to_string()
            );
        } else {
            assert_eq!(
                default.unwrap().manifest.felis_bin_entrypoints,
                binaries.iter().map(PathBuf::from).collect::<Vec<_>>()
            );
        }
    }
}

#[test]
fn selection_workspace_counts_defaults_and_named_ties() {
    use crate::cli::{
        select_package_for_build, select_package_for_default_build, select_package_for_run,
    };
    let a = selection_package("alpha", &["src/tool.fe"]);
    let b = selection_package("bravo", &["src/tool.fe"]);
    let library = selection_package("library", &[]);
    for packages in [vec![], vec![library.clone()]] {
        let root = selection_workspace(packages, None);
        for result in [
            select_package_for_build(root.clone(), Path::new("alpha")),
            select_package_for_default_build(root),
        ] {
            assert_eq!(
                result.unwrap_err().to_string(),
                Error::Unsupported("workspace root does not contain a binary package".into())
                    .to_string()
            );
        }
    }
    let one = selection_workspace(vec![library, a.clone()], None);
    assert_eq!(
        select_package_for_build(one.clone(), Path::new("anything"))
            .unwrap()
            .manifest
            .name,
        "alpha"
    );
    assert_eq!(
        select_package_for_default_build(one).unwrap().manifest.name,
        "alpha"
    );
    let root = selection_workspace(vec![a, b], Some("bravo"));
    assert_eq!(
        select_package_for_default_build(root.clone())
            .unwrap()
            .manifest
            .name,
        "bravo"
    );
    assert_eq!(
        select_package_for_build(root.clone(), Path::new("alpha"))
            .unwrap()
            .manifest
            .name,
        "alpha"
    );
    assert_eq!(select_package_for_build(root.clone(), Path::new("alpha-bravo")).unwrap_err().to_string(), Error::Unsupported("workspace root resolves to multiple binary packages; choose an output path that identifies the target package".into()).to_string());
    for (name, message) in [
        ("tool", "workspace contains multiple binaries named `tool`"),
        ("missing", "workspace does not contain binary `missing`"),
    ] {
        assert_eq!(
            select_package_for_run(root.clone(), Some(name))
                .unwrap_err()
                .to_string(),
            Error::Unsupported(message.into()).to_string()
        );
    }
    let mut broken = root;
    let ParsedRoot::Workspace(ref mut workspace) = broken else {
        unreachable!()
    };
    workspace.manifest.default_member = Some("missing".into());
    assert_eq!(
        select_package_for_default_build(broken)
            .unwrap_err()
            .to_string(),
        Error::Unsupported("workspace default member was not loaded".into()).to_string()
    );
}

#[test]
fn selection_reachability_keeps_library_nested_modules_and_input_order() {
    use crate::cli::{select_package_for_run, select_packages_for_test, test_output_path};
    use neco_rs_parser::{ParsedSourceFile, SourceFileRole};
    let mut package = selection_package("selection-paths", &["src/main.fe", "src/tool.fe"]);
    package.manifest.felis_lib_entrypoint = Some("src/lib.fe".into());
    package.manifest.felis_test_entrypoints = vec!["src/tool.fe".into(), "src/main.fe".into()];
    // Deliberately neither lexical nor traversal order; lib/main share shared.fe.
    for (path, role, source) in [
        (
            "src/tool/nested/leaf.fe",
            SourceFileRole::Module,
            "#fn leaf : () { () }",
        ),
        (
            "src/shared.fe",
            SourceFileRole::Module,
            "#fn shared : () { () }",
        ),
        (
            "src/tool.fe",
            SourceFileRole::BinaryEntrypoint,
            "#mod nested;",
        ),
        (
            "src/main.fe",
            SourceFileRole::BinaryEntrypoint,
            "#mod shared; #mod missing;",
        ),
        (
            "src/lib.fe",
            SourceFileRole::LibraryEntrypoint,
            "#mod shared;",
        ),
        ("src/tool/nested.fe", SourceFileRole::Module, "#mod leaf;"),
        (
            "src/unrelated.fe",
            SourceFileRole::Module,
            "#fn unrelated : () { () }",
        ),
    ] {
        let (tokens, syntax) = neco_rs_parser::parse_source(source).unwrap();
        package.source_files.push(ParsedSourceFile {
            source: None,
            path: package.root_dir.join(path),
            role,
            tokens,
            syntax: syntax.unwrap(),
        });
    }
    for (name, expected) in [
        (
            "tool",
            vec![
                "src/tool/nested/leaf.fe",
                "src/shared.fe",
                "src/tool.fe",
                "src/lib.fe",
                "src/tool/nested.fe",
            ],
        ),
        ("main", vec!["src/shared.fe", "src/main.fe", "src/lib.fe"]),
    ] {
        let selected =
            select_package_for_run(ParsedRoot::Package(package.clone()), Some(name)).unwrap();
        assert_eq!(
            selected.manifest.felis_bin_entrypoints,
            vec![PathBuf::from(format!("src/{name}.fe"))]
        );
        assert_eq!(
            selected
                .source_files
                .iter()
                .map(|f| f.path.clone())
                .collect::<Vec<_>>(),
            expected
                .iter()
                .map(|p| package.root_dir.join(p))
                .collect::<Vec<_>>()
        );
        assert_eq!(
            selected.source_files,
            package
                .source_files
                .iter()
                .filter(|f| expected.iter().any(|p| f.path == package.root_dir.join(p)))
                .cloned()
                .collect::<Vec<_>>()
        );
    }
    let tests = select_packages_for_test(ParsedRoot::Package(package.clone()));
    assert_eq!(tests.len(), 2);
    for (selected, name) in tests.iter().zip(["tool", "main"]) {
        assert_eq!(
            selected.manifest.felis_bin_entrypoints,
            vec![PathBuf::from(format!("src/{name}.fe"))]
        );
        assert_eq!(
            test_output_path(selected),
            package.root_dir.join(".neco/test").join(name)
        );
    }
}

#[test]
fn selection_public_api_and_cli_artifacts_match() {
    let temp = unique_temp_dir("selection-api-cli");
    fs::create_dir_all(&temp).unwrap();
    // Stable caller-provided location also captures a before/after snapshot when
    // explicitly requested by the refactor validation command.
    let snapshot = std::env::var_os("FELIS_SELECTION_SNAPSHOT").map(PathBuf::from);
    if let Some(dir) = &snapshot {
        fs::create_dir_all(dir).unwrap();
    }
    for (case, fixture, output_name) in [
        ("package", "exit-42", "exit-42"),
        ("workspace", "workspace-runtime-dependency", "workspace-app"),
    ] {
        let input = repo_root().join("tests/testcases").join(fixture);
        let api = temp.join(format!("api-{output_name}"));
        let cli = temp.join(format!("cli-{output_name}"));
        crate::compile_path_to_elf(&input, &api).unwrap();
        assert_eq!(
            run_cli([
                "neco-rs".into(),
                "build".into(),
                input.display().to_string(),
                "-o".into(),
                cli.display().to_string()
            ])
            .unwrap(),
            0
        );
        let bytes = fs::read(&api).unwrap();
        assert_eq!(bytes, fs::read(&cli).unwrap());
        let api_status = Command::new(&api).output().unwrap();
        let cli_status = Command::new(&cli).output().unwrap();
        assert_eq!(api_status, cli_status);
        assert_eq!(api_status.status.code(), Some(42));
        if let Some(dir) = &snapshot {
            fs::write(dir.join(format!("{case}.elf")), bytes).unwrap();
            fs::write(
                dir.join(format!("{case}.result")),
                format!("{api_status:?}\n"),
            )
            .unwrap();
        }
    }
    fs::remove_dir_all(temp).unwrap();
}
