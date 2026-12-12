use crate::compiler_pipeline::lower_package_to_ssa;

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn shared_bodies_preserve_shadowing_and_call_specific_type_bindings() {
    use neco_rs_parser::{NativeLinkMode, ParsedPackage, ParsedSourceFile, SourceFileRole};
    use std::path::PathBuf;
    let unused = (0..128)
        .map(|n| format!("#fn unused{n} : i32 {{ #if true {{ 1i32 }} #else {{ 2i32 }} }}\n"))
        .collect::<String>();
    let source = format!(
        r#"
        {unused}
        #fn identity : (T : Type[0]) -> (x : T) -> T {{ x }}
        #fn selected : i32 {{ 9i32 }}
        #fn nested : (x : i32) -> i32 {{
            #if true {{ #let x = 3i32; #if true {{ x }} #else {{ 4i32 }} }}
            #else {{ x }}
        }}
        #entrypoint main;
        #fn main : () #with IO {{
            #let x = 7i32;
            #let local = nested x;
            #let selected = 5i32;
            #let a = identity i32 local;
            #let b = identity u8 2u8;
            #let a = i32_add a (i32_from_u8 b);
            #let a = i32_add a x;
            #let _ <- IO::sys_exit (i32_add a selected);
            ()
        }}
    "#
    );
    let (tokens, syntax) = neco_rs_parser::parse_source(&source).unwrap();
    let root =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/shared-declarations");
    let source_path = PathBuf::from("src/main.fe");
    let package = ParsedPackage {
        manifest_path: root.join("neco-package.json"),
        root_dir: root,
        manifest: neco_rs_parser::PackageManifest {
            name: "shared-declarations".into(),
            dependencies: vec![],
            felis_lib_entrypoint: None,
            felis_bin_entrypoints: vec![source_path.clone()],
            felis_test_entrypoints: vec![],
            native_link_mode: NativeLinkMode::KernelStart,
            native_libraries: vec![],
            native_library_sonames: Default::default(),
        },
        source_files: vec![ParsedSourceFile {
            source: None,
            path: source_path,
            role: SourceFileRole::BinaryEntrypoint,
            tokens,
            syntax: syntax.unwrap(),
        }],
    };
    let program = lower_package_to_ssa(&package).unwrap();
    let bytes = crate::tests::codegen_cli::source_bytes(&program);
    let unique = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let dir = std::env::temp_dir().join(format!("neco-shared-declarations-{unique}"));
    std::fs::create_dir(&dir).unwrap();
    let binary = dir.join("main");
    std::fs::write(&binary, bytes).unwrap();
    crate::cli::set_output_executable(&binary).unwrap();
    let output = std::process::Command::new(&binary).output().unwrap();
    std::fs::remove_dir_all(dir).unwrap();
    assert_eq!(output.status.code(), Some(17), "{output:?}");
}
