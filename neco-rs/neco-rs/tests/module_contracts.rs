//! Public dependency/module contracts. PTX assertions are driver-free only.
#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use neco_rs::{compile_path_to_elf, run_cli};
use std::{
    fs,
    path::PathBuf,
    process::Command,
    sync::atomic::{AtomicUsize, Ordering},
};
struct Workspace(PathBuf);
impl Workspace {
    fn new(mode: &str, reverse: bool) -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let dir = std::env::temp_dir().join(format!(
            "felis-module-contracts-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&dir).unwrap();
        let public_root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("../..")
            .canonicalize()
            .unwrap();
        std::os::unix::fs::symlink(public_root.join("std"), dir.join("std")).unwrap();
        let members = if reverse {
            r#"["app","facade","origin"]"#
        } else {
            r#"["origin","facade","app"]"#
        };
        fs::write(
            dir.join("neco-package.json"),
            format!(r#"{{"workspace":{{"members":{members},"default-member":"app"}}}}"#),
        )
        .unwrap();
        let w = Self(dir);
        for (name, deps) in [
            ("origin", "{}"),
            ("facade", r#"{"origin":{"workspace":true}}"#),
            ("app", r#"{"facade":{"workspace":true}}"#),
        ] {
            fs::create_dir(w.0.join(name)).unwrap();
            w.write(&format!("{name}/neco-package.json"), &format!(r#"{{"name":"{name}","felis-lib-entrypoint":"lib.fe","felis-bin-entrypoints":["main.fe"],"native-link-mode":"{mode}","dependencies":{deps}}}"#));
            w.write(&format!("{name}/lib.fe"), "");
            w.write(
                &format!("{name}/main.fe"),
                "#entrypoint main; #fn main : () {()}",
            );
        }
        w.write(
            "origin/lib.fe",
            if reverse {
                "#pub #mod other; #pub #mod api;"
            } else {
                "#pub #mod api; #pub #mod other;"
            },
        );
        w.write("origin/api.fe", API);
        w.write(
            "origin/other.fe",
            "#pub #type Value : Type[0] {#pub value:i32 -> Value,}",
        );
        w.write("facade/lib.fe", FACADE);
        w.write("app/main.fe", APP);
        w
    }
    fn write(&self, path: &str, source: &str) {
        fs::write(self.0.join(path), source).unwrap();
    }
    fn cli(&self, output: &std::path::Path) -> Vec<String> {
        vec![
            "neco-rs".into(),
            "build".into(),
            self.0.join("app").display().to_string(),
            "-o".into(),
            output.display().to_string(),
        ]
    }
    fn runs(&self, stdout: &[u8]) {
        let api = self.0.join("api-elf");
        let cli = self.0.join("cli-elf");
        compile_path_to_elf(&self.0.join("app"), &api).unwrap();
        assert_eq!(run_cli(self.cli(&cli)).unwrap(), 0);
        assert_eq!(fs::read(&api).unwrap(), fs::read(&cli).unwrap());
        for exe in [&api, &cli] {
            let out = Command::new(exe).output().unwrap();
            assert_eq!(out.status.code(), Some(42), "{out:?}");
            assert_eq!(out.stdout, stdout);
            assert!(out.stderr.is_empty(), "{out:?}");
        }
        fs::remove_file(api).unwrap();
        fs::remove_file(cli).unwrap();
    }
    fn rejects(&self, label: &str, diagnostic: &str) {
        let api = self.0.join("rejected-api");
        let cli = self.0.join("rejected-cli");
        let a = compile_path_to_elf(&self.0.join("app"), &api)
            .unwrap_err()
            .to_string();
        let c = run_cli(self.cli(&cli)).unwrap_err().to_string();
        for error in [&a, &c] {
            assert!(
                error.contains(diagnostic),
                "{label}: expected {diagnostic:?}: {error}"
            );
        }
        assert_eq!(a, c, "{label}: API/CLI diagnostics differ");
        assert!(
            !api.exists() && !cli.exists(),
            "{label}: rejected build published ELF"
        );
        assert!(
            !self.0.join("app/.neco/kernel.ptx").exists(),
            "{label}: rejected build published PTX"
        );
    }
}
impl Drop for Workspace {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
const API: &str = r#"
#pub #type Value : Type[0] {#pub value : i32 -> Value,}
#pub #fn extract : (x:Value) -> i32 {#match x {Value::value n => n,}}
#pub #fn emit : (n:i32) -> i32 #with IO {#let stdout <- IO::stdout; #let _ <- IO::sys_write stdout "origin" 6i32; n}
#pub #fn identity : (t:Type[0]) -> (x:t) -> t {x}
"#;
const FACADE: &str = r#"
#pub #use origin::api::Value #as Exported;
#pub #use origin::api::extract #as read;
#pub #use origin::api::emit #as write;
#pub #use origin::api::identity #as identity;
#pub #use origin::other::Value #as Other;
"#;
const APP: &str = r#"
#use facade::Exported #as Local;
#use facade::read #as read;
#use facade::write #as write;
#use facade::identity #as identity;
#entrypoint main;
#fn main : () #with IO {
    #let value = identity Local (Local::value 42i32);
    #let n = read value;
    #let n <- write n;
    #let _ <- IO::sys_exit n;
    ()
}
"#;
#[test]
fn dependency_facades_preserve_nominal_identity_generic_types_and_io() {
    for mode in ["kernel-start", "libc-start"] {
        for reverse in [false, true] {
            Workspace::new(mode, reverse).runs(b"origin");
        }
    }
}
#[test]
fn dependency_facades_reject_private_sources_and_missing_original_spelling_then_repair() {
    for mode in ["kernel-start", "libc-start"] {
        for (label, path, invalid, diagnostic) in [
            (
                "private-function",
                "origin/api.fe",
                API.replace("#pub #fn extract", "#fn extract"),
                "private declaration",
            ),
            (
                "private-module",
                "origin/lib.fe",
                "#mod api; #pub #mod other;".into(),
                "private module",
            ),
            (
                "private-constructor",
                "origin/api.fe",
                API.replace("#pub value", "value"),
                "private member",
            ),
            (
                "old-spelling",
                "app/main.fe",
                APP.replace("facade::read", "facade::extract"),
                "unknown name",
            ),
        ] {
            let w = Workspace::new(mode, false);
            let valid = fs::read_to_string(w.0.join(path)).unwrap();
            w.write(path, &invalid);
            w.rejects(label, diagnostic);
            w.write(path, &valid);
            w.runs(b"origin");
        }
    }
}
#[test]
fn imported_types_check_unused_definitions_and_inactive_branches_then_repair() {
    for mode in ["kernel-start", "libc-start"] {
        for (label, bad, good) in [
            (
                "nominal-result",
                "#fn unused : (x:Other) -> Local {x}",
                "#fn unused : (x:Local) -> Local {x}",
            ),
            (
                "generic-argument",
                "#fn unused : i32 {identity i32 1u8}",
                "#fn unused : i32 {identity i32 1i32}",
            ),
            (
                "inactive-nominal-argument",
                "#fn unused : i32 {#if true {0i32} #else {read (Other::value 1i32)}}",
                "#fn unused : i32 {#if true {0i32} #else {read (Local::value 1i32)}}",
            ),
            (
                "inactive-branch-result",
                "#fn unused : i32 {#if true {0i32} #else {1u8}}",
                "#fn unused : i32 {#if true {0i32} #else {1i32}}",
            ),
            (
                "local-annotation",
                "#fn unused : i32 {#let x:Local=Other::value 1i32; read x}",
                "#fn unused : i32 {#let x:Local=Local::value 1i32; read x}",
            ),
        ] {
            let w = Workspace::new(mode, false);
            // APP already imports these names; only Other is additionally needed.
            let extra = "#use facade::Other #as Other;";
            w.write("app/main.fe", &format!("{extra} {bad} {APP}"));
            w.rejects(label, "type mismatch: expected");
            w.write("app/main.fe", &format!("{extra} {good} {APP}"));
            w.runs(b"origin");
        }
    }
}
#[test]
fn imported_io_effects_survive_aliases_and_inactive_source_then_repair() {
    for mode in ["kernel-start", "libc-start"] {
        for (label, bad, good, diagnostic) in [
            (
                "equals",
                "#fn unused : i32 #with IO {#let n=write 1i32; n}",
                "#fn unused : i32 #with IO {#let n <- write 1i32; n}",
                "IO expression must be bound with <-",
            ),
            (
                "pure-tail",
                "#fn unused : i32 {write 1i32}",
                "#fn unused : i32 #with IO {#let n <- write 1i32; n}",
                "IO argument/call in a value function",
            ),
            (
                "pure-arrow",
                "#fn unused : i32 {#let n <- write 1i32; n}",
                "#fn unused : i32 #with IO {#let n <- write 1i32; n}",
                "<- requires IO or PTX",
            ),
            (
                "inactive-equals",
                "#fn unused : i32 #with IO {#if true {0i32} #else {#let n=write 1i32; n}}",
                "#fn unused : i32 #with IO {#if true {0i32} #else {#let n <- write 1i32; n}}",
                "IO expression must be bound with <-",
            ),
            (
                "nested-argument",
                "#fn unused : i32 #with IO {#let n=i32_add (write 1i32) 2i32; n}",
                "#fn unused : i32 #with IO {#let x <- write 1i32; i32_add x 2i32}",
                "IO expression must be bound with <-",
            ),
        ] {
            let w = Workspace::new(mode, false);
            w.write("app/main.fe", &format!("{bad} {APP}"));
            w.rejects(label, diagnostic);
            w.write("app/main.fe", &format!("{good} {APP}"));
            w.runs(b"origin");
        }
    }
}

#[test]
fn private_scope_allows_descendants_but_rejects_parent_and_sibling_then_repair() {
    for mode in ["kernel-start", "libc-start"] {
        for (label, path, declaration) in [
            (
                "parent",
                "origin/lib.fe",
                "#fn unused : i32 {#package::api::hidden}",
            ),
            (
                "sibling",
                "origin/other.fe",
                "#fn unused : i32 {#package::api::hidden}",
            ),
            (
                "inactive-sibling",
                "origin/other.fe",
                "#fn unused : i32 {#if true {0i32} #else {#package::api::hidden}}",
            ),
            (
                "unused-import",
                "origin/other.fe",
                "#use #package::api::hidden #as inaccessible;",
            ),
        ] {
            let w = Workspace::new(mode, false);
            fs::create_dir(w.0.join("origin/api")).unwrap();
            w.write(
                "origin/api/child.fe",
                "#pub #fn read : i32 {i32_add (#package::api::hidden) 2i32}",
            );
            let api = format!("{API} #fn hidden : i32 {{40i32}} #pub #mod child;");
            w.write("origin/api.fe", &api);
            w.write(
                "facade/lib.fe",
                &format!("{FACADE} #pub #use origin::api::child::read #as descendant;"),
            );
            w.write("app/main.fe", "#use facade::descendant; #entrypoint main; #fn main : () #with IO {#let _ <- IO::sys_exit descendant; ()}");
            if label == "parent" {
                // Observe the descendant using the still-private declaration.
                w.runs(b"");
            }
            let original = fs::read_to_string(w.0.join(path)).unwrap();
            w.write(path, &format!("{original} {declaration}"));
            w.rejects(label, "private declaration");
            // The only repair is visibility, not deletion of the offending body.
            w.write(
                "origin/api.fe",
                &api.replace("#fn hidden", "#pub #fn hidden"),
            );
            w.runs(b"");
        }
    }
}

#[test]
fn public_signatures_and_inactive_constructor_paths_cannot_expose_private_representation() {
    for mode in ["kernel-start", "libc-start"] {
        let w = Workspace::new(mode, false);
        w.write("origin/api.fe", &format!("{API} #type Hidden : Type[0] {{hidden:Hidden,}} #pub #fn leak : (x:Hidden)->Hidden {{x}}"));
        w.rejects("unused-public-signature", "private declaration");
        w.write("origin/api.fe", &format!("{API} #pub #type Hidden : Type[0] {{hidden:Hidden,}} #pub #fn leak : (x:Hidden)->Hidden {{x}}"));
        w.runs(b"origin");

        let w = Workspace::new(mode, false);
        // The factory is in the declaring module and may use its private constructor.
        let factory = "#pub #fn make : (n:i32)->Value {Value::value n}";
        w.write(
            "origin/api.fe",
            &format!("{} {factory}", API.replace("#pub value", "value")),
        );
        w.write(
            "facade/lib.fe",
            &format!("{FACADE} #pub #use origin::api::make #as make;"),
        );
        let safe = APP.replace("Local::value 42i32", "facade::make 42i32");
        let inactive = "#fn unused : i32 {#if true {0i32} #else {read (Local::value 1i32)}}";
        w.write("app/main.fe", &format!("{inactive} {safe}"));
        w.rejects("inactive-private-constructor", "private member");
        w.write(
            "app/main.fe",
            &format!(
                "{} {safe}",
                inactive.replace("Local::value 1i32", "facade::make 1i32")
            ),
        );
        w.runs(b"origin");
    }
}

#[test]
fn imported_helpers_keep_cpu_ptx_target_boundaries_before_artifact_publication() {
    for mode in ["kernel-start", "libc-start"] {
        for (label, bad, good, diagnostic) in [
            (
                "host-calls-ptx",
                "#fn unused : i32 {device 1i32}",
                "#fn unused : i32 {i32_add 1i32 1i32}",
                "PTX helper cannot be called on host",
            ),
            (
                "device-calls-cpu",
                "#fn unused : (n:i32)->i32 #with PTX {host n}",
                "#fn unused : (n:i32)->i32 #with PTX {i32_add n 1i32}",
                "CPU helper",
            ),
            (
                "inactive-device-calls-cpu",
                "#fn unused : (n:i32)->i32 #with PTX {#if true {n} #else {host n}}",
                "#fn unused : (n:i32)->i32 #with PTX {#if true {n} #else {i32_add n 1i32}}",
                "CPU helper",
            ),
        ] {
            let w = Workspace::new(mode, false);
            w.write("origin/api.fe", &format!("{API} #pub #fn device : (n:i32)->i32 #with PTX {{i32_add n 1i32}} #pub #fn host : (n:i32)->i32 {{i32_add n 1i32}}"));
            w.write("facade/lib.fe", &format!("{FACADE} #pub #use origin::api::device #as device; #pub #use origin::api::host #as host;"));
            let declarations = "#use facade::device; #use facade::host; #fn kernel : (n:i32)->() #with PTX {#let x=device n; ()} #compile_ptx kernel #to image;";
            w.write("app/main.fe", &format!("{declarations} {bad} {APP}"));
            w.rejects(label, diagnostic);
            w.write("app/main.fe", &format!("{declarations} {good} {APP}"));
            w.runs(b"origin");
            let ptx = fs::read_to_string(w.0.join("app/.neco/kernel.ptx")).unwrap();
            assert!(
                ptx.contains(".target sm_52") && ptx.contains(".entry kernel"),
                "{ptx}"
            );
        }
    }
}

#[test]
fn same_spelled_imports_keep_distinct_effects_and_selected_io_execution() {
    for mode in ["kernel-start", "libc-start"] {
        for reverse in [false, true] {
            for (selected, stdout) in [
                ("true", b"aoriginz".as_slice()),
                ("false", b"az".as_slice()),
            ] {
                let w = Workspace::new(mode, reverse);
                w.write("origin/other.fe", "#pub #type Value : Type[0] {#pub value:i32 -> Value,} #pub #fn emit : (n:i32)->i32 {i32_add n 1i32}");
                w.write(
                    "facade/lib.fe",
                    &format!("{FACADE} #pub #use origin::other::emit #as advance;"),
                );
                w.write(
                    "app/main.fe",
                    &format!(
                        r#"
                    #use facade::advance;
                    #use facade::write;
                    #fn calc : (n:i32)->i32 {{advance n}}
                    #fn bridge : (selected:bool)->i32 #with IO {{
                        #let n <- #if selected {{
                            #let n <- write (calc 40i32);
                            i32_add n 1i32
                        }} #else {{calc 41i32}};
                        n
                    }}
                    #entrypoint main;
                    #fn main : () #with IO {{
                        #let stdout <- IO::stdout;
                        #let _ <- IO::sys_write stdout "a" 1i32;
                        #let n <- bridge {selected};
                        #let _ <- IO::sys_write stdout "z" 1i32;
                        #let _ <- IO::sys_exit n;
                        ()
                    }}
                "#
                    ),
                );
                w.runs(stdout);
            }
        }
    }
}

#[test]
fn builtin_never_dependency_aliases_generic_contracts_and_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        let w = Workspace::new(mode, false);
        w.write(
            "origin/api.fe",
            r#"
            #use std_core::primitive::never::never;
            #pub #type_alias Bottom = never;
            #pub #fn stop : (T:Type[0]) -> (u:()) -> T #with IO {
                #let stdout <- IO::stdout;
                #let _ <- IO::sys_write stdout "b" 1i32;
                #let _ <- IO::sys_exit 42i32;
                ()
            }
            #pub #fn identity : (T:Type[0])->(x:T)->T { x }
        "#,
        );
        w.write(
            "facade/lib.fe",
            r#"
            #pub #use origin::api::Bottom #as End;
            #pub #use origin::api::stop #as finish;
            #pub #use origin::api::identity #as identity;
        "#,
        );
        w.write(
            "app/main.fe",
            r#"
            #use facade::End #as Bottom;
            #use facade::finish #as finish;
            #use facade::identity #as identity;
            #entrypoint main;
            #fn main : () #with IO {
                #let stdout <- IO::stdout;
                #let _ <- IO::sys_write stdout "a" 1i32;
                #let _ : Bottom <- identity Bottom (finish Bottom ());
                #let _ <- IO::sys_write stdout "c" 1i32;
                ()
            }
        "#,
        );
        w.runs(b"ab");
    }
}

#[test]
fn builtin_never_metadata_argument_and_capture_aliases_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        let w = Workspace::new(mode, false);
        w.write(
            "origin/api.fe",
            r#"
            #use std_core::primitive::never::never;
            #pub #type_alias Bottom = never;
            #pub #struct Carrier : Type[0] { #pub ty : Type[0], #pub code : i32, }
            #fn identity : (T:Type[0]) -> (x:T) -> T { x }
            #fn meta : (T:Type[0]) -> Type[0] { T }
            #use origin::api::info;
            #fn info : Carrier { Carrier { ty = meta i32, code = 42i32 } }
            #pub #fn argument : (R:Type[0]) -> (c:Carrier) -> R #with IO {
                #let T : Type[0] = c.ty;
                #let stdout <- IO::stdout;
                #let _ <- IO::sys_write stdout "b" 1i32;
                #let _ <- IO::sys_exit c.code;
                ()
            }
            #pub #fn capture : (u:()) -> Bottom #with IO {
                #let T : Type[0] = info.ty;
                #let stdout <- IO::stdout;
                #let _ <- IO::sys_write stdout "b" 1i32;
                #let _ <- IO::sys_exit info.code;
                ()
            }
        "#,
        );
        w.write(
            "facade/lib.fe",
            r#"
            #pub #use origin::api::Bottom #as End;
            #pub #use origin::api::Carrier #as Packet;
            #pub #use origin::api::argument #as finish;
            #pub #use origin::api::capture #as captured;
        "#,
        );
        for terminal in [
            "finish Bottom (Packet { ty = Bottom, code = 42i32 })",
            "captured ()",
        ] {
            let imports = r#"
                #use facade::End #as Bottom;
                #use facade::Packet #as Packet;
                #use facade::finish #as finish;
                #use facade::captured #as captured;
            "#;
            w.write(
                "app/main.fe",
                &format!(
                    r#"
                {imports}
                #entrypoint main;
                #fn main : () #with IO {{
                    #let stdout <- IO::stdout;
                    #let _ <- IO::sys_write stdout "a" 1i32;
                    #let _ <- {terminal};
                    #let _ <- IO::sys_write stdout "c" 1i32;
                    ()
                }}
            "#
                ),
            );
            w.runs(b"ab");
            w.write(
                "app/main.fe",
                &format!(
                    r#"
                {imports}
                #fn unused : (u:()) -> i32 {{ {terminal} }}
                #entrypoint main; #fn main : () {{ () }}
            "#
                ),
            );
            w.rejects("metadata never keeps IO effect in unused function", "IO");
        }
        let valid_api = fs::read_to_string(w.0.join("origin/api.fe")).unwrap();
        w.write(
            "origin/api.fe",
            &valid_api.replace(
                "#let T : Type[0] = info.ty;",
                "#let n = identity info.ty info.code;",
            ),
        );
        w.write(
            "app/main.fe",
            r#"
            #use facade::captured #as captured;
            #entrypoint main;
            #fn main : () #with IO { #let _ <- captured (); () }
        "#,
        );
        w.rejects(
            "captured Type field still needs static evidence",
            "initialized Copy binding",
        );
        w.write("origin/api.fe", &valid_api);
        w.runs(b"b");
    }
}
