#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use neco_rs::{compile_path_to_elf, run_cli};
use std::{
    fs,
    path::PathBuf,
    process::Command,
    sync::atomic::{AtomicUsize, Ordering},
};
struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let path = std::env::temp_dir().join(format!(
            "felis-descriptor-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
const IMPORTS: &str = "#use std_core::io::IO; #use std_core::io::FileDescriptor; #use std_core::io::StandardDescriptor; #use std_core::io::file_descriptor_code; #use std_core::result::Result;";
const SOCKET: &str = r#"
#let opened <- IO::socket_tcp4 ();
#let status <- #match opened {
    Result::err _ _ code => 1i32,
    Result::ok _ _ fd => {
        #let (fd, code) = file_descriptor_code fd;
        #let closed <- IO::sys_close fd;
        #match closed { Result::ok _ _ _ => #if std_core::primitive::i32::i32_gte code 0i32 {37i32} #else {2i32}, Result::err _ _ error => 3i32, }
    },
};
#let _ <- IO::sys_exit status;
"#;
fn check(declarations: &str, body: &str, resources: bool, accepted: bool) {
    check_mode(declarations, body, resources, accepted, false);
}
fn check_mode(declarations: &str, body: &str, resources: bool, accepted: bool, close_error: bool) {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap();
    for native in [false, true] {
        let temp = Temp::new();
        let package = temp.0.join("package");
        fs::create_dir(&package).unwrap();
        std::os::unix::fs::symlink(root.join("std"), temp.0.join("std")).unwrap();
        fs::write(
            package.join("neco-package.json"),
            format!(
                r#"{{"name":"descriptors","felis-bin-entrypoints":["main.fe"]{}}}"#,
                if native {
                    r#", "native-link-mode":"libc-start""#
                } else {
                    ""
                }
            ),
        )
        .unwrap();
        fs::write(
            package.join("main.fe"),
            format!(
                "{IMPORTS} {declarations} #entrypoint main; #fn main : () #with IO {{ {body} () }}"
            ),
        )
        .unwrap();
        let api = temp.0.join("api");
        let cli = temp.0.join("cli");
        let result = compile_path_to_elf(&package, &api);
        let cli_result = run_cli([
            "neco-rs".to_owned(),
            "build".into(),
            package.display().to_string(),
            "--output".into(),
            cli.display().to_string(),
        ]);
        if !accepted {
            assert!(result.is_err(), "accepted {declarations} {body}");
            assert!(cli_result.is_err());
            assert!(!api.exists() && !cli.exists());
            continue;
        }
        result.unwrap();
        cli_result.unwrap();
        assert_eq!(fs::read(&api).unwrap(), fs::read(&cli).unwrap());
        for binary in [&api, &cli] {
            if close_error {
                let output = Command::new("python3")
                    .arg(root.join("tests/owned-descriptors/trace-close.py"))
                    .arg(binary)
                    .arg("--error")
                    .output()
                    .unwrap();
                assert!(output.status.success(), "{output:?}");
            } else {
                let output = Command::new(binary).output().unwrap();
                assert_eq!(output.status.code(), Some(37), "{output:?}");
                assert!(output.stdout.is_empty() && output.stderr.is_empty());
            }
        }
        if resources {
            for (site, expected) in [(0, "\"exit\": 37"), (1, "\"exit\": 101")] {
                let output = Command::new("python3")
                    .arg(root.join("tests/testcases/owned-memory/trace.py"))
                    .arg(&api)
                    .args([site.to_string(), "0".into(), "--program-only".into()])
                    .output()
                    .unwrap();
                assert!(output.status.success(), "{output:?}");
                let record = String::from_utf8(output.stdout).unwrap();
                assert!(
                    record.contains(expected) && record.contains("\"live\": 0"),
                    "{record}"
                );
                if site == 0 {
                    assert!(
                        record.contains("\"allocations\": 1") && record.contains("\"frees\": 1"),
                        "{record}"
                    );
                } else {
                    assert!(
                        record.contains("\"attempts\": 1") && record.contains("\"allocations\": 0"),
                        "{record}"
                    );
                }
            }
            let output = Command::new("python3")
                .arg(root.join("tests/owned-descriptors/trace-close.py"))
                .arg(&api)
                .output()
                .unwrap();
            assert!(output.status.success(), "{output:?}");
        }
    }
}
#[test]
fn owned_descriptor_public_api_cli_and_outcome_shell_resources() {
    check("", SOCKET, true, true);
}
#[test]
fn owned_descriptor_open_failure_has_no_owner() {
    check(
        "",
        r#"
    #let text=std_core::string::string_from_static "/no/such/felis-owned-descriptor";
    #let path=std_core::path::pathbuf_new 0i32;
    #let (path,text)=std_core::path::pathbuf_push path text;
    std_core::string::string_free text;
    #let (path,opened) <- IO::sys_open path 0i32 0i32;
    std_core::path::pathbuf_free path;
    #let code <- #match opened {Result::err _ _ error => #if std_core::primitive::i32::i32_eq error -2i32 {37i32} #else {1i32}, Result::ok _ _ fd => {#let _ <- IO::sys_close fd; 2i32},};
    #let _ <- IO::sys_exit code;
    "#,
        false,
        true,
    );
}
// Let libtest schedule each independent rejection. Keep its thread limit in
// control; do not add an inner pool or cache compilation/validation results.
macro_rules! reject_descriptor {
    ($name:ident, $declaration:literal) => {
        #[test]
        fn $name() {
            check($declaration, "", false, false);
        }
    };
}
reject_descriptor!(
    owned_descriptor_rejects_copy,
    "#fn bad:(fd:FileDescriptor)->(FileDescriptor,FileDescriptor){(fd,fd)}"
);
reject_descriptor!(
    owned_descriptor_rejects_drop,
    "#fn bad:(fd:FileDescriptor)->(){()}"
);
reject_descriptor!(
    owned_descriptor_rejects_numeric_forgery,
    "#fn bad:(n:i32)->FileDescriptor{n}"
);
reject_descriptor!(
    owned_descriptor_rejects_standard_from_owned,
    "#fn bad:(fd:FileDescriptor)->StandardDescriptor{fd}"
);
reject_descriptor!(
    owned_descriptor_rejects_owned_from_standard,
    "#fn bad:(fd:StandardDescriptor)->FileDescriptor{fd}"
);
reject_descriptor!(
    owned_descriptor_rejects_discarded_owner_return,
    "#fn bad:(fd:FileDescriptor)->i32{#let (_,code)=file_descriptor_code fd; code}"
);
reject_descriptor!(
    owned_descriptor_rejects_double_close,
    "#fn bad:(fd:FileDescriptor)->() #with IO{#let _ <- IO::sys_close fd; #let _ <- IO::sys_close fd; ()}"
);
reject_descriptor!(
    owned_descriptor_rejects_stale_code,
    "#fn bad:(fd:FileDescriptor)->i32 #with IO{#let _ <- IO::sys_close fd; #let (_,code)=file_descriptor_code fd; code}"
);
reject_descriptor!(
    owned_descriptor_rejects_owner_after_close_result,
    "#fn bad:(fd:FileDescriptor)->FileDescriptor #with IO{#let closed <- IO::sys_close fd; #match closed{Result::ok _ _ _ => fd,Result::err _ _ e => fd,}}"
);
reject_descriptor!(
    owned_descriptor_rejects_close_standard,
    "#fn bad:(fd:StandardDescriptor)->() #with IO{#let _ <- IO::sys_close fd; ()}"
);
reject_descriptor!(
    owned_descriptor_rejects_send_standard,
    "#fn bad:(fd:StandardDescriptor)->() #with IO{#let _ <- IO::sys_send fd \"x\" 1i32; ()}"
);
reject_descriptor!(
    owned_descriptor_rejects_rc_payload,
    "#fn bad:(fd:FileDescriptor)->Rc FileDescriptor{rc_new FileDescriptor fd}"
);
reject_descriptor!(
    owned_descriptor_rejects_leak_box_payload,
    "#fn bad:(fd:FileDescriptor)->LeakBox FileDescriptor{leak_box_new FileDescriptor fd}"
);
reject_descriptor!(
    owned_descriptor_rejects_aggregate_copy,
    "#struct Box:Type[0]{fd:FileDescriptor,} #fn bad:(x:Box)->(Box,Box){(x,x)}"
);
reject_descriptor!(
    owned_descriptor_rejects_owned_ptx_effect,
    "#fn bad:(fd:FileDescriptor)->FileDescriptor #with PTX{fd}"
);
reject_descriptor!(
    owned_descriptor_rejects_owned_ptx_compile,
    "#fn bad:(fd:FileDescriptor)->FileDescriptor #with PTX{fd} #compile_ptx bad #to ptx;"
);
reject_descriptor!(
    owned_descriptor_rejects_standard_ptx_effect,
    "#fn bad:(fd:StandardDescriptor)->StandardDescriptor #with PTX{fd}"
);
reject_descriptor!(
    owned_descriptor_rejects_standard_ptx_compile,
    "#fn bad:(fd:StandardDescriptor)->StandardDescriptor #with PTX{fd} #compile_ptx bad #to ptx;"
);

#[test]
fn owned_descriptor_close_error_reports_errno_without_reissuing_owner() {
    let source=SOCKET.replace("{37i32}","{38i32}").replace("Result::err _ _ error => 3i32", "Result::err _ _ error => #if std_core::primitive::i32::i32_eq error -5i32 {37i32} #else {3i32}");
    check_mode("", &source, false, true, true);
}
