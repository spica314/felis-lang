#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{fs, os::unix::fs::symlink, process::Command};

fn package(mode: &str) -> (std::path::PathBuf, std::path::PathBuf, String) {
    let temp = runtime_temp_dir("generic-rc");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(package.join("neco-package.json"), format!(r#"{{"name":"generic-rc","native-link-mode":"{mode}","felis-bin-entrypoints":["src/main.fe"]}}"#)).unwrap();
    let source =
        fs::read_to_string(repo_root().join("tests/testcases/generic-rc/src/main.fe")).unwrap();
    fs::write(package.join("src/main.fe"), &source).unwrap();
    (temp, package, source)
}

fn field(report: &str, name: &str) -> usize {
    report
        .split_once(&format!("\"{name}\": "))
        .unwrap()
        .1
        .split([',', '}'])
        .next()
        .unwrap()
        .trim()
        .parse()
        .unwrap()
}

#[test]
fn generic_rc_api_cli_startups_and_resource_counts() {
    for mode in ["kernel-start", "libc-start"] {
        let (temp, package, _) = package(mode);
        let api = compile_fixture(&package, "generic-rc");
        let cli = temp.join("cli/main");
        assert_eq!(
            neco_rs::run_cli(vec![
                "neco-rs".into(),
                "build".into(),
                package.display().to_string(),
                "--output".into(),
                cli.display().to_string()
            ])
            .unwrap(),
            0
        );
        assert_eq!(fs::read(&api).unwrap(), fs::read(&cli).unwrap());
        for binary in [&api, &cli] {
            let output = spawn_runtime_command(
                Command::new(binary)
                    .stdout(std::process::Stdio::piped())
                    .stderr(std::process::Stdio::piped()),
                "run generic Rc fixture",
            )
            .wait_with_output()
            .unwrap();
            assert_eq!(output.status.code(), Some(37), "{output:?}");
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
        }
        let tracers = repo_root().join("tests/testcases/owned-memory");
        let output = Command::new("python3")
            .arg(tracers.join("trace.py"))
            .arg(&api)
            .args(["0", "0", "--program-only", "--allocation-sites"])
            .output()
            .unwrap();
        assert!(output.status.success(), "{output:?}");
        let report = String::from_utf8(output.stdout).unwrap();
        eprintln!("generic RC {mode}: {report}");
        assert_eq!(field(&report, "exit"), 37);
        assert_eq!(field(&report, "live"), 0);
        assert_eq!(field(&report, "allocations"), field(&report, "frees"));
        // The selected fixture has scalar Rc bodies (32) and Rc List bodies
        // (32); callback code pointers distinguish them from ADT boxes.
        let counts = Command::new("python3")
            .arg(tracers.join("trace-rc-counts.py"))
            .arg(&api)
            .args(["32", "--program-only"])
            .output()
            .unwrap();
        assert!(counts.status.success(), "{counts:?}");
        let counts = String::from_utf8(counts.stdout).unwrap();
        eprintln!("generic RC counts {mode}: {counts}");
        assert_eq!(field(&counts, "initializes"), 5);
        assert_eq!(field(&counts, "retains"), 9);
        assert_eq!(field(&counts, "releases"), 14);
        for site in String::from_utf8(output.stderr).unwrap().lines() {
            let values = site
                .strip_prefix("allocation-site ")
                .unwrap()
                .split_whitespace()
                .collect::<Vec<_>>();
            let failure = Command::new("python3")
                .arg(tracers.join("trace.py"))
                .arg(&api)
                .args([values[0], values[1], "--program-only"])
                .output()
                .unwrap();
            assert!(failure.status.success(), "{failure:?}");
            let report = String::from_utf8(failure.stdout).unwrap();
            assert_eq!(field(&report, "exit"), 101);
        }
        cleanup_fixture_binary(&api);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn generic_rc_rejects_missing_forged_and_mutable_constraints_and_owner_reuse() {
    let (temp, package, source) = package("kernel-start");
    let helper = source.split("#type List").next().unwrap();
    for (name, body, expected) in [
        (
            "missing",
            "#fn bad : (t:Type[0])->(x:Rc t)->() {rc_release t x}",
            "RC payload type parameter requires RcPayload constraint",
        ),
        (
            "shadowed-nominal-parameter",
            "#struct Payload : Type[0] {n:i32,} #fn bad : (Payload:Type[0])->(x:Rc Payload)->() {rc_release Payload x}",
            "RC payload type parameter requires RcPayload constraint",
        ),
        (
            "missing-read-copy",
            "#fn bad : (t:Type[0])->(x:Rc t)->(Rc t,t) #requires RcPayload t {rc_read t x}",
            "rc_read requires a copyable payload",
        ),
        (
            "recursive-by-value-payload",
            "#struct Bad : Type[0] {child:Bad,} #fn unused : (x:i32)->i32 #requires RcPayload Bad {x}",
            "unsatisfied concrete trait constraint",
        ),
        (
            "mutable-instantiation",
            "#use std_core::primitive::array::ArrayVL; #use std_core::primitive::array::arrayvl_new; #use std_core::primitive::array::array_free; #fn constrained : (t:Type[0])->(x:t)->t #requires RcPayload t {x} #fn bad : () {#let a=constrained (ArrayVL i32) (arrayvl_new i32 0i32); array_free a; ()}",
            "unsatisfied trait constraint",
        ),
        (
            "fake-marker",
            "#trait Fake : (t:Type[0])->Type[0] {} #fn bad : (t:Type[0])->(x:Rc t)->() #requires Fake t {rc_release t x}",
            "RC payload type parameter requires RcPayload constraint",
        ),
        (
            "mutable-generic-premise",
            "#use std_core::primitive::array::ArrayVL; #fn bad : (t:Type[0])->(x:i32)->i32 #requires RcPayload (ArrayVL t) {x}",
            "RcPayload constraint contains mutable",
        ),
        ("forge", "#impl RcPayload i32 {}", "compiler-owned"),
        (
            "mutable",
            "#use std_core::primitive::array::ArrayVL; #fn bad : (x:Rc (ArrayVL i32))->() {release (ArrayVL i32) x}",
            "mutable storage",
        ),
        (
            "mutable-premise",
            "#use std_core::primitive::array::ArrayVL; #fn bad : (x:i32)->i32 #requires RcPayload (ArrayVL i32) {x}",
            "unsatisfied concrete trait constraint",
        ),
        (
            "lost",
            "#fn bad : (t:Type[0])->(x:Rc t)->() #requires RcPayload t {()}",
            "unconsumed",
        ),
        (
            "twice",
            "#fn bad : (t:Type[0])->(x:Rc t)->() #requires RcPayload t {release t x;release t x;()}",
            "moved",
        ),
        (
            "propagate",
            "#fn bad : (t:Type[0])->(x:t)->t { #let unused = 0i32; constrained t x } #fn constrained : (t:Type[0])->(x:t)->t #requires RcPayload t {x}",
            "unconstrained",
        ),
    ] {
        fs::write(
            package.join("src/main.fe"),
            format!("{helper}\n{body}\n#entrypoint main; #fn main : () {{()}}\n"),
        )
        .unwrap();
        let error = compile_fixture_error(&package, name);
        assert!(error.contains(expected), "{name}: {error}");
    }
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn generic_rc_preserves_actual_payload_callbacks_and_metadata() {
    for mode in ["kernel-start", "libc-start"] {
        for name in [
            "rc-array-owner-graph-counts",
            "rc-array-owner-graph-layouts",
            "rc-array-owner-graph-metadata",
        ] {
            let (temp, package, _) = package(mode);
            // Keep each original package's self-import identities.
            fs::write(package.join("neco-package.json"),format!(r#"{{"name":"{name}","native-link-mode":"{mode}","felis-bin-entrypoints":["src/main.fe"]}}"#)).unwrap();
            let original = fs::read_to_string(
                repo_root().join(format!("tests/testcases/{name}/src/{name}.fe")),
            )
            .unwrap();
            let mut source = String::from(
                "#use std_core::primitive::rc::RcPayload;\n#use std_core::primitive::rc::rc_read_shared;\n#fn generic_shared : (t:Type[0])->(x:Rc t)->(Rc t,t) #requires RcPayload t {rc_read_shared t x}\n#fn generic_release : (t:Type[0])->(x:Rc t)->() #requires RcPayload t {rc_release t x}\n#fn generic_share : (t:Type[0])->(x:Rc t)->(Rc t,Rc t) #requires RcPayload t {rc_share t x}\n",
            );
            let mut replaced = 0;
            for line in original.lines() {
                if let Some(tail) = line.strip_prefix("#bind_builtin \"rc_read:") {
                    let (ty, tail) = tail.split_once("\" #as ").unwrap();
                    let alias = tail.trim_end_matches(';');
                    source.push_str(&format!(
                        "#fn {alias} : (x:Rc {ty})->(Rc {ty},{ty}) {{generic_shared {ty} x}}\n"
                    ));
                    replaced += 1;
                } else {
                    let rewritten = line
                        .replace("rc_release ", "generic_release ")
                        .replace("rc_share ", "generic_share ");
                    replaced += usize::from(rewritten != line);
                    source.push_str(&rewritten);
                    source.push('\n');
                }
            }
            assert!(replaced > 0);
            fs::write(package.join("src/main.fe"), source).unwrap();
            let binary = compile_fixture(&package, name);
            let output = Command::new("python3")
                .arg(repo_root().join("tests/testcases/owned-memory/trace.py"))
                .arg(&binary)
                .args(["0", "0", "--program-only"])
                .output()
                .unwrap();
            assert!(output.status.success(), "{name} {mode}: {output:?}");
            let report = String::from_utf8(output.stdout).unwrap();
            assert_eq!(field(&report, "exit"), 0);
            assert_eq!(field(&report, "live"), 0);
            assert_eq!(field(&report, "allocations"), field(&report, "frees"));
            cleanup_fixture_binary(&binary);
            fs::remove_dir_all(temp).unwrap();
        }
    }
}

#[test]
fn generic_rc_nested_payloads_and_phantom_arguments_follow_stored_fields() {
    let (temp, package, source) = package("kernel-start");
    let helpers = source.split("#type List").next().unwrap();
    let body = r#"
#use std_core::primitive::array::ArrayVL;
#struct Recursive : Type[0] {value:i32,next:Rc Recursive,}
#fn checked_recursive : (x:i32)->i32 #requires RcPayload Recursive {x}
#struct Payload : Type[0] {n:i32,}
#fn shadowed : (Payload:Type[0])->(x:Rc Payload)->(Rc Payload,Payload) #requires RcPayload Payload {rc_read_shared Payload x}
#type Phantom : Type[0] -> Type[0] { tag : (t:Type[0]) -> i32 -> Phantom t, }
#type Wrapper : Type[0] -> Type[0] { wrap : (t:Type[0]) -> Rc t -> Wrapper t, }
#fn unwrap : (t:Type[0])->(x:Rc (Wrapper t))->Rc t #requires RcPayload t {
    #let (x,w)=shared (Wrapper t) x; release (Wrapper t) x;
    #match w {Wrapper::wrap _ child => child,}
}
#fn tuple_read : (t:Type[0])->(x:Rc (t,i32))->(Rc (t,i32),(t,i32)) #requires RcPayload t #requires Copy t {read (t,i32) x}
#entrypoint main;
#fn main : () #with IO {
    #let p=rc_new Payload (Payload {n=37i32});
    #let (p,v)=shadowed Payload p; release Payload p;
    #let _=v.n;
    #let x=rc_new (Wrapper i32) (Wrapper::wrap i32 (rc_new i32 37i32));
    #let child=unwrap i32 x; #let (child,n)=read i32 child; release i32 child;
    // An unused parameter is not a stored ArrayVL owner.
    #let p=rc_new (Phantom (ArrayVL i32)) (Phantom::tag (ArrayVL i32) n);
    #let (p,v)=shared (Phantom (ArrayVL i32)) p; release (Phantom (ArrayVL i32)) p;
    #let n=#match v {Phantom::tag _ n=>n,};
    #let pair=rc_new (i32,i32) (n,0i32);
    #let (pair,(n,z))=tuple_read i32 pair; release (i32,i32) pair;
    #let _ <- IO::sys_exit (i32_add n z); ()
}
"#;
    fs::write(package.join("src/main.fe"), format!("{helpers}\n{body}")).unwrap();
    let (binary, child) = compile_and_spawn_fixture(&package, "nested-generic-rc", |command| {
        command
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped());
    });
    let output = child.wait_with_output().unwrap();
    assert_eq!(output.status.code(), Some(37), "{output:?}");
    assert!(output.stdout.is_empty() && output.stderr.is_empty());
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}
