#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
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
        let p = std::env::temp_dir().join(format!(
            "felis-erasure-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&p).unwrap();
        std::os::unix::fs::symlink(root().join("std"), p.join("std")).unwrap();
        Self(p)
    }
    fn package(&self, mode: &str, source: &str) -> PathBuf {
        let p = self.0.join("package");
        fs::create_dir_all(p.join("src")).unwrap();
        fs::write(p.join("neco-package.json"), format!(r#"{{"name":"erasure","native-link-mode":"{mode}","felis-bin-entrypoints":["src/main.fe"]}}"#)).unwrap();
        fs::write(p.join("src/main.fe"), source).unwrap();
        p
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
fn root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap()
}
fn source() -> String {
    fs::read_to_string(root().join("tests/testcases/verified-runtime/src/main.fe")).unwrap()
}
const WITNESS: &str = "#let _ : Eq Bit (flip (flip Bit::zero)) Bit::zero = flip_twice Bit::zero;";
fn declarations() -> String {
    source().split("#entrypoint").next().unwrap().into()
}
fn with_body(body: &str) -> String {
    format!(
        "{} #entrypoint main; #fn main : () #with IO {{ {body} () }}",
        declarations()
    )
}
fn strip(source: &str) -> String {
    source
        .lines()
        .filter(|line| !line.trim_start().starts_with("#let _ : Eq "))
        .collect::<Vec<_>>()
        .join("\n")
        + "\n"
}
fn compile(package: &std::path::Path, output: &std::path::Path) {
    neco_rs::compile_path_to_elf(package, output).unwrap();
    let cli = output.with_extension("cli");
    let result = Command::new(env!("CARGO_BIN_EXE_neco-rs"))
        .arg("build")
        .arg(package)
        .arg("--output")
        .arg(&cli)
        .output()
        .unwrap();
    assert!(result.status.success(), "{result:?}");
    assert_eq!(fs::read(output).unwrap(), fs::read(&cli).unwrap());
    for binary in [output, &cli] {
        let result = Command::new(binary).output().unwrap();
        assert_eq!(result.status.code(), Some(37), "{result:?}");
        assert!(result.stdout.is_empty() && result.stderr.is_empty());
    }
}
#[test]
fn same_checked_finite_body_executes_and_closed_proofs_erase() {
    for mode in ["kernel-start", "libc-start"] {
        let t = Temp::new();
        let source = source();
        let package = t.package(mode, &source);
        assert_eq!(
            neco_rs::proofs::check_proofs(&package)
                .unwrap()
                .target_theorems(),
            ["erasure::flip_twice"]
        );
        let binary = t.0.join("with-proofs");
        compile(&package, &binary);
        fs::write(package.join("src/main.fe"), strip(&source)).unwrap();
        let plain = t.0.join("without-proofs");
        compile(&package, &plain);
        assert_eq!(fs::read(binary).unwrap(), fs::read(plain).unwrap());
        // Changing the executed declaration invalidates the variable theorem.
        fs::write(
            package.join("src/main.fe"),
            source.replace(
                "Bit::zero => Bit::one, Bit::one => Bit::zero",
                "Bit::zero => Bit::zero, Bit::one => Bit::zero",
            ),
        )
        .unwrap();
        assert!(neco_rs::compile_path_to_elf(&package, &t.0.join("invalid")).is_err());
        assert!(!t.0.join("invalid").exists());
    }
}
#[test]
fn erased_witnesses_preserve_nested_runtime_control() {
    for mode in ["kernel-start", "libc-start"] {
        let t = Temp::new();
        let body = format!(
            "#let n = #loop {{ {WITNESS} #break 37i32; }}; #let _ <- std_core::io::IO::sys_exit n;"
        );
        let package = t.package(mode, &with_body(&body));
        compile(&package, &t.0.join("loop"));
        let body =
            format!("#let n = {{ {WITNESS} 37i32 }}; #let _ <- std_core::io::IO::sys_exit n;");
        fs::write(package.join("src/main.fe"), with_body(&body)).unwrap();
        compile(&package, &t.0.join("block"));
    }
}
#[test]
fn invalid_or_runtime_dependent_witnesses_never_publish() {
    let cases = [
        "#let _ : Eq Bit Bit::zero Bit::one = Eq::refl Bit Bit::zero;",
        "#let _ : Eq Bit Bit::zero Bit::zero = missing;",
        "#let _ : Eq Bit Bit::zero Bit::zero <- Eq::refl Bit Bit::zero;",
        "#let _ : Eq Bit Bit::zero Bit::zero = { #let _ <- std_core::io::IO::sys_exit 9i32; Eq::refl Bit Bit::zero };",
        "#let _ : Eq Bit Bit::zero Bit::zero = #loop { #break (Eq::refl Bit Bit::zero); };",
        "#let x = Bit::zero; #let _ : Eq Bit x x = Eq::refl Bit x;",
        "#let flip_twice = 0i32; #let _ : Eq Bit Bit::zero Bit::zero = flip_twice Bit::zero;",
        "#let witness : Eq Bit Bit::zero Bit::zero = Eq::refl Bit Bit::zero; #let runtime = witness;",
        "#let _ = #if std_core::primitive::i32::i32_eq 0i32 1i32 { #let _ : Eq Bit Bit::zero Bit::one = Eq::refl Bit Bit::zero; () } #else { () };",
    ];
    for mode in ["kernel-start", "libc-start"] {
        for (index, body) in cases.iter().enumerate() {
            let t = Temp::new();
            let package = t.package(mode, &with_body(body));
            let output = t.0.join("rejected");
            let result = neco_rs::compile_path_to_elf(&package, &output);
            assert!(result.is_err(), "{mode} case {index}: {body}");
            let cli = Command::new(env!("CARGO_BIN_EXE_neco-rs"))
                .arg("build")
                .arg(&package)
                .arg("--output")
                .arg(&output)
                .output()
                .unwrap();
            assert!(!cli.status.success(), "{mode} case {index}: {cli:?}");
            assert!(!output.exists());
        }
    }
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
fn closed_proof_mentions_preserve_actual_rc_and_allocation_failures() {
    let rc = format!(
        r#"
#let x = std_core::primitive::rc::rc_new i32 37i32;
{WITNESS}
#let (x,y) = std_core::primitive::rc::rc_share i32 x;
{WITNESS}
#let (x,n) = std_core::primitive::rc::rc_read i32 x;
std_core::primitive::rc::rc_release i32 x;
std_core::primitive::rc::rc_release i32 y;
#let _ <- std_core::io::IO::sys_exit n;
"#
    );
    for mode in ["kernel-start", "libc-start"] {
        let t = Temp::new();
        let source = with_body(&rc);
        let package = t.package(mode, &source);
        let binary = t.0.join("rc");
        compile(&package, &binary);
        fs::write(package.join("src/main.fe"), strip(&source)).unwrap();
        let plain = t.0.join("plain-rc");
        compile(&package, &plain);
        assert_eq!(fs::read(&binary).unwrap(), fs::read(plain).unwrap());
        let tracer = root().join("tests/testcases/owned-memory");
        let normal = Command::new("python3")
            .arg(tracer.join("trace.py"))
            .arg(&binary)
            .args(["0", "0", "--program-only", "--allocation-sites"])
            .output()
            .unwrap();
        assert!(normal.status.success(), "{normal:?}");
        let report = String::from_utf8(normal.stdout).unwrap();
        assert_eq!(
            (
                field(&report, "exit"),
                field(&report, "allocations"),
                field(&report, "frees"),
                field(&report, "live")
            ),
            (37, 1, 1, 0),
            "{report}"
        );
        let sites = String::from_utf8(normal.stderr).unwrap();
        assert_eq!(sites.lines().count(), 1, "{sites}");
        let counts = Command::new("python3")
            .arg(tracer.join("trace-rc-counts.py"))
            .arg(&binary)
            .args(["32", "--program-only"])
            .output()
            .unwrap();
        assert!(counts.status.success(), "{counts:?}");
        let counts = String::from_utf8(counts.stdout).unwrap();
        assert_eq!(
            (
                field(&counts, "initializes"),
                field(&counts, "retains"),
                field(&counts, "releases")
            ),
            (1, 1, 2),
            "{counts}"
        );
        let oom = Command::new("python3")
            .arg(tracer.join("trace.py"))
            .arg(&binary)
            .args(["1", "0", "--program-only"])
            .output()
            .unwrap();
        assert!(oom.status.success(), "{oom:?}");
        let oom = String::from_utf8(oom.stdout).unwrap();
        assert_eq!(
            (
                field(&oom, "exit"),
                field(&oom, "attempts"),
                field(&oom, "allocations"),
                field(&oom, "live")
            ),
            (101, 1, 0, 0),
            "{oom}"
        );
    }
}

#[test]
fn named_closed_proofs_duplicate_only_in_logic_and_runtime_shadowing_is_lexical() {
    for mode in ["kernel-start", "libc-start"] {
        for body in [
            "#let (_) : Eq Bit Bit::zero Bit::zero = Eq::refl Bit Bit::zero; #let _ <- std_core::io::IO::sys_exit 37i32;",
            "#let p : Eq Bit Bit::zero Bit::zero = Eq::refl Bit Bit::zero; #let q : Eq Bit Bit::zero Bit::zero = p; #let _ : Eq Bit Bit::zero Bit::zero = q; #let p = 37i32; #let _ <- std_core::io::IO::sys_exit p;",
            "#let p : Eq Bit Bit::zero Bit::zero = Eq::refl Bit Bit::zero; #let n = { #let p = 37i32; p }; #let _ : Eq Bit Bit::zero Bit::zero = p; #let _ <- std_core::io::IO::sys_exit n;",
        ] {
            let t = Temp::new();
            let package = t.package(mode, &with_body(body));
            compile(&package, &t.0.join("named"));
        }
        // A local erased name must not fall back to a global runtime function.
        let t = Temp::new();
        let source = with_body(
            "#let p : Eq Bit Bit::zero Bit::zero = Eq::refl Bit Bit::zero; #let n = p; #let _ <- std_core::io::IO::sys_exit n;",
        ) + " #fn p : i32 {37i32}";
        let package = t.package(mode, &source);
        let error = neco_rs::compile_path_to_elf(&package, &t.0.join("bad"))
            .unwrap_err()
            .to_string();
        assert!(error.contains("cannot affect runtime"), "{error}");
        assert!(!t.0.join("bad").exists());
    }
}

#[test]
fn erasure_does_not_duplicate_or_drop_runtime_owners() {
    for tail in [
        "std_core::primitive::rc::rc_release i32 x; std_core::primitive::rc::rc_release i32 x;",
        "() ;",
    ] {
        let t = Temp::new();
        let package = t.package(
            "kernel-start",
            &with_body(&format!(
                "#let x = std_core::primitive::rc::rc_new i32 37i32; {WITNESS} {tail}"
            )),
        );
        let error = neco_rs::compile_path_to_elf(&package, &t.0.join("bad"))
            .unwrap_err()
            .to_string();
        assert!(error.contains("ownership"), "{error}");
        assert!(!t.0.join("bad").exists());
    }
}
#[test]
fn unused_functions_and_module_witnesses_are_checked_before_publication() {
    let t = Temp::new();
    let package = t.package("kernel-start", &format!("#mod other; {}", source()));
    fs::write(package.join("src/other.fe"), "#use #package::Eq; #use #package::Bit; #use #package::flip_twice; #fn unused : () { #let _ : Eq Bit Bit::zero Bit::zero = flip_twice Bit::zero; () }").unwrap();
    compile(&package, &t.0.join("module"));
    fs::write(package.join("src/other.fe"), "#use #package::Eq; #use #package::Bit; #fn unused : () { #let _ : Eq Bit Bit::zero Bit::one = Eq::refl Bit Bit::zero; () }").unwrap();
    let output = t.0.join("bad");
    let error = neco_rs::compile_path_to_elf(&package, &output)
        .unwrap_err()
        .to_string();
    assert!(error.contains("proof checking"), "{error}");
    assert!(!output.exists());
}

#[test]
fn finite_symbolic_values_are_mentions_not_assumed_constants() {
    for mode in ["kernel-start", "libc-start"] {
        let t = Temp::new();
        let package = t.package(mode, &with_body("#let x : Bit = Bit::zero; #let p : Eq Bit x x = Eq::refl Bit x; #let x : Bit = Bit::one; #let q : Eq Bit x x = Eq::refl Bit x; #let _ : Eq Bit Bit::zero Bit::zero = Eq::refl Bit Bit::zero; #let _ <- std_core::io::IO::sys_exit 37i32;"));
        compile(&package, &t.0.join("symbolic"));
        // Old and new source bindings have distinct symbols even with one name.
        fs::write(package.join("src/main.fe"), with_body("#let x : Bit = Bit::zero; #let p : Eq Bit x x = Eq::refl Bit x; #let x : Bit = Bit::one; #let _ : Eq Bit x x = p;")).unwrap();
        let error = neco_rs::compile_path_to_elf(&package, &t.0.join("bad"))
            .unwrap_err()
            .to_string();
        assert!(error.contains("proof checking"), "{error}");
        // No value is inferred from the runtime initializer to rescue a proof.
        fs::write(
            package.join("src/main.fe"),
            with_body("#let x : Bit = Bit::zero; #let _ : Eq Bit x Bit::zero = Eq::refl Bit x;"),
        )
        .unwrap();
        assert!(neco_rs::compile_path_to_elf(&package, &t.0.join("bad")).is_err());
    }
}

#[test]
fn checked_function_wildcards_are_checked_before_erasure() {
    let t = Temp::new();
    let source = source().replace(
        "Eq Bit x x = Eq::refl Bit x",
        "Eq Bit x x = Eq::refl Bit Bit::zero",
    );
    let package = t.package("kernel-start", &source);
    let error = neco_rs::proofs::check_proofs(&package).unwrap_err();
    assert_eq!(error.kind, neco_rs::proofs::ProofErrorKind::InvalidProof);
    assert!(neco_rs::compile_path_to_elf(&package, &t.0.join("bad")).is_err());
    assert!(!t.0.join("bad").exists());
}
#[test]
fn finite_mentions_preserve_effectful_initializers_and_loop_arguments() {
    for mode in ["kernel-start", "libc-start"] {
        let t = Temp::new();
        let source = with_body("#let x : Bit <- acquire; #let _ : Eq Bit x x = Eq::refl Bit x;")
            + " #fn acquire : Bit #with IO { #let _ <- std_core::io::IO::sys_exit 37i32; Bit::zero }";
        let package = t.package(mode, &source);
        compile(&package, &t.0.join("effect"));
        fs::write(package.join("src/main.fe"), with_body("#let n = #loop (x : Bit = Bit::one) { #let _ : Eq Bit (flip (flip x)) x = flip_twice x; #break 37i32; }; #let _ <- std_core::io::IO::sys_exit n;")).unwrap();
        compile(&package, &t.0.join("loop-state"));
    }
}

#[test]
fn ordinary_aliased_constructor_results_do_not_enter_the_logical_kernel() {
    for mode in ["kernel-start", "libc-start"] {
        let t = Temp::new();
        let package = t.package(
            mode,
            r#"
#type Flag : Type[0] { on : Alias, }
#type_alias Alias = Flag;
#prop P : Prop[0] { p : P, }
#fn identity : (x : Flag) -> Flag { #let _ : P = P::p; x }
#entrypoint main;
#fn main : () #with IO {
    #let x : Flag = Flag::on;
    #let value = identity x;
    #let _ <- #match value { Flag::on => { #let _ <- std_core::io::IO::sys_exit 37i32; () }, };
    ()
}
"#,
        );
        compile(&package, &t.0.join("aliased-constructor"));
    }
}

#[test]
fn recursive_payload_symbols_use_the_same_executed_inductive_body() {
    let declarations = fs::read_to_string(root().join("tests/proof-data/recursive.fe")).unwrap();
    for mode in ["kernel-start", "libc-start"] {
        let t = Temp::new();
        let package = t.package(mode, &declarations);
        compile(&package, &t.0.join("payload"));
        // Input constructs three shells. identity consumes them before
        // reconstructing three output shells; count consumes those. Erased
        // witnesses add neither shells nor Rc handles.
        for fail in 0usize..=6 {
            let allocated = if fail == 0 { 6 } else { fail - 1 };
            let freed = if fail == 0 {
                6
            } else if fail <= 3 {
                0
            } else {
                3
            };
            let live = allocated - freed;
            let report = Command::new("python3")
                .arg(root().join("tests/testcases/owned-memory/trace.py"))
                .arg(t.0.join("payload"))
                .args([
                    &fail.to_string(),
                    &live.to_string(),
                    "--program-only",
                    "--allocation-sites",
                ])
                .output()
                .unwrap();
            assert!(report.status.success(), "{mode} fail={fail}: {report:?}");
            let json = String::from_utf8(report.stdout).unwrap();
            let expected = (if fail == 0 { 37 } else { 101 }, allocated, freed, live);
            assert_eq!(
                (
                    field(&json, "exit"),
                    field(&json, "allocations"),
                    field(&json, "frees"),
                    field(&json, "live")
                ),
                expected,
                "{mode} fail={fail}: {json}"
            );
            if fail == 0 {
                assert_eq!(String::from_utf8(report.stderr).unwrap().lines().count(), 6);
            }
        }
        let counts = Command::new("python3")
            .arg(root().join("tests/testcases/owned-memory/trace-rc-counts.py"))
            .arg(t.0.join("payload"))
            .args(["32", "--program-only"])
            .output()
            .unwrap();
        assert!(counts.status.success(), "{counts:?}");
        let counts = String::from_utf8(counts.stdout).unwrap();
        assert_eq!(
            (
                field(&counts, "initializes"),
                field(&counts, "retains"),
                field(&counts, "releases")
            ),
            (0, 0, 0),
            "{counts}"
        );
        let stripped = strip(&declarations).replace("#let _ : Eq Nat p p = Eq::refl Nat p;", "");
        assert!(!stripped.contains("#let _ : Eq Nat"));
        fs::write(package.join("src/main.fe"), stripped).unwrap();
        compile(&package, &t.0.join("plain-payload"));
        assert_eq!(
            fs::read(t.0.join("payload")).unwrap(),
            fs::read(t.0.join("plain-payload")).unwrap()
        );
    }
}

#[test]
fn payload_symbols_preserve_nominal_identity_and_do_not_infer_initializers() {
    let base = fs::read_to_string(root().join("tests/proof-data/recursive.fe")).unwrap();
    let bad = [
        base.replace("Eq Nat (identity n) n = reflexive n", "Eq Nat n Nat::zero = Eq::refl Nat n"),
        base.replace("Nat::succ (identity p)", "Nat::zero"),
        base.replace("Eq Nat (identity n) n = reflexive n", "Eq Other n n = Eq::refl Other n") + " #type Other : Type[0] { zero : Other, succ : Other -> Other, }",
        base.replace("#let result = count (identity n);", "#let result = count (identity n); #let _ = count n;"),
        base.clone() + " #fn unused_drop : (n : Nat) -> () { () }",
        base.clone() + " #fn proof_only_drop : (n : Nat) -> () { #let _ : Eq Nat n n = Eq::refl Nat n; () }",
        base.replace("#let result = count (identity n);", "#let n : Nat = Nat::zero; #let _ : Eq Nat n n = reflexive n; #let result = count (identity n);"),
    ];
    for mode in ["kernel-start", "libc-start"] {
        for (index, source) in bad.iter().enumerate() {
            let t = Temp::new();
            let package = t.package(mode, source);
            let output = t.0.join("rejected");
            let result = neco_rs::compile_path_to_elf(&package, &output);
            assert!(result.is_err(), "{mode} case {index}");
            assert!(!output.exists());
        }
    }
}

#[test]
fn payload_symbol_loops_and_effectful_initializers_keep_runtime_edges() {
    let source = fs::read_to_string(root().join("tests/proof-data/recursive.fe")).unwrap();
    for mode in ["kernel-start", "libc-start"] {
        let t = Temp::new();
        let looping = source.split("#entrypoint").next().unwrap().to_owned()
            + r#"
#entrypoint main;
#fn main : () #with IO {
    #let answer = #loop (n : Nat = Nat::succ (Nat::succ Nat::zero)) {
        #let _ : Eq Nat (identity n) n = reflexive n;
        #break (count n);
    };
    #let _ <- std_core::io::IO::sys_exit answer;
    ()
}
"#;
        let package = t.package(mode, &looping);
        compile(&package, &t.0.join("payload-loop"));
        let effect = source.replace(
            "#let n : Nat = Nat::succ (Nat::succ Nat::zero);",
            "#let n : Nat <- acquire;",
        ) + " #fn acquire : Nat #with IO { #let _ <- std_core::io::IO::sys_exit 37i32; Nat::zero }";
        fs::write(package.join("src/main.fe"), effect).unwrap();
        compile(&package, &t.0.join("payload-effect"));
    }
}
