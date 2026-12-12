//! Finite public proof/metadata boundaries; CPU execution and driver-free PTX.
#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use std::{
    fs,
    path::PathBuf,
    process::{Command, Output},
    sync::atomic::{AtomicUsize, Ordering},
};

struct Fixture(PathBuf);
impl Fixture {
    fn new(mode: &str) -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let dir = std::env::temp_dir().join(format!(
            "felis-proof-declaration-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&dir).unwrap();
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("../..")
            .canonicalize()
            .unwrap();
        std::os::unix::fs::symlink(root.join("std"), dir.join("std")).unwrap();
        fs::create_dir(dir.join("app")).unwrap();
        fs::write(dir.join("app/neco-package.json"), format!(r#"{{"name":"contracts","native-link-mode":"{mode}","felis-bin-entrypoints":["main.fe"]}}"#)).unwrap();
        Self(dir)
    }
    fn package(&self) -> PathBuf {
        self.0.join("app")
    }
    fn source(&self, source: &str) {
        fs::write(self.package().join("main.fe"), source).unwrap();
    }
    fn cli(&self, command: &str) -> Output {
        let mut cmd = Command::new(env!("CARGO_BIN_EXE_neco-rs"));
        cmd.arg(command).arg(self.package());
        if command == "build" {
            cmd.arg("--output")
                .arg(self.0.join("cli"))
                .arg("--source-map")
                .arg(self.0.join("cli.json"));
        }
        cmd.output().unwrap()
    }
    fn audit(&self, valid: bool) {
        let result = neco_rs::proofs::check_proofs(&self.package());
        let cli = self.cli("check-proofs");
        assert_eq!(result.is_ok(), valid, "{result:?}");
        assert_eq!(cli.status.success(), valid, "{cli:?}");
        if valid {
            assert_eq!(result.unwrap().target_theorems(), ["contracts::identity"]);
            assert!(
                String::from_utf8_lossy(&cli.stdout).contains("contracts::identity"),
                "{cli:?}"
            );
        } else {
            assert!(cli.stdout.is_empty(), "{cli:?}");
        }
    }
    fn paths(&self) -> Vec<PathBuf> {
        ["api", "api.json", "cli", "cli.json", "app/.neco/kernel.ptx"]
            .map(|p| self.0.join(p))
            .into()
    }
    fn snapshot(&self) -> Vec<Vec<u8>> {
        self.paths().iter().map(|p| fs::read(p).unwrap()).collect()
    }
    fn runs(&self, code: i32) -> Vec<Vec<u8>> {
        neco_rs::compile_path_to_elf_with_source_map(
            &self.package(),
            &self.0.join("api"),
            &self.0.join("api.json"),
        )
        .unwrap();
        let result = self.cli("build");
        assert!(result.status.success(), "{result:?}");
        for name in ["api", "cli"] {
            let out = Command::new(self.0.join(name)).output().unwrap();
            assert_eq!(out.status.code(), Some(code), "{out:?}");
            assert!(out.stdout.is_empty() && out.stderr.is_empty(), "{out:?}");
        }
        let files = self.snapshot();
        assert_eq!(files[0], files[2]);
        assert_eq!(files[1], files[3]);
        assert!(String::from_utf8_lossy(&files[4]).contains(".entry kernel"));
        files
    }
    fn rejects(&self, diagnostic: &str, old: Option<&Vec<Vec<u8>>>) {
        let error = neco_rs::compile_path_to_elf_with_source_map(
            &self.package(),
            &self.0.join("api"),
            &self.0.join("api.json"),
        )
        .unwrap_err()
        .to_string();
        assert!(
            error.contains(diagnostic),
            "expected {diagnostic:?}: {error}"
        );
        self.unchanged(old);
        let result = self.cli("build");
        assert!(!result.status.success(), "{result:?}");
        assert!(
            String::from_utf8_lossy(&result.stderr).contains(diagnostic),
            "expected {diagnostic:?}: {result:?}"
        );
        self.unchanged(old);
    }
    fn unchanged(&self, old: Option<&Vec<Vec<u8>>>) {
        if let Some(old) = old {
            assert_eq!(&self.snapshot(), old);
        } else {
            for p in self.paths() {
                assert!(!p.exists(), "published {}", p.display());
            }
        }
    }
}
impl Drop for Fixture {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
const DECLS: &str = r#"
#prop P : Prop[0] { p : P, }
#prop Q : Prop[0] { q : Q, }
#type Bit : Type[0] { zero : Bit, one : Bit, }
#prop Eq : (a : Type[0]) -> a -> a -> Prop[0] {
    refl : (a : Type[0]) -> (x : a) -> Eq a x x,
}
#fn identity_value : (x : Bit) -> Bit { x }
#theorem identity : #forall x : Bit, Eq Bit (identity_value x) x {
    #fn proof : (y : Bit) -> Eq Bit (identity_value y) y { Eq::refl Bit y }
}
#fn kernel : (n : i32) -> () #with PTX { () }
#compile_ptx kernel #to blob;
"#;
const EXIT: &str = "#let _ <- std_core::io::IO::sys_exit 37i32;";
fn source(extra: &str, body: &str) -> String {
    format!("{DECLS}\n{extra}\n#entrypoint main; #fn main : () #with IO {{ {body} () }}")
}

#[test]
fn theorem_audit_is_not_runtime_witness_certification() {
    for mode in ["kernel-start", "libc-start"] {
        for body in [
            "#let _ : Q = P::p;",
            "#let _ = #if std_core::primitive::i32::i32_eq 0i32 1i32 { #let _ : Q = P::p; () } #else { () };",
        ] {
            let f = Fixture::new(mode);
            let valid = source("", &format!("{} {EXIT}", body.replace(": Q", ": P")));
            f.source(&valid);
            f.audit(true);
            let old = f.runs(37);
            f.source(&source("", &format!("{body} {EXIT}")));
            // The command audits theorems, not unrelated runtime witnesses.
            f.audit(true);
            f.rejects("proof checking", Some(&old));
            let fresh = Fixture::new(mode);
            fresh.source(&source("", &format!("{body} {EXIT}")));
            fresh.rejects("proof checking", None);
            f.source(&valid);
            f.runs(37);
        }
    }
}

#[test]
fn changed_referenced_helper_invalidates_theorem_before_artifact_publication() {
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode);
        let valid = source(
            "",
            "#let n = #match identity_value Bit::one { Bit::zero => 1i32, Bit::one => 37i32, }; #let _ <- std_core::io::IO::sys_exit n;",
        );
        f.source(&valid);
        f.audit(true);
        let old = f.runs(37);
        for replacement in ["-> Bit { missing }", "-> Bit { Bit::zero }"] {
            let invalid = valid.replace("-> Bit { x }", replacement);
            f.source(&invalid);
            f.audit(false);
            if replacement.contains("Bit::zero") {
                assert_eq!(
                    neco_rs::proofs::check_proofs(&f.package())
                        .unwrap_err()
                        .kind,
                    neco_rs::proofs::ProofErrorKind::InvalidProof
                );
            }
            f.rejects("proof checking", Some(&old));
            let fresh = Fixture::new(mode);
            fresh.source(&invalid);
            fresh.rejects("proof checking", None);
            // The well-typed constant helper is executable with its honest
            // theorem. Its different exit code detects accidental reuse of
            // the earlier successful binary or treating a theorem as opaque
            // evidence for a changed function body.
            if replacement.contains("Bit::zero") {
                let honest = invalid
                    .replace(
                        "Eq Bit (identity_value x) x",
                        "Eq Bit (identity_value x) Bit::zero",
                    )
                    .replace(
                        "Eq Bit (identity_value y) y { Eq::refl Bit y }",
                        "Eq Bit (identity_value y) Bit::zero { Eq::refl Bit Bit::zero }",
                    );
                f.source(&honest);
                f.audit(true);
                f.runs(1);
            }
            f.source(&valid);
            f.audit(true);
            f.runs(37);
        }
    }
}

#[test]
fn named_witness_reuse_erases_without_runtime_values_or_global_fallback() {
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode);
        let plain = source("#fn evidence : i32 { 37i32 }", EXIT);
        f.source(&plain);
        let plain_elf = f.runs(37)[0].clone();
        let body = format!(
            "#let evidence : P = P::p; #let again : P = evidence; #let _ : P = evidence; #let _ : P = again; {EXIT}"
        );
        f.source(&source("#fn evidence : i32 { 37i32 }", &body));
        let with_witnesses = f.runs(37);
        assert_eq!(
            plain_elf, with_witnesses[0],
            "witnesses changed executable bytes"
        );
        f.source(&source(
            "#fn evidence : i32 { 37i32 }",
            "#let evidence : P = P::p; #let n = evidence; #let _ <- std_core::io::IO::sys_exit n;",
        ));
        f.rejects("cannot affect runtime", Some(&with_witnesses));
        f.source(&source(
            "#fn evidence : i32 { 37i32 }",
            "#let evidence : P = P::p; #let evidence = 37i32; #let _ <- std_core::io::IO::sys_exit evidence;",
        ));
        f.runs(37);
    }
}

#[test]
fn concrete_alias_and_proved_field_evidence_do_not_enable_arbitrary_local_types() {
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode);
        let extra = "#use std_core::primitive::i32::i32; #type_alias Scalar = i32; #type_alias Again = Scalar; #fn meta : (t : Type[0]) -> Type[0] {t} #fn id : (t : Type[0]) -> (x : t) -> t {x} #struct Info : Type[0] {kind : Type[0],}";
        let valid = source(
            extra,
            "#let info = Info {kind = meta Again}; #let n : info.kind = id Again 37i32; #let _ <- std_core::io::IO::sys_exit n;",
        );
        f.source(&valid);
        let old = f.runs(37);
        f.source(&source(
            extra,
            "#let T = meta Again; #let n : T = id T 37i32; #let _ <- std_core::io::IO::sys_exit n;",
        ));
        f.rejects("expected T", Some(&old));
        let fresh = Fixture::new(mode);
        fresh.source(&source(
            extra,
            "#let T = meta Again; #let n : T = id T 37i32; #let _ <- std_core::io::IO::sys_exit n;",
        ));
        fresh.rejects("expected T", None);
        f.source(&valid);
        f.runs(37);
    }
}

#[test]
fn unused_closed_alias_declarations_are_checked_before_runtime_lowering() {
    for mode in ["kernel-start", "libc-start"] {
        for (bad, good, diagnostic) in [
            (
                "#type_alias Broken = Missing;",
                "#type_alias Broken = i32;",
                "unknown name",
            ),
            (
                "#type_alias A = B; #type_alias B = A;",
                "#type_alias A = B; #type_alias B = i32;",
                "cyclic alias",
            ),
            (
                "#type_alias Broken = 37i32;",
                "#type_alias Broken = i32;",
                "expected a closed type expression",
            ),
            (
                "#type_alias Broken = meta i32;",
                "#type_alias Broken = i32;",
                "not a closed type",
            ),
        ] {
            let f = Fixture::new(mode);
            let helper =
                "#use std_core::primitive::i32::i32; #fn meta : (t : Type[0]) -> Type[0] { t }";
            let valid = source(&format!("{helper} {good}"), EXIT);
            f.source(&valid);
            let old = f.runs(37);
            let invalid = source(&format!("{helper} {bad}"), EXIT);
            f.source(&invalid);
            f.rejects(diagnostic, Some(&old));
            let fresh = Fixture::new(mode);
            fresh.source(&invalid);
            fresh.rejects(diagnostic, None);
            f.source(&valid);
            f.runs(37);
        }
    }
}

#[test]
fn theorem_declaration_shape_is_checked_even_when_unused() {
    for mode in ["kernel-start", "libc-start"] {
        for theorem in [
            "#theorem unused : P { #pub #fn proof : P {P::p} }",
            "#theorem unused : P { #fn proof : P #with IO {P::p} }",
            "#theorem unused : P { #fn proof : Q {Q::q} }",
            "#theorem unused : Type[0] { #fn proof : Type[0] {i32} }",
            "#theorem unused : P { #fn proof : P {P::p} #fn extra : P {P::p} }",
        ] {
            let f = Fixture::new(mode);
            // Repair the same unused declaration, not just the runtime entry.
            let valid = source("#theorem unused : P { #fn proof : P {P::p} }", EXIT);
            f.source(&valid);
            let audit = neco_rs::proofs::check_proofs(&f.package()).unwrap();
            assert_eq!(audit.target_theorems().len(), 2);
            assert!(f.cli("check-proofs").status.success());
            let old = f.runs(37);
            let invalid = source(theorem, EXIT);
            f.source(&invalid);
            f.audit(false);
            f.rejects("proof checking", Some(&old));
            let fresh = Fixture::new(mode);
            fresh.source(&invalid);
            fresh.rejects("proof checking", None);
            f.source(&valid);
            f.runs(37);
        }
    }
}

#[test]
fn constructor_kind_levels_are_exact_in_unused_and_inactive_code() {
    for mode in ["kernel-start", "libc-start"] {
        for wrong_kind in ["Type[1] -> Type[0]", "Type[0] -> Type[1]"] {
            let f = Fixture::new(mode);
            let declarations = "#type Envelope : (t : Type[0]) -> Type[0] { envelope : (t : Type[0]) -> t -> Envelope t, } #fn ignore : (f : Type[0] -> Type[0]) -> (n : i32) -> i32 {n}";
            for (extra, body) in [
                ("#fn unused : i32 {ignore Envelope 37i32}", EXIT),
                (
                    "",
                    "#let n = #if std_core::primitive::i32::i32_eq 0i32 1i32 {ignore Envelope 1i32} #else {37i32}; #let _ <- std_core::io::IO::sys_exit n;",
                ),
            ] {
                let valid = source(&format!("{declarations} {extra}"), body);
                f.source(&valid);
                let old = f.runs(37);
                let invalid =
                    valid.replace("(f : Type[0] -> Type[0])", &format!("(f : {wrong_kind})"));
                f.source(&invalid);
                f.rejects("kind mismatch", Some(&old));
                let fresh = Fixture::new(mode);
                fresh.source(&invalid);
                fresh.rejects("kind mismatch", None);
                f.source(&valid);
                f.runs(37);
            }
        }
    }
}

#[test]
fn field_type_arguments_require_static_evidence_and_the_right_field_kind() {
    let declarations = "#fn meta : (t : Type[0]) -> Type[0] {t} #struct Info : Type[0] {kind : Type[0], value : i32,} #fn id : (t : Type[0]) -> (x : t) -> t {x}";
    let init = "#let info = Info {kind = meta i32, value = 37i32};";
    let ordinary = format!("{init} #let n = id info.kind 37i32;");
    let join = "#let info = #if std_core::primitive::i32::i32_eq 0i32 0i32 {Info {kind = meta i32, value = 37i32}} #else {Info {kind = meta u8, value = 37i32}}; #let n = id info.kind 37i32;";
    for mode in ["kernel-start", "libc-start"] {
        for (extra, body, repair, repaired_body, diagnostic) in [
            (
                "",
                format!("{init} #let n = id info.value 37i32;"),
                "",
                ordinary.clone(),
                "must have Type kind",
            ),
            (
                "",
                format!("{init} #let n = id info.missing 37i32;"),
                "",
                ordinary.clone(),
                "unknown field type argument",
            ),
            (
                "#fn read : (info : Info) -> i32 {id info.kind 37i32}",
                "#let n = read (Info {kind = meta i32, value = 37i32});".into(),
                "#fn read : (info : Info) -> (x : info.kind) -> info.kind {x}",
                "#let n = read (Info {kind = meta i32, value = 37i32}) 37i32;".into(),
                "static frontend value provenance",
            ),
            (
                "",
                join.into(),
                "",
                join.replace("meta u8", "meta i32"),
                "static frontend value provenance",
            ),
        ] {
            let f = Fixture::new(mode);
            let valid = source(
                &format!("{declarations} {repair}"),
                &format!("{repaired_body} #let _ <- std_core::io::IO::sys_exit n;"),
            );
            f.source(&valid);
            let old = f.runs(37);
            let invalid = source(
                &format!("{declarations} {extra}"),
                &format!("{body} #let _ <- std_core::io::IO::sys_exit n;"),
            );
            f.source(&invalid);
            f.rejects(diagnostic, Some(&old));
            let fresh = Fixture::new(mode);
            fresh.source(&invalid);
            fresh.rejects(diagnostic, None);
            f.source(&valid);
            f.runs(37);
        }
    }
}
