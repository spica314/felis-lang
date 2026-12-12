//! Finite public trait conformance; PTX generation needs no CUDA driver.
#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    sync::atomic::{AtomicUsize, Ordering},
};
struct Fixture(PathBuf);
impl Fixture {
    fn new(mode: &str) -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let dir = std::env::temp_dir().join(format!(
            "felis-trait-contracts-{}-{}",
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
    fn source(&self, text: &str) {
        fs::write(self.0.join("app/main.fe"), text).unwrap();
    }
    fn package(&self) -> PathBuf {
        self.0.join("app")
    }
    fn cli(&self, output: &Path) -> std::process::Output {
        Command::new(env!("CARGO_BIN_EXE_neco-rs"))
            .arg("build")
            .arg(self.package())
            .arg("--output")
            .arg(output)
            .output()
            .unwrap()
    }
    fn runs(&self, code: i32, stdout: &[u8]) -> (Vec<u8>, Vec<u8>) {
        let api = self.0.join("api");
        let cli = self.0.join("cli");
        neco_rs::compile_path_to_elf(&self.package(), &api).unwrap();
        let ptx = fs::read(self.package().join(".neco/kernel.ptx")).unwrap();
        let result = self.cli(&cli);
        assert!(result.status.success(), "{result:?}");
        assert_eq!(
            ptx,
            fs::read(self.package().join(".neco/kernel.ptx")).unwrap()
        );
        let elf = fs::read(&api).unwrap();
        assert_eq!(elf, fs::read(&cli).unwrap());
        assert!(String::from_utf8_lossy(&ptx).contains(".entry kernel"));
        for binary in [&api, &cli] {
            let out = Command::new(binary).output().unwrap();
            assert_eq!(out.status.code(), Some(code), "{out:?}");
            assert_eq!(out.stdout, stdout);
            assert!(out.stderr.is_empty(), "{out:?}");
        }
        (elf, ptx)
    }
    // Existing artifacts prove only the earlier success, never this failed build.
    fn rejects(&self, label: &str, diagnostic: &str, old: Option<&(Vec<u8>, Vec<u8>)>) {
        for fresh in [false, true] {
            let api = self.0.join(if fresh { "fresh-api" } else { "api" });
            let cli = self.0.join(if fresh { "fresh-cli" } else { "cli" });
            let error = neco_rs::compile_path_to_elf(&self.package(), &api)
                .unwrap_err()
                .to_string();
            assert!(
                error.contains(diagnostic),
                "{label}: expected {diagnostic:?}: {error}"
            );
            self.artifacts(label, &api, fresh, old);
            let result = self.cli(&cli);
            assert!(!result.status.success(), "{label}: {result:?}");
            let error = String::from_utf8_lossy(&result.stderr);
            assert!(
                error.contains(diagnostic),
                "{label}: expected {diagnostic:?}: {error}"
            );
            self.artifacts(label, &cli, fresh, old);
        }
    }
    fn artifacts(&self, label: &str, elf: &Path, fresh: bool, old: Option<&(Vec<u8>, Vec<u8>)>) {
        if let Some((expected, _)) = old.filter(|_| !fresh) {
            assert_eq!(&fs::read(elf).unwrap(), expected, "{label}: replaced ELF");
        } else {
            assert!(!elf.exists(), "{label}: published ELF");
        }
        let ptx = self.package().join(".neco/kernel.ptx");
        if let Some(old) = old {
            assert_eq!(fs::read(ptx).unwrap(), old.1, "{label}: replaced PTX");
        } else {
            assert!(!ptx.exists(), "{label}: published PTX");
        }
    }
}
impl Drop for Fixture {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
const KERNEL: &str = r#"
#fn kernel : (view:DeviceView i32) -> DeviceView i32 #with PTX {
    #let (view,n) <- device_get view 0i32;
    #let view <- device_set view 0i32 (i32_add n 1i32);
    view
}
#compile_ptx kernel #to kernel_blob;
"#;
const DECLS: &str = r#"
#use std_core::primitive::i32::i32;
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::bool::bool;
#use std_core::io::IO;
#use std_core::ptx::DeviceView;
#use std_core::ptx::device_get;
#use std_core::ptx::device_set;
#trait Step : (t:Type[0]) -> Type[0] { step:t -> t, }
#impl Step i32 { #fn step:(value:i32) -> i32 {i32_add value 1i32} }
#type Box : (t:Type[0]) -> Type[0] { box:(t:Type[0]) -> t -> Box t, }
#impl (a:Type[0]) : Step (Box a) #requires Step a {
    #fn step:(value:Box a) -> Box a {#match value {Box::box _ x => Box::box a (Step::step a x),}}
}
#fn forward : (t:Type[0]) -> (x:t) -> t #requires Step t {Step::step t x}
"#;
fn source(extra: &str, body: &str) -> String {
    format!("{DECLS}\n{extra}\n{KERNEL}\n#entrypoint main; #fn main:() #with IO {{{body} ()}}")
}
const BODY: &str = "#let boxed = forward (Box (Box i32)) (Box::box (Box i32) (Box::box i32 40i32)); #let answer = #match boxed {Box::box _ inner => #match inner {Box::box _ n => n,},}; #let _ <- IO::sys_exit answer;";
#[test]
fn nested_constraints_resolve_and_invalid_inactive_calls_preserve_artifacts() {
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode);
        let valid = source("", BODY);
        f.source(&valid);
        let old = f.runs(41, b"");
        for (label, extra, diagnostic) in [
            (
                "missing generic premise",
                "#fn unused:(t:Type[0])->(x:t)->t {forward t x}",
                "unconstrained",
            ),
            (
                "unsatisfied concrete leaf",
                "#struct Leaf:Type[0]{value:i32,} #fn unused:(x:Box Leaf)->Box Leaf {forward (Box Leaf) x}",
                "unsatisfied",
            ),
            (
                "inactive leaf",
                "#struct Leaf:Type[0]{value:i32,} #fn unused:(x:Box Leaf)->Box Leaf {#if true {x} #else {forward (Box Leaf) x}}",
                "unsatisfied",
            ),
        ] {
            f.source(&source(extra, BODY));
            f.rejects(label, diagnostic, Some(&old));
            f.source(&valid);
            assert_eq!(f.runs(41, b""), old, "{label}: repair differs");
        }
    }
}
#[test]
fn unused_impls_require_complete_exact_signatures_and_effects_then_repair() {
    const TRAIT: &str =
        "#trait Contract:(t:Type[0])->Type[0]{first:t -> t, second:(u:Type[0])->t -> u -> (u,t),}";
    const FIRST: &str = "#fn first:(renamed:i32)->i32{renamed}";
    const SECOND: &str = "#fn second:(v:Type[0])->(x:i32)->(y:v)->(v,i32){(y,x)}";
    for mode in ["kernel-start", "libc-start"] {
        for (label, methods, diagnostic) in [
            (
                "missing",
                FIRST.to_owned(),
                "missing implementation methods",
            ),
            (
                "extra",
                format!("{FIRST} {SECOND} #fn third:(){{()}}"),
                "extra implementation method",
            ),
            (
                "duplicate",
                format!("{FIRST} {FIRST} {SECOND}"),
                "duplicate implementation method",
            ),
            (
                "signature",
                format!("{FIRST} #fn second:(v:Type[0])->(x:i32)->(y:v)->(i32,v){{(x,y)}}"),
                "signature mismatch",
            ),
            (
                "effect",
                format!("#fn first:(x:i32)->i32 #with IO{{x}} {SECOND}"),
                "effect mismatch",
            ),
            (
                "visibility",
                format!("#pub {FIRST} {SECOND}"),
                "cannot have visibility",
            ),
        ] {
            let f = Fixture::new(mode);
            f.source(&source(
                &format!("{TRAIT} #impl Contract i32 {{{methods}}}"),
                BODY,
            ));
            f.rejects(label, diagnostic, None);
            let extra = format!("{TRAIT} #impl Contract i32 {{{FIRST} {SECOND}}}");
            f.source(&source(&extra, "#let (y,x) = Contract::second i32 i32 (Contract::first i32 20i32) 21i32; #let _ <- IO::sys_exit (i32_add x y);"));
            f.runs(41, b"");
        }
    }
}

#[test]
fn coherence_rejects_alias_duplicates_and_potential_generic_overlap_in_either_order() {
    const PAIR: &str = "#type Pair:(a:Type[0])->(b:Type[0])->Type[0]{pair:(a:Type[0])->(b:Type[0])->a -> b -> Pair a b,} #trait Mark:(t:Type[0])->Type[0]{} #trait Other:(t:Type[0])->Type[0]{}";
    for mode in ["kernel-start", "libc-start"] {
        for (label, declarations, left, right) in [
            (
                "transparent alias",
                "#type_alias Word=i32;",
                "#impl Mark i32 {}",
                "#impl Mark Word {}",
            ),
            (
                "generic/concrete",
                "",
                "#impl (a:Type[0]) (b:Type[0]) : Mark (Pair a b) {}",
                "#impl Mark (Pair i32 bool) {}",
            ),
            (
                "repeated binder overlap",
                "",
                "#impl (a:Type[0]) : Mark (Pair a a) {}",
                "#impl (b:Type[0]) : Mark (Pair b i32) {}",
            ),
            (
                "different premises",
                "",
                "#impl (a:Type[0]) : Mark (Pair a a) #requires Step a {}",
                "#impl (b:Type[0]) : Mark (Pair b b) #requires Other b {}",
            ),
        ] {
            for reverse in [false, true] {
                let f = Fixture::new(mode);
                let (first, second) = if reverse {
                    (right, left)
                } else {
                    (left, right)
                };
                f.source(&source(
                    &format!("{PAIR} {declarations} {first} {second}"),
                    BODY,
                ));
                f.rejects(label, "duplicate trait implementation", None);
                // Each declaration is valid independently, so the failure is
                // specifically coherence rather than a malformed impl pattern.
                for one in [left, right] {
                    f.source(&source(&format!("{PAIR} {declarations} {one}"), BODY));
                    f.runs(41, b"");
                    fs::remove_file(f.0.join("api")).unwrap();
                    fs::remove_file(f.0.join("cli")).unwrap();
                    fs::remove_file(f.package().join(".neco/kernel.ptx")).unwrap();
                }
            }
        }
        // Repeated binders really restrict a pattern: diagonal and unlike
        // concrete arguments are disjoint, and both implementations are called.
        let f = Fixture::new(mode);
        f.source(&source(r#"
#type Pair:(a:Type[0])->(b:Type[0])->Type[0]{pair:(a:Type[0])->(b:Type[0])->a -> b -> Pair a b,}
#trait Tag:(t:Type[0])->Type[0]{tag:i32 -> i32,}
#impl (a:Type[0]) : Tag (Pair a a) {#fn tag:(x:i32)->i32{i32_add x 10i32}}
#impl Tag (Pair i32 bool) {#fn tag:(x:i32)->i32{i32_add x 20i32}}
"#, "#let n = Tag::tag (Pair i32 bool) (Tag::tag (Pair bool bool) 11i32); #let _ <- IO::sys_exit n;"));
        f.runs(41, b"");
    }
}

#[test]
fn trait_aliases_and_same_named_methods_dispatch_by_resolved_identity() {
    for mode in ["kernel-start", "libc-start"] {
        for reverse in [false, true] {
            let f = Fixture::new(mode);
            fs::write(
                f.package().join("left.fe"),
                r#"
#use std_core::primitive::i32::i32; #use std_core::primitive::i32::i32_add;
#pub #type Word:Type[0]{#pub word:i32 -> Word,}
#pub #trait Read:(t:Type[0])->Type[0]{read:t -> i32,}
#impl Read Word {#fn read:(x:Word)->i32{#match x {Word::word n => i32_add n 1i32,}}}
"#,
            )
            .unwrap();
            fs::write(
                f.package().join("right.fe"),
                r#"
#use std_core::primitive::i32::i32; #use std_core::primitive::i32::i32_add;
#pub #type Word:Type[0]{#pub word:i32 -> Word,}
#pub #trait Read:(t:Type[0])->Type[0]{read:t -> i32,}
#impl Read Word {#fn read:(x:Word)->i32{#match x {Word::word n => i32_add n 10i32,}}}
"#,
            )
            .unwrap();
            fs::write(f.package().join("facade.fe"), "#pub #use #package::left::Read #as Inspect; #pub #use #package::left::Word #as Item;").unwrap();
            let modules = if reverse {
                "#pub #mod right; #pub #mod left;"
            } else {
                "#pub #mod left; #pub #mod right;"
            };
            let extra = format!(
                r#"
{modules} #pub #mod facade;
#use #package::facade::Inspect #as L;
#use #package::facade::Item #as Left;
#use #package::right::Read #as R;
#use #package::right::Word #as Right;
#type_alias Alias = Left;
#fn read:(x:i32)->i32{{i32_add x 2i32}}
#trait Log:(t:Type[0])->Type[0]{{read:t -> t #with IO,}}
#impl Log i32 {{#fn read:(x:i32)->i32 #with IO{{#let fd <- IO::stdout; #let _ <- IO::sys_write fd "trait" 5i32; x}}}}
"#
            );
            let body = "#let x = L::read Alias (Left::word 10i32); #let y = R::read Right (Right::word 18i32); #let n <- Log::read i32 (read (i32_add x y)); #let _ <- IO::sys_exit n;";
            let valid = source(&extra, body);
            f.source(&valid);
            let old = f.runs(41, b"trait");
            // The other module's same-spelled target never supplies L's impl.
            f.source(&source(
                &extra,
                "#let n = L::read Right (Right::word 40i32); #let _ <- IO::sys_exit n;",
            ));
            f.rejects("nominal target identity", "unsatisfied", Some(&old));
            f.source(&valid);
            assert_eq!(f.runs(41, b"trait"), old);
        }
    }
}

#[test]
fn generic_premises_must_be_proper_structural_parts_even_when_unused() {
    for mode in ["kernel-start", "libc-start"] {
        for (label, pattern, premise) in [
            ("same size", "Box a", "Box a"),
            ("growing", "Box a", "Box (Box a)"),
        ] {
            let f = Fixture::new(mode);
            let extra = format!(
                "#trait Mark:(t:Type[0])->Type[0]{{}} #impl (a:Type[0]) : Mark ({pattern}) #requires Mark ({premise}) {{}}"
            );
            f.source(&source(&extra, BODY));
            f.rejects(label, "proper structural part", None);
            f.source(&source("#trait Mark:(t:Type[0])->Type[0]{} #impl Mark i32 {} #impl (a:Type[0]) : Mark (Box a) #requires Mark a {} #fn require:(t:Type[0])->(x:t)->t #requires Mark t {x}", "#let x = require (Box (Box i32)) (Box::box (Box i32) (Box::box i32 41i32)); #let n = #match x {Box::box _ y => #match y {Box::box _ n => n,},}; #let _ <- IO::sys_exit n;"));
            f.runs(41, b"");
        }
    }
}

#[test]
fn package_orphan_rule_uses_outer_nominal_owner_and_loaded_impls() {
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode);
        fs::write(
            f.0.join("neco-package.json"),
            r#"{"workspace":{"members":["origin","extension","app"],"default-member":"app"}}"#,
        )
        .unwrap();
        for (name, dependencies) in [
            ("origin", "{}"),
            ("extension", r#"{"origin":{"workspace":true}}"#),
        ] {
            fs::create_dir(f.0.join(name)).unwrap();
            fs::write(f.0.join(name).join("neco-package.json"),format!(r#"{{"name":"{name}","felis-lib-entrypoint":"lib.fe","dependencies":{dependencies}}}"#)).unwrap();
        }
        fs::write(f.package().join("neco-package.json"),format!(r#"{{"name":"contracts","native-link-mode":"{mode}","felis-bin-entrypoints":["main.fe"],"dependencies":{{"origin":{{"workspace":true}},"extension":{{"workspace":true}}}}}}"#)).unwrap();
        let origin = "#use std_core::primitive::i32::i32; #pub #trait Read:(t:Type[0])->Type[0]{read:t -> i32,} #pub #type Foreign:Type[0]{#pub foreign:i32 -> Foreign,}";
        fs::write(f.0.join("origin/lib.fe"), origin).unwrap();
        let imports = "#use origin::Read; #use origin::Foreign; #use std_core::primitive::i32::i32; #use std_core::primitive::rc::Rc;";
        let valid = format!(
            "{imports} #pub #type Local:Type[0]{{#pub local:i32 -> Local,}} #impl Read Local {{#fn read:(x:Local)->i32{{#match x {{Local::local n => n,}}}}}}"
        );
        let main = source(
            "#use origin::Read; #use extension::Local;",
            "#let n = Read::read Local (Local::local 41i32); #let _ <- IO::sys_exit n;",
        );
        f.source(&main);
        for (label, invalid) in [
            (
                "foreign target",
                format!(
                    "{imports} #impl Read Foreign {{#fn read:(x:Foreign)->i32{{#match x {{Foreign::foreign n => n,}}}}}}"
                ),
            ),
            (
                "builtin wrapper around local nominal",
                format!("{valid} #impl Read (Rc Local) {{#fn read:(x:Rc Local)->i32{{37i32}}}}"),
            ),
        ] {
            fs::write(f.0.join("extension/lib.fe"), invalid).unwrap();
            f.rejects(label, "orphan implementation", None);
            fs::write(f.0.join("extension/lib.fe"), &valid).unwrap();
            f.runs(41, b"");
            fs::remove_file(f.0.join("api")).unwrap();
            fs::remove_file(f.0.join("cli")).unwrap();
            fs::remove_file(f.package().join(".neco/kernel.ptx")).unwrap();
        }
        // Conversely the defining trait package may implement the foreign
        // builtin itself; a dependency's impl is visible without source copying.
        fs::write(
            f.0.join("origin/lib.fe"),
            format!("{origin} #impl Read i32 {{#fn read:(x:i32)->i32{{x}}}}"),
        )
        .unwrap();
        f.source(&source(
            "#use origin::Read;",
            "#let _ <- IO::sys_exit (Read::read i32 41i32);",
        ));
        f.runs(41, b"");
    }
}
