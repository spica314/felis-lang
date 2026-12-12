//! Shared public List declarations: logical laws, CPU owners and rejection gates.
#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    sync::atomic::{AtomicUsize, Ordering},
};

fn root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap()
}
struct Fixture(PathBuf);
impl Fixture {
    fn new(mode: &str, source: &str) -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let dir = std::env::temp_dir().join(format!(
            "felis-standard-list-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&dir).unwrap();
        std::os::unix::fs::symlink(root().join("std"), dir.join("std")).unwrap();
        fs::write(
            dir.join("neco-package.json"),
            r#"{"workspace":{"members":["std/std_math","std/std_core","consumer"]}}"#,
        )
        .unwrap();
        fs::create_dir_all(dir.join("consumer/src")).unwrap();
        fs::write(dir.join("consumer/neco-package.json"), format!(r#"{{"name":"list-consumer","native-link-mode":"{mode}","felis-bin-entrypoints":["src/main.fe"],"dependencies":{{"std_math":{{"workspace":true}}}}}}"#)).unwrap();
        let result = Self(dir);
        result.source(source);
        result
    }
    fn package(&self) -> PathBuf {
        self.0.join("consumer")
    }
    fn source(&self, source: &str) {
        fs::write(self.package().join("src/main.fe"), source).unwrap();
    }
    fn cli(&self, command: &str, output: &Path) -> std::process::Output {
        let mut cmd = Command::new(env!("CARGO_BIN_EXE_neco-rs"));
        cmd.arg(command).arg(self.package());
        if command == "build" {
            cmd.arg("-o").arg(output);
        }
        cmd.output().unwrap()
    }
    fn build(&self) -> PathBuf {
        let output = self.0.join("program");
        neco_rs::compile_path_to_elf(&self.package(), &output).unwrap();
        let cli_path = self.0.join("program-cli");
        let cli = self.cli("build", &cli_path);
        assert!(cli.status.success(), "{cli:?}");
        assert_eq!(fs::read(&output).unwrap(), fs::read(&cli_path).unwrap());
        for binary in [&output, &cli_path] {
            let run = Command::new(binary).output().unwrap();
            assert_eq!(run.status.code(), Some(0), "{run:?}");
            assert!(run.stdout.is_empty() && run.stderr.is_empty(), "{run:?}");
        }
        output
    }
    fn rejects(&self, expected: &str) {
        let output = self.0.join("invalid");
        let error = neco_rs::compile_path_to_elf(&self.package(), &output)
            .unwrap_err()
            .to_string();
        assert!(error.contains(expected), "expected {expected}: {error}");
        let cli = self.cli("build", &output);
        assert!(!cli.status.success(), "{cli:?}");
        assert!(
            String::from_utf8_lossy(&cli.stderr).contains(expected),
            "{cli:?}"
        );
        assert!(!output.exists());
    }
}
impl Drop for Fixture {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}
fn example() -> String {
    fs::read_to_string(root().join("std/std_math/examples/list/src/main.fe")).unwrap()
}

#[test]
fn public_same_list_body_proves_involution_and_executes_two_element_types() {
    let package = root().join("std/std_math/examples/list");
    let report = neco_rs::proofs::check_proofs(&package).unwrap();
    assert_eq!(
        report.target_theorems(),
        [
            "standard-list-example::appended_length",
            "standard-list-example::returned_owner",
            "standard-list-example::reversed_length",
            "standard-list-example::twice"
        ]
    );
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode, &example());
        let audit = f.cli("check-proofs", &f.0.join("unused"));
        assert!(audit.status.success(), "{audit:?}");
        f.build();
    }
}

#[test]
fn explicit_and_implicit_uniform_patterns_execute_identically() {
    let source = example();
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode, &source);
        let implicit = fs::read(f.build()).unwrap();
        f.source(
            &source
                .replace("List::nil =>", "List::nil _ =>")
                .replace("List::cons x tail =>", "List::cons _ x tail =>"),
        );
        assert_eq!(implicit, fs::read(f.build()).unwrap());
    }
}

#[test]
fn generic_owner_reuse_drop_foreign_patterns_and_wrong_arity_are_rejected() {
    let prefix = "#use std_math::math::list::list::List; #use std_math::math::list::list::reverse; #entrypoint main; #fn main : () #with IO {()} ";
    for (body, expected) in [
        (
            "#fn bad : (a : Type[0]) -> (xs : List a) -> List a { #let ys = reverse a xs; reverse a xs }",
            "reused",
        ),
        (
            "#fn bad : (a : Type[0]) -> (xs : List a) -> () { #match xs {List::nil => (), List::cons x tail => {#let _ = x; #let _ = tail; ()},} }",
            "unconsumed",
        ),
        (
            "#fn bad : (xs : List i32) -> () { #match xs {List::nil => (), List::cons x => (),} }",
            "pattern arity",
        ),
        (
            "#fn bad : (xs : List i32) -> () { #match xs {List::nil _ _ => (), List::cons _ x tail => (),} }",
            "pattern arity",
        ),
        (
            "#type Other : (a : Type[0]) -> Type[0] {nil:(a:Type[0])->Other a,} #fn bad : (xs : List i32) -> () {#match xs {Other::nil => (),}}",
            "constructor pattern mismatch",
        ),
        (
            "#fn bad : (xs : List i32) -> List u8 { reverse u8 xs }",
            "type mismatch",
        ),
        // A constructor fixing a result argument is not a uniform parameter.
        (
            "#type Fixed : (a : Type[0]) -> Type[0] {fixed:(a:Type[0])->Fixed i32,} #fn bad : (xs : Fixed i32) -> () {#match xs {Fixed::fixed => (),}}",
            "pattern arity",
        ),
    ] {
        let f = Fixture::new("kernel-start", &(prefix.to_owned() + body));
        f.rejects(expected);
    }
}

#[test]
fn generic_length_cannot_discard_an_arbitrary_owned_element() {
    let source = "#use std_math::math::list::list::List; #use std_math::math::nat::nat::Nat; #fn length : (a:Type[0])->(xs:List a)->Nat {#match xs {List::nil=>Nat::zero,List::cons x tail=>{#let _=x; Nat::succ (length a tail)},}} #entrypoint main; #fn main : () #with IO {()}";
    Fixture::new("kernel-start", source).rejects("unconsumed owned value a discarded");
}

#[test]
fn imported_nat_executes_without_duplicate_standard_declarations() {
    let source = "#use std_math::math::nat::nat::Nat; #use std_math::math::nat::nat_add::nat_add; #use std_core::io::IO; #fn count:(n:Nat)->i32 {#match n {Nat::zero=>0i32,Nat::succ p=>count p,}} #entrypoint main; #fn main:() #with IO {#let n=count (nat_add (Nat::succ Nat::zero) Nat::zero); #let _ <- IO::sys_exit n; ()}";
    for mode in ["kernel-start", "libc-start"] {
        Fixture::new(
            mode,
            "#use std_math::math::nat::nat::Nat; #entrypoint main; #fn main : () #with IO {()}",
        )
        .build();
        Fixture::new(mode, source).build();
    }
}

fn copy_tree(from: &Path, to: &Path) {
    fs::create_dir_all(to).unwrap();
    for entry in fs::read_dir(from).unwrap() {
        let entry = entry.unwrap();
        let dest = to.join(entry.file_name());
        if entry.file_type().unwrap().is_dir() {
            copy_tree(&entry.path(), &dest);
        } else {
            fs::copy(entry.path(), dest).unwrap();
        }
    }
}
// Isolated mutation snapshots, never the public runtime implementation.
fn mutable_fixture() -> Fixture {
    let f = Fixture::new("kernel-start", &example());
    fs::remove_file(f.0.join("std")).unwrap();
    for name in ["std_math", "std_core"] {
        let dest = f.0.join("std").join(name);
        copy_tree(
            &root().join("std").join(name).join("src"),
            &dest.join("src"),
        );
        fs::copy(
            root().join("std").join(name).join("neco-package.json"),
            dest.join("neco-package.json"),
        )
        .unwrap();
    }
    f
}

#[test]
fn changed_runtime_bodies_and_unused_false_theorems_block_artifact_publication() {
    let mutations = [
        (
            "append a (reverse a tail) (List::cons a x (List::nil a))",
            "List::cons a x (reverse a tail)",
        ),
        (
            "append a (reverse a tail) (List::cons a x (List::nil a))",
            "List::nil a",
        ),
        ("(reverse a tail)", "(reverse a xs)"),
        ("(proof a tail)", "(proof a xs)"),
        ("Nat::succ n", "n"),
        ("length a tail;", "length a xs;"),
    ];
    for (old, new) in mutations {
        let f = mutable_fixture();
        let output = f.build();
        let baseline = fs::read(&output).unwrap();
        let path = f.0.join("std/std_math/src/math/list/list.fe");
        let source = fs::read_to_string(&path).unwrap();
        assert!(source.contains(old));
        fs::write(path, source.replace(old, new)).unwrap();
        let error = neco_rs::compile_path_to_elf(&f.package(), &output)
            .unwrap_err()
            .to_string();
        assert!(error.contains("proof"), "{error}");
        let cli = f.cli("build", &output);
        assert!(!cli.status.success(), "{cli:?}");
        assert_eq!(baseline, fs::read(output).unwrap());
        f.rejects("proof");
    }
    let source = example()
        + " #theorem unused : Eq[0] Nat Nat::zero (Nat::succ Nat::zero) {#fn proof : Eq[0] Nat Nat::zero (Nat::succ Nat::zero) {Eq[0]::eq_refl Nat Nat::zero}}";
    Fixture::new("kernel-start", &source).rejects("proof");
}

#[test]
fn equal_spelling_in_another_module_cannot_replace_the_checked_list_body() {
    let source = example()
        + " #mod counterfeit; #theorem wrong : (a:Type[0])->(xs:List a)->Eq[0] (List a) (counterfeit::reverse a xs) (reverse a xs) {#fn proof:(a:Type[0])->(xs:List a)->Eq[0] (List a) (counterfeit::reverse a xs) (reverse a xs) {Eq[0]::eq_refl (List a) (reverse a xs)}}";
    let f = Fixture::new("kernel-start", &source);
    // main's sibling module path is src/counterfeit.fe.
    fs::write(f.package().join("src/counterfeit.fe"), "#use std_math::math::list::list::List; #pub #fn reverse:(a:Type[0])->(xs:List a)->List a {xs}").unwrap();
    f.rejects("proof");
    let source = example()
        + " #mod counterfeit; #theorem wrong:(a:Type[0])->(xs:List a)->Eq[0] Nat ({#let (_,n)=counterfeit::length a xs;n}) ({#let (_,n)=length a xs;n}) {#fn proof:(a:Type[0])->(xs:List a)->Eq[0] Nat ({#let (_,n)=counterfeit::length a xs;n}) ({#let (_,n)=length a xs;n}) {Eq[0]::eq_refl Nat ({#let (_,n)=length a xs;n})}}";
    let f = Fixture::new("kernel-start", &source);
    fs::write(f.package().join("src/counterfeit.fe"), "#use std_math::math::list::list::List; #use std_math::math::nat::nat::Nat; #pub #fn length:(a:Type[0])->(xs:List a)->(List a,Nat) {(xs,Nat::zero)}").unwrap();
    f.rejects("proof");
}

#[test]
fn public_imports_preserve_private_modules_and_reject_conflicting_standard_packages() {
    let f = mutable_fixture();
    let path = f.0.join("std/std_math/src/math.fe");
    fs::write(
        &path,
        fs::read_to_string(&path)
            .unwrap()
            .replace("#pub #mod list;", "#mod list;"),
    )
    .unwrap();
    f.rejects("private module");
    let f = mutable_fixture();
    copy_tree(&f.0.join("std/std_core"), &f.0.join("other-core"));
    fs::write(
        f.0.join("neco-package.json"),
        r#"{"workspace":{"members":["std/std_math","other-core","consumer"]}}"#,
    )
    .unwrap();
    f.rejects("conflicting standard package `std_core`");
}

fn field(json: &str, key: &str) -> i64 {
    let start = json.find(&format!("\"{key}\":")).unwrap() + key.len() + 3;
    json[start..]
        .trim_start()
        .split(|c: char| !c.is_ascii_digit() && c != '-')
        .next()
        .unwrap()
        .parse()
        .unwrap()
}
#[test]
fn public_list_transfers_rc_owners_without_retain_or_normal_exit_leaks() {
    let source =
        fs::read_to_string(root().join("tests/proof-data/standard-list-owned.fe")).unwrap();
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode, &source);
        let output = f.build();
        let trace = Command::new("python3")
            .arg(root().join("tests/testcases/owned-memory/trace.py"))
            .arg(&output)
            .args(["0", "0", "--program-only"])
            .output()
            .unwrap();
        assert!(trace.status.success(), "{trace:?}");
        let json = String::from_utf8(trace.stdout).unwrap();
        assert_eq!(
            (
                field(&json, "exit"),
                field(&json, "allocations"),
                field(&json, "frees"),
                field(&json, "live")
            ),
            (0, 114, 114, 0),
            "{json}"
        );
        let rc = Command::new("python3")
            .arg(root().join("tests/testcases/owned-memory/trace-rc-counts.py"))
            .arg(&output)
            .args(["32", "--program-only"])
            .output()
            .unwrap();
        assert!(rc.status.success(), "{rc:?}");
        let json = String::from_utf8(rc.stdout).unwrap();
        assert_eq!(
            (
                field(&json, "initializes"),
                field(&json, "retains"),
                field(&json, "releases")
            ),
            (9, 0, 9),
            "{json}"
        );
    }
}

#[test]
fn logical_products_check_projection_substitution_and_reject_false_views() {
    let prefix = "#use std_math::math::eq::eq::Eq; #use std_math::math::nat::nat::Nat; #entrypoint main; #fn main : () #with IO {()} ";
    let valid = "#fn pair:(x:Nat)->(Nat,(Nat,Nat)) {(Nat::zero,(Nat::zero,x))} #theorem projected:(x:Nat)->Eq[0] Nat ({#let (_,(_,n))=pair x;n}) x {#fn proof:(x:Nat)->Eq[0] Nat ({#let (_,(_,n))=pair x;n}) x {Eq[0]::eq_refl Nat x}}";
    let valid = valid.to_owned()
        + " #theorem unit:Eq[0] () () () {#fn proof:Eq[0] () () () {#let u=(); Eq[0]::eq_refl () u}} #theorem types:Eq[1] (Type[0],Type[0]) (Nat,Nat) (Nat,Nat) {#fn proof:Eq[1] (Type[0],Type[0]) (Nat,Nat) (Nat,Nat) {Eq[1]::eq_refl (Type[0],Type[0]) (Nat,Nat)}}";
    let f = Fixture::new("kernel-start", &(prefix.to_owned() + &valid));
    f.build();
    for body in [
        // Wrong index/arity and a false projection cannot be accepted by refl.
        "#theorem wrong:Eq[0] Nat ({#let (_,n)=(Nat::zero,Nat::succ Nat::zero);n}) Nat::zero {#fn proof:Eq[0] Nat ({#let (_,n)=(Nat::zero,Nat::succ Nat::zero);n}) Nat::zero {Eq[0]::eq_refl Nat Nat::zero}}",
        "#theorem wrong:Eq[0] Nat ({#let (_,n,_)=(Nat::zero,Nat::zero);n}) Nat::zero {#fn proof:Eq[0] Nat Nat::zero Nat::zero {Eq[0]::eq_refl Nat Nat::zero}}",
        "#fn bad:(Nat,Nat) {(Nat::zero,Eq[0]::eq_refl Nat Nat::zero)} #theorem force:Eq[0] (Nat,Nat) bad bad {#fn proof:Eq[0] (Nat,Nat) bad bad {Eq[0]::eq_refl (Nat,Nat) bad}}",
        // Product formation must not silently turn propositions into Type data.
        "#fn bad:(Eq[0] Nat Nat::zero Nat::zero,Nat) {(Eq[0]::eq_refl Nat Nat::zero,Nat::zero)} #theorem force:Eq[0] Nat ({#let (_,n)=bad;n}) Nat::zero {#fn proof:Eq[0] Nat ({#let (_,n)=bad;n}) Nat::zero {Eq[0]::eq_refl Nat Nat::zero}}",
        // A recursive call hidden inside a tuple still has to decrease.
        "#fn bad:(n:Nat)->(Nat,Nat) {#match n {Nat::zero=>(Nat::zero,Nat::zero),Nat::succ p=>(n,({#let (_,x)=bad n;x})),}} #theorem force:Eq[0] Nat ({#let (_,n)=bad Nat::zero;n}) Nat::zero {#fn proof:Eq[0] Nat ({#let (_,n)=bad Nat::zero;n}) Nat::zero {Eq[0]::eq_refl Nat Nat::zero}}",
        // Nor may recursion in a product field bypass positivity checking.
        "#type Bad:Type[0] {mk:(Bad,Nat)->Bad,} #theorem force:(x:Bad)->Eq[0] Bad x x {#fn proof:(x:Bad)->Eq[0] Bad x x {Eq[0]::eq_refl Bad x}}",
    ] {
        Fixture::new("kernel-start", &(prefix.to_owned() + body)).rejects("proof");
    }
}

#[test]
fn owner_return_length_does_not_authorize_reuse_or_discard_of_returned_owners() {
    let prefix = "#use std_math::math::list::list::List; #use std_math::math::list::list::length; #use std_math::math::nat::nat::Nat; #entrypoint main; #fn main : () #with IO {()} ";
    for (body, expected) in [
        (
            "#fn bad:(a:Type[0])->(xs:List a)->(List a,Nat) {#let result=length a xs; #let again=length a xs; result}",
            "reused",
        ),
        (
            "#fn bad:(a:Type[0])->(xs:List a)->Nat {#let (_,n)=length a xs;n}",
            "unconsumed",
        ),
        (
            "#fn bad:(a:Type[0])->(xs:List a)->(List a,List a,Nat) {#let (ys,n)=length a xs;(ys,ys,n)}",
            "reused",
        ),
    ] {
        Fixture::new("kernel-start", &(prefix.to_owned() + body)).rejects(expected);
    }
}
