use neco_rs::proofs::{ProofErrorKind, check_proofs};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    sync::atomic::{AtomicUsize, Ordering},
};
static NEXT: AtomicUsize = AtomicUsize::new(0);
struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        let path = std::env::temp_dir().join(format!(
            "felis-proof-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
    fn package(&self, name: &str, source: &str, dependencies: &str) -> PathBuf {
        let path = self.0.join(name);
        fs::create_dir_all(path.join("src")).unwrap();
        fs::write(path.join("neco-package.json"), format!(r#"{{"name":"{name}","felis-lib-entrypoint":"src/lib.fe","dependencies":{dependencies}}}"#)).unwrap();
        fs::write(path.join("src/lib.fe"), source).unwrap();
        path
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
const PROPS: &str = "#pub #prop P : Prop[0] { #pub p : P, } #prop Q : Prop[0] {}";
fn cli(path: &Path) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_neco-rs"))
        .arg("check-proofs")
        .arg(path)
        .output()
        .unwrap()
}
#[test]
fn checks_identity_application_and_constructor_without_entrypoint() {
    let temp = Temp::new();
    let package = temp.package("logic", &format!("{PROPS}\n#pub #theorem id : P -> P {{ #fn proof : (x : P) -> P {{ x }} }}\n#theorem applied : P {{ #fn proof : P {{ id P::p }} }}\n#theorem compose : (P -> Q) -> (Q -> P) -> P -> P {{ #fn proof : (f : P -> Q) -> (g : Q -> P) -> (x : P) -> P {{ g (f x) }} }}"), "{}");
    let report = check_proofs(&package).unwrap();
    assert_eq!(
        report.target_theorems(),
        ["logic::applied", "logic::compose", "logic::id"]
    );
    assert!(report.dependency_theorems().is_empty());
    let output = cli(&package);
    assert!(output.status.success(), "{output:?}");
    assert!(
        String::from_utf8(output.stdout)
            .unwrap()
            .contains("checked 3 target theorem(s), 0 referenced dependency theorem(s)")
    );
    assert!(!package.join(".neco").exists());
}
#[test]
fn checks_function_eta_in_dependent_proof_types() {
    let temp = Temp::new();
    let declarations = r#"
#type A : Type[0] { a : A, }
#prop Observed : (A -> A -> A) -> Prop[0] {
    witness : (f : A -> A -> A) -> Observed f,
}
"#;
    let proof = r#"
#theorem eta : (f : A -> A -> A) -> Observed f {
    #fn proof : (f : A -> A -> A) -> Observed f {
        #fn expanded : (x : A) -> (y : A) -> A { f x y }
        #let witness : Observed expanded = Observed::witness f;
        #let reverse : Observed f = Observed::witness expanded;
        witness
    }
}
"#;
    let valid = temp.package("eta", &format!("{declarations}{proof}"), "{}");
    assert_eq!(
        check_proofs(&valid).unwrap().target_theorems(),
        ["eta::eta"]
    );
    let swapped = proof.replace("f x y", "f y x");
    let invalid = temp.package("swapped", &format!("{declarations}{swapped}"), "{}");
    assert_eq!(
        check_proofs(&invalid).unwrap_err().kind,
        ProofErrorKind::InvalidProof
    );
}
#[test]
fn checks_proof_irrelevance_in_dependent_proof_types() {
    let temp = Temp::new();
    let proof = r#"
#prop P : Prop[0] {}
#prop Q : Prop[0] {}
#prop Observed : P -> Prop[0] { witness : (x : P) -> Observed x, }
#theorem independent : (x : P) -> (y : P) -> Observed y {
    #fn proof : (x : P) -> (y : P) -> Observed y { Observed::witness x }
}
"#;
    let valid = temp.package("irrelevance", proof, "{}");
    assert!(check_proofs(&valid).is_ok());
    let invalid_proof = proof.replace("(y : P)", "(y : Q)");
    let invalid = temp.package("unrelated", &invalid_proof, "{}");
    assert_eq!(
        check_proofs(&invalid).unwrap_err().kind,
        ProofErrorKind::InvalidProof
    );
}
#[test]
fn rejects_invalid_unsupported_unresolved_and_empty_audits() {
    use ProofErrorKind::*;
    let cases = [
        (
            "#theorem bad : P { #fn proof : P { missing_name } }",
            NameResolution,
        ),
        ("#theorem bad : Q { #fn proof : P { P::p } }", InvalidProof),
        ("#theorem bad : Q { #fn proof : Q { P::p } }", InvalidProof),
        ("#theorem bad : P { #fn proof : P { bad } }", InvalidProof),
        (
            "#theorem a : P { #fn proof : P { b } } #theorem b : P { #fn proof : P { a } }",
            InvalidProof,
        ),
        ("#theorem bad : P { #fn proof : P { proof } }", InvalidProof),
        (
            "#theorem bad : P { #fn proof : P { P::p P::p } }",
            InvalidProof,
        ),
        (
            "#theorem bad : P { #fn proof : P { 0i32 } }",
            UnsupportedForm,
        ),
        (
            "#theorem bad : P { #fn proof : P #with IO { P::p } }",
            UnsupportedForm,
        ),
        (
            "#theorem bad : P { #fn proof : P { P::p } #fn ignored : P { missing } }",
            UnsupportedForm,
        ),
        (
            "#theorem bad : P { #fn proof : P { P::p } P::p }",
            UnsupportedForm,
        ),
        (
            "#theorem bad : (P : P) -> P { #fn proof : (P : P) -> P { P } }",
            InvalidProof,
        ),
        (
            "#prop R : Prop[1] { r : R, } #theorem bad : R { #fn proof : R { R::r } }",
            UnsupportedForm,
        ),
        (
            // Unary constructors are now supported; omitting their argument
            // is a type error, rather than an unsupported declaration.
            "#prop R : Prop[0] { r : P -> R, } #theorem bad : R { #fn proof : R { R::r } }",
            InvalidProof,
        ),
        (
            "#prop R : Prop[0] { r : P, } #theorem bad : R { #fn proof : R { R::r } }",
            InvalidProof,
        ),
        (
            "#theorem good : P { #fn proof : P { P::p } } #theorem unused : P { #fn proof : P { missing } }",
            NameResolution,
        ),
        ("", EmptyAudit),
    ];
    for (index, (source, kind)) in cases.iter().enumerate() {
        let temp = Temp::new();
        let package = temp.package("logic", &format!("{PROPS}\n{source}"), "{}");
        let error = check_proofs(&package).unwrap_err();
        assert_eq!(error.kind, *kind, "case {index}: {error}");
        let output = cli(&package);
        assert!(!output.status.success(), "case {index}: {output:?}");
        assert!(output.stdout.is_empty());
        assert!(!output.stderr.is_empty());
    }
}
#[test]
fn audits_modules_and_dependency_closure_without_certifying_unreferenced_theorems() {
    let temp = Temp::new();
    fs::write(
        temp.0.join("neco-package.json"),
        r#"{"workspace":{"members":["base","consumer"]}}"#,
    )
    .unwrap();
    temp.package("base", "#pub #prop P : Prop[0] { #pub p : P, } #pub #theorem id : P -> P { #fn proof : (x : P) -> P { x } } #theorem unrelated : P { #fn proof : P { missing } }", "{}");
    let consumer = temp.package("consumer", "#use base::P; #use base::id; #pub #mod nested; #theorem ok : P { #fn proof : P { id P::p } }", r#"{"base":{"workspace":true}}"#);
    fs::write(
        consumer.join("src/nested.fe"),
        "#use base::P; #theorem inner : P -> P { #fn proof : (p : P) -> P { p } }",
    )
    .unwrap();
    let report = check_proofs(&consumer).unwrap();
    assert_eq!(
        report.target_theorems(),
        ["consumer::nested::inner", "consumer::ok"]
    );
    assert_eq!(report.dependency_theorems(), ["base::id"]);
    assert_eq!(
        check_proofs(&temp.0).unwrap_err().kind,
        ProofErrorKind::Input
    );
    fs::write(
        consumer.join("src/nested.fe"),
        "#theorem unused : Missing { #fn proof : Missing { missing } }",
    )
    .unwrap();
    assert_eq!(
        check_proofs(&consumer).unwrap_err().kind,
        ProofErrorKind::NameResolution
    );
}
#[test]
fn rejects_private_paths_and_preserves_nominal_identity() {
    let temp = Temp::new();
    let package = temp.package(
        "logic",
        "#pub #mod a; #pub #mod b; #use a::P; #theorem bad : P { #fn proof : P { b::P::p } }",
        "{}",
    );
    fs::write(
        package.join("src/a.fe"),
        "#pub #prop P : Prop[0] { #pub p : P, }",
    )
    .unwrap();
    fs::write(
        package.join("src/b.fe"),
        "#pub #prop P : Prop[0] { #pub p : P, }",
    )
    .unwrap();
    assert_eq!(
        check_proofs(&package).unwrap_err().kind,
        ProofErrorKind::InvalidProof
    );
    fs::write(package.join("src/a.fe"), "#prop P : Prop[0] { p : P, }").unwrap();
    assert_eq!(
        check_proofs(&package).unwrap_err().kind,
        ProofErrorKind::NameResolution
    );
    fs::write(
        package.join("src/a.fe"),
        "#pub #prop P : Prop[0] { #pub p : P, }",
    )
    .unwrap();
    fs::write(
        package.join("src/lib.fe"),
        "#mod a; #pub #mod b; #theorem ok : b::P2 { #fn proof : b::P2 { b::P2::p } }",
    )
    .unwrap();
    fs::write(package.join("src/b.fe"), "#use #package::a::P; #pub #prop P2 : Prop[0] { #pub p : P2, } #theorem bad : P { #fn proof : P { P::p } }").unwrap();
    assert_eq!(
        check_proofs(&package).unwrap_err().kind,
        ProofErrorKind::NameResolution
    );
}

#[test]
fn public_example_reexports_and_input_failures() {
    let example =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/proof-checking");
    assert_eq!(check_proofs(&example).unwrap().target_theorems().len(), 3);
    assert!(!cli(&example.join("neco-package.json")).status.success());
    let temp = Temp::new();
    let package = temp.package("logic", "#pub #mod source; #pub #mod facade; #use facade::P; #use facade::id; #theorem applied : P { #fn proof : P { id P::p } }", "{}");
    fs::write(package.join("src/source.fe"), "#pub #prop P : Prop[0] { #pub p : P, } #pub #theorem id : P -> P { #fn proof : (x : P) -> P { x } }").unwrap();
    fs::write(
        package.join("src/facade.fe"),
        "#pub #use #package::source::P; #pub #use #package::source::id;",
    )
    .unwrap();
    assert!(check_proofs(&package).is_ok());
    fs::write(
        package.join("src/source.fe"),
        "#pub #prop P : Prop[0] { #pub p : P, } #theorem id : P -> P { #fn proof : (x : P) -> P { x } }",
    )
    .unwrap();
    assert_eq!(
        check_proofs(&package).unwrap_err().kind,
        ProofErrorKind::NameResolution
    );
    fs::write(package.join("src/lib.fe"), "#pub #mod source; #pub #mod facade; #use facade::id; #theorem good : source::P { #fn proof : source::P { source::P::p } }").unwrap();
    assert_eq!(
        check_proofs(&package).unwrap_err().kind,
        ProofErrorKind::NameResolution
    );
    fs::write(package.join("src/lib.fe"), "#theorem malformed").unwrap();
    assert_eq!(
        check_proofs(&package).unwrap_err().kind,
        ProofErrorKind::Input
    );
    assert!(!cli(&package).status.success());
    assert_eq!(
        check_proofs(&temp.0.join("missing")).unwrap_err().kind,
        ProofErrorKind::Input
    );
}
#[test]
fn rejects_nested_theorems_and_conflicting_imports() {
    let temp = Temp::new();
    let package = temp.package("logic", &format!("{PROPS} #theorem good : P {{ #fn proof : P {{ P::p }} }} #fn runtime : () {{ #theorem hidden : P {{ #fn proof : P {{ missing }} }} () }}"), "{}");
    assert_eq!(
        check_proofs(&package).unwrap_err().kind,
        ProofErrorKind::UnsupportedForm
    );
    fs::write(package.join("src/lib.fe"), "#pub #mod a; #pub #mod b; #use a::P; #use b::P; #theorem bad : P { #fn proof : P { P::p } }").unwrap();
    for name in ["a", "b"] {
        fs::write(
            package.join(format!("src/{name}.fe")),
            "#pub #prop P : Prop[0] { #pub p : P, }",
        )
        .unwrap();
    }
    assert_eq!(
        check_proofs(&package).unwrap_err().kind,
        ProofErrorKind::NameResolution
    );
    fs::write(package.join("src/lib.fe"), "#pub #mod a; #use a::P; #prop P : Prop[0] { p : P, } #theorem bad : P { #fn proof : P { P::p } }").unwrap();
    assert_eq!(
        check_proofs(&package).unwrap_err().kind,
        ProofErrorKind::NameResolution
    );
}

#[test]
fn dependent_kernel_checks_forall_beta_let_delta_and_shadowing() {
    let temp = Temp::new();
    let source = format!(
        r#"{PROPS}
#pub #fn identity : (a : Prop[0]) -> (x : a) -> a {{ x }}
#fn select : (a : Prop[0]) -> (b : Prop[0]) -> (x : a) -> (y : b) -> a {{ x }}
#fn type_identity : (a : Prop[0]) -> Prop[0] {{ a }}
#theorem polymorphic : #forall a : Prop[0], a -> a {{
    #fn proof : (b : Prop[0]) -> (x : b) -> b {{ identity b x }}
}}
#theorem let_and_delta : type_identity P {{
    #fn proof : P {{ #let a = P; #let x : a = P::p; x }}
}}
#theorem beta : P {{
    #fn proof : P {{
        #fn local : (a : Prop[0]) -> (x : a) -> a {{ x }}
        local P P::p
    }}
}}
#theorem shadows : P -> Q -> Q {{
    #fn proof : (x : P) -> (x : Q) -> Q {{ x }}
}}
#theorem helper : P {{ #fn proof : P {{ select P Q P::p }} }}
"#
    );
    // A function remaining after partial application is not a proof of P.
    let path = temp.package("logic", &source, "{}");
    assert_eq!(
        check_proofs(&path).unwrap_err().kind,
        ProofErrorKind::InvalidProof
    );
    fs::write(
        path.join("src/lib.fe"),
        source.replace("select P Q P::p", "identity P P::p"),
    )
    .unwrap();
    let report = check_proofs(&path).unwrap();
    assert_eq!(report.target_theorems().len(), 5);
    let output = cli(&path);
    assert!(output.status.success(), "{output:?}");
    assert!(!path.join(".neco").exists());
}

#[test]
fn dependent_kernel_checks_symbolic_successor_max_and_instantiation() {
    let temp = Temp::new();
    let source = format!(
        r#"{PROPS}
#fn id[u] : (a : Type[u]) -> (x : a) -> a {{ x }}
#fn lift[u] : Type[succ u] {{ Type[u] }}
#fn max_identity[u][v] : (a : Type[max u v]) -> (x : a) -> a {{ id[max v u] a x }}
#fn via_lift[u] : (a : lift[u]) -> (x : a) -> a {{ id[u] a x }}
#theorem ok : P {{ #fn proof : P {{ #let f = via_lift[0]; #let t = max_identity[2][1] Type[1] Type[0]; P::p }} }}
"#
    );
    let path = temp.package("logic", &source, "{}");
    check_proofs(&path).unwrap();
    assert!(cli(&path).status.success());
    // Rechecking an instantiated symbolic successor must detect overflow.
    fs::write(
        path.join("src/lib.fe"),
        source.replace("via_lift[0]", "via_lift[18446744073709551615]"),
    )
    .unwrap();
    assert_eq!(
        check_proofs(&path).unwrap_err().kind,
        ProofErrorKind::InvalidProof
    );
    assert!(!cli(&path).status.success());
}

#[test]
fn dependent_kernel_rejects_invalid_equalities_effects_and_recursion() {
    let cases = [
        "#fn local : (x : P) -> P { x } #theorem bad : P { #fn proof : P { #fn local : (x : P) -> P { local x } local P::p } }",
        "#fn proof : (x : P) -> P { x } #theorem bad : P -> P { #fn proof : (x : P) -> P { proof x } }",
        "#theorem bad : P { #fn proof : P { #fn local : (x : P) -> P { x } #fn local : (x : P) -> P { local x } local P::p } }",
        // Same runtime shape, unrelated binding: no equality reflection.
        "#theorem bad : #forall a : Prop[0], #forall b : Prop[0], a -> b { #fn proof : (a : Prop[0]) -> (b : Prop[0]) -> (x : a) -> b { x } }",
        "#theorem bad : P -> Q -> P { #fn proof : (x : P) -> (x : Q) -> P { x } }",
        "#fn id : (a : Prop[0]) -> (x : a) -> a { x } #theorem bad : P { #fn proof : P { id Q P::p } }",
        "#fn bad : Type[0] { Type[0] } #theorem t : P { #fn proof : P { #let x = bad; P::p } }",
        "#fn bad : Type[0] { Prop[0] } #theorem t : P { #fn proof : P { #let x = bad; P::p } }",
        "#fn bad : Type[18446744073709551615] { Type[0] } #theorem t : P { #fn proof : P { #let x = bad; P::p } }",
        "#fn bad[u] : Type[u] { Type[u] } #theorem t : P { #fn proof : P { #let x = bad[0]; P::p } }",
        "#fn id[u][v] : (a : Type[u]) -> (x : a) -> a { x } #fn bad[u][v] : (a : Type[u]) -> (x : a) -> a { id[v][u] a x } #theorem t : P { #fn proof : P { bad[0][0] P P::p } }",
        "#fn bad[u] : Type[u] { Type[succ u] } #theorem t : P { #fn proof : P { #let x = bad[0]; P::p } }",
        "#fn bad : P { bad } #theorem t : P { #fn proof : P { bad } }",
        "#fn a : P { b } #fn b : P { a } #theorem t : P { #fn proof : P { a } }",
        "#fn bad : P #with IO { P::p } #theorem t : P { #fn proof : P { bad } }",
        "#fn bad : P { #loop { #continue; } } #theorem t : P { #fn proof : P { bad } }",
        "#theorem bad : Type[0] { #fn proof : Type[0] { P } }",
        "#theorem bad : P { #fn proof : P { #let x = missing; P::p } }",
        "#theorem bad : P { #fn proof : P { #let x : Q = P::p; P::p } }",
        "#fn bad : (p : P) -> Type[0] { P } #theorem t : P { #fn proof : P { #let x = bad; P::p } }",
        "#fn bad[u][u] : P { P::p } #theorem t : P { #fn proof : P { bad[0][0] } }",
        "#fn bad[u] : Type[max u unknown] { P } #theorem t : P { #fn proof : P { #let x = bad[0]; P::p } }",
    ];
    for (i, source) in cases.iter().enumerate() {
        let temp = Temp::new();
        let path = temp.package("logic", &format!("{PROPS} {source}"), "{}");
        assert!(
            check_proofs(&path).is_err(),
            "accepted invalid case {i}: {source}"
        );
        let output = cli(&path);
        assert!(!output.status.success(), "CLI accepted invalid case {i}");
        assert!(output.stdout.is_empty());
    }
}

#[test]
fn enabled_forms_and_public_kernel_example_are_checked_by_api_and_cli() {
    // These exact inputs used to be unsupported. Keep them as positive cases
    // rather than dropping their coverage when expanding the logical subset.
    let cases = [
        "#theorem ok : #forall x : P, P { #fn proof : (x : P) -> P { x } }",
        "#theorem ok : P { #fn proof : P { #let x = P::p; x } }",
        "#fn helper : P { P::p } #theorem ok : P { #fn proof : P { helper } }",
        "#fn f : Q { missing } #theorem ok : (P -> P) -> P -> P { #fn proof : (f : P -> P) -> (x : P) -> P { f x } }",
        "#fn f : Q { missing } #theorem ok : P { #fn proof : P { #fn f : (x : P) -> P { x } f P::p } }",
        "#theorem levels[u] : (a : Type[u]) -> P -> P { #fn proof : (a : Type[u]) -> (x : P) -> P { x } } #theorem applied : P { #fn proof : P { levels[1] Type[0] P::p } }",
    ];
    for (i, source) in cases.iter().enumerate() {
        let temp = Temp::new();
        let path = temp.package("logic", &format!("{PROPS} {source}"), "{}");
        check_proofs(&path).unwrap_or_else(|e| panic!("case {i}: {e}"));
        assert!(cli(&path).status.success(), "case {i}");
    }
    let example = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/proof-kernel");
    assert_eq!(check_proofs(&example).unwrap().target_theorems().len(), 3);
    assert!(cli(&example).status.success());
}

#[test]
fn proposition_constructor_visibility_is_checked() {
    let temp = Temp::new();
    let root = temp.package(
        "private_ctor",
        "#pub #mod model; #use #package::model::P; #theorem bad : P {#fn proof : P {P::p}}",
        "{}",
    );
    fs::write(root.join("src/model.fe"), "#pub #prop P : Prop[0] { p:P, }").unwrap();
    let err = check_proofs(&root).unwrap_err();
    assert_eq!(err.kind, ProofErrorKind::NameResolution);
    assert!(err.to_string().contains("private proposition constructor"));
    fs::write(
        root.join("src/model.fe"),
        "#pub #prop P : Prop[0] { #pub p:P, }",
    )
    .unwrap();
    check_proofs(&root).unwrap();
}

const NAT_EQ: &str = r#"
#type Nat : Type[0] { zero : Nat, succ : Nat -> Nat, }
#prop Eq[u] : (a : Type[u]) -> a -> a -> Prop[0] {
    refl : (a : Type[u]) -> (x : a) -> Eq[u] a x x,
}
#prop True : Prop[0] { yes : True, }
"#;
fn induction_case(source: &str) -> (Temp, PathBuf) {
    let temp = Temp::new();
    let p = temp.package("induction", &format!("{NAT_EQ} {source}"), "{}");
    (temp, p)
}
#[test]
fn standard_nat_addition_theorems_are_checked_by_api_and_cli() {
    let package = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../std/std_math");
    let report = check_proofs(&package).unwrap();
    assert_eq!(
        report.target_theorems(),
        [
            "std_math::math::eq::eq::eq_congr",
            "std_math::math::eq::eq::eq_sym",
            "std_math::math::eq::eq::eq_trans",
            "std_math::math::eq::eq::eq_transport",
            "std_math::math::list::list::append_assoc",
            "std_math::math::list::list::append_length",
            "std_math::math::list::list::append_nil",
            "std_math::math::list::list::length_owner",
            "std_math::math::list::list::reverse_append",
            "std_math::math::list::list::reverse_length",
            "std_math::math::list::list::reverse_reverse",
            "std_math::math::nat::nat_add::nat_add_assoc",
            "std_math::math::nat::nat_add::nat_add_comm",
            "std_math::math::nat::nat_add::nat_add_x_succ_y_eq_succ_add_x_y",
            "std_math::math::nat::nat_add::nat_add_x_zero_eq_x",
            "std_math::math::nat::nat_add::nat_add_zero_x_eq_x",
        ]
    );
    let output = cli(&package);
    assert!(output.status.success(), "{output:?}");
    assert!(!package.join(".neco").exists());
}
#[test]
fn inductive_constructors_iota_aliases_and_structural_recursion() {
    let cases = [
        "#prop R : Prop[0] { r : True -> R, } #theorem t : R {#fn proof : R { R::r True::yes }}",
        "#fn id : (x : Nat) -> Nat {#match x {Nat::zero => Nat::zero, Nat::succ p => Nat::succ (id p),}} #theorem t : Eq[0] Nat (id (Nat::succ Nat::zero)) (Nat::succ Nat::zero) {#fn proof : Eq[0] Nat (id (Nat::succ Nat::zero)) (Nat::succ Nat::zero) {Eq[0]::refl Nat (Nat::succ Nat::zero)}}",
        "#fn id : (x : Nat) -> Nat {#let y=x; #match y {Nat::zero => Nat::zero, Nat::succ p => {#let q=p; Nat::succ (id q)}}} #theorem t : Eq[0] Nat (id Nat::zero) Nat::zero {#fn proof : Eq[0] Nat (id Nat::zero) Nat::zero {Eq[0]::refl Nat Nat::zero}}",
        // Structural argument is second, and an unrelated argument is threaded.
        "#fn id : (y : Nat) -> (x : Nat) -> Nat {#match x {Nat::zero => y, Nat::succ p => id y p,}} #theorem t : Eq[0] Nat (id Nat::zero (Nat::succ Nat::zero)) Nat::zero {#fn proof : Eq[0] Nat (id Nat::zero (Nat::succ Nat::zero)) Nat::zero {Eq[0]::refl Nat Nat::zero}}",
        "#type List : (a : Type[0]) -> Type[0] {nil : (a : Type[0]) -> List a, cons : (a : Type[0]) -> a -> List a -> List a,} #fn last : (a : Type[0]) -> (fallback : a) -> (xs : List a) -> a {#match xs {List::nil => fallback, List::cons x tail => last a x tail,}} #theorem t : Eq[0] Nat (last Nat Nat::zero (List::cons Nat (Nat::succ Nat::zero) (List::nil Nat))) (Nat::succ Nat::zero) {#fn proof : Eq[0] Nat (last Nat Nat::zero (List::cons Nat (Nat::succ Nat::zero) (List::nil Nat))) (Nat::succ Nat::zero) {Eq[0]::refl Nat (Nat::succ Nat::zero)}}",
    ];
    for (i, source) in cases.iter().enumerate() {
        let (_temp, p) = induction_case(source);
        check_proofs(&p).unwrap_or_else(|e| panic!("case {i}: {e}"));
        let out = cli(&p);
        assert!(out.status.success(), "case {i}: {out:?}");
    }
}
#[test]
fn invalid_inductive_declarations_and_non_total_definitions_are_rejected() {
    let use_bad = "#theorem t : True {#fn proof : True {#let ignored=bad; True::yes}}";
    let cases = [
        "#type Bad : Type[0] {c : (Bad -> Nat) -> Bad,} #fn bad : Bad {missing}",
        "#fn hidden : Type[0] {Bad -> Nat} #type Bad : Type[0] {c : hidden -> Bad,} #fn bad : Bad {missing}",
        "#type Bad : Type[0] {c : (Other Nat::zero) -> Bad,} #type Other : Bad -> Type[0] {} #fn bad : Bad {missing}",
        "#type Bad : Type[0] {c : Type[0] -> Bad,} #fn bad : Bad {missing}",
        "#type Bad : Bad {} #fn bad : Bad {missing}",
        "#type Bad : (a : Type[0]) -> Type[0] {c : (a : Type[0]) -> Bad Nat,} #fn bad : Bad Nat {missing}",
        "#type Bad : Type[0] {c : Nat,} #fn bad : Bad {missing}",
        "#type Bad : Type[0] {c : Other -> Bad,} #type Other : Type[0] {d : Bad -> Other,} #fn bad : Bad {missing}",
        "#type Bad[u] : Type[u] {c : Bad[0],} #fn bad : Bad[0] {missing}",
        "#fn bad : (x : Nat) -> Nat {bad x}",
        "#fn bad : (x : Nat) -> Nat {bad (Nat::succ x)}",
        "#fn bad : (x : Nat) -> Nat {#match x {Nat::zero => Nat::zero, Nat::succ p => bad x,}}",
        "#fn bad : (x : Nat) -> (y : Nat) -> Nat {#match x {Nat::zero => y, Nat::succ p => bad y x,}}",
        "#fn bad : (x : Nat) -> Nat {#match x {Nat::zero => Nat::zero,}}",
        "#fn bad : (x : Nat) -> Nat {#match x {Nat::zero => Nat::zero, Nat::zero => Nat::zero,}}",
        "#fn bad : (x : Nat) -> Nat {#match x {Nat::zero => True::yes, Nat::succ p => Nat::zero,}}",
        "#fn bad : (x : Nat) -> Nat {other x} #fn other : (x : Nat) -> Nat {bad x}",
        "#fn bad : (x : Nat) -> Nat #with IO {x}",
        "#fn bad : (x : Nat) -> Nat {#loop {#continue;}}",
    ];
    for (i, source) in cases.iter().enumerate() {
        let (_temp, p) = induction_case(&format!("{source} {use_bad}"));
        let err = check_proofs(&p).unwrap_err();
        // These cases must fail while checking the declaration/body, before the
        // deliberately absent constructor witness can be looked up.
        assert!(
            err.kind != ProofErrorKind::NameResolution,
            "case {i}: {err}"
        );
        let out = cli(&p);
        assert!(!out.status.success(), "case {i}: {out:?}");
        assert!(out.stdout.is_empty());
        assert!(!p.join(".neco").exists());
    }
}
#[test]
fn explicit_indexed_elimination_checks_motives_and_prop_boundary() {
    let setup = r#"
#fn motive : (x : Nat) -> (y : Nat) -> (e : Eq[0] Nat x y) -> Prop[0] { Eq[0] Nat (Nat::succ x) (Nat::succ y) }
#fn branch : (x : Nat) -> Eq[0] Nat (Nat::succ x) (Nat::succ x) {Eq[0]::refl Nat (Nat::succ x)}
#theorem t : Eq[0] Nat (Nat::succ Nat::zero) (Nat::succ Nat::zero) {
#fn proof : Eq[0] Nat (Nat::succ Nat::zero) (Nat::succ Nat::zero) {proof_eliminate motive (Eq[0]::refl Nat Nat::zero) branch}}
"#;
    let (_temp, p) = induction_case(setup);
    check_proofs(&p).unwrap();
    assert!(cli(&p).status.success());
    for source in [
        setup.replace("proof_eliminate motive", "proof_eliminate branch"),
        setup.replace(
            "Nat::succ x) (Nat::succ x) {Eq",
            "Nat::succ x) Nat::zero {Eq",
        ),
        setup.replace("Nat::zero) branch", "Nat::zero)"),
    ] {
        let (_temp, p) = induction_case(&source);
        assert!(check_proofs(&p).is_err());
        let out = cli(&p);
        assert!(!out.status.success());
        assert!(out.stdout.is_empty());
    }
    // A one-constructor proposition with data is not equality and cannot be
    // used to recover that data into Type, even with a constant motive.
    let forbidden = r#"#prop Box : Prop[0] {box : Nat -> Box,}
#fn motive : (b : Box) -> Type[0] {Nat}
#fn branch : (x : Nat) -> Nat {x}
#fn recover : (b : Box) -> Nat {proof_eliminate motive b branch}
#theorem t : True {#fn proof : True {#let x=recover (Box::box Nat::zero); True::yes}}"#;
    let (_temp, p) = induction_case(forbidden);
    let err = check_proofs(&p).unwrap_err();
    assert!(err.message.contains("Prop elimination"), "{err}");
    assert!(!cli(&p).status.success());
}

#[test]
fn equality_transport_into_type_uses_checked_reflexive_shape() {
    let source = r#"
#fn motive : (a : Type[0]) -> (b : Type[0]) -> (e : Eq[1] Type[0] a b) -> Type[0] { a -> b }
#fn branch : (a : Type[0]) -> (x : a) -> a {x}
#fn cast : (e : Eq[1] Type[0] Nat Nat) -> (x : Nat) -> Nat {
    #let f : Nat -> Nat = proof_eliminate motive e branch;
    f x
}
#theorem t : Eq[0] Nat (cast (Eq[1]::refl Type[0] Nat) Nat::zero) Nat::zero {
    #fn proof : Eq[0] Nat (cast (Eq[1]::refl Type[0] Nat) Nat::zero) Nat::zero {Eq[0]::refl Nat Nat::zero}
}"#;
    let (_temp, p) = induction_case(source);
    check_proofs(&p).unwrap();
    let out = cli(&p);
    assert!(out.status.success(), "{out:?}");
    // Changing the indexed family while retaining the spelling cannot grant
    // equality's singleton elimination rule.
    let changed = source.replace("Eq[1] Type[0] a b", "FalseEq Type[0] a b");
    let (_temp, p) = induction_case(&format!(
        "#prop FalseEq : (a : Type[1]) -> a -> a -> Prop[0] {{refl : (a : Type[1]) -> (x : a) -> (y : a) -> FalseEq a x y,}} {changed}"
    ));
    assert!(check_proofs(&p).is_err());
    assert!(!cli(&p).status.success());
}

#[test]
fn mutations_of_the_actual_standard_addition_and_proofs_fail() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../std/std_math/src/math");
    let eq = fs::read_to_string(root.join("eq/eq.fe")).unwrap();
    let nat = fs::read_to_string(root.join("nat/nat.fe")).unwrap();
    let add = fs::read_to_string(root.join("nat/nat_add.fe"))
        .unwrap()
        .lines()
        .filter(|l| !l.starts_with("#use "))
        .collect::<Vec<_>>()
        .join("\n");
    let original = format!("{eq} {nat} {add}");
    let temp = Temp::new();
    let p = temp.package("standard_mutation", &original, "{}");
    assert_eq!(check_proofs(&p).unwrap().target_theorems().len(), 9);
    let mutations = [
        ("Nat::zero => y", "Nat::zero => Nat::zero"),
        ("Nat::succ (nat_add p y)", "nat_add p y"),
        ("Eq[0]::eq_refl Nat x", "Eq[0]::eq_refl Nat Nat::zero"),
        ("proof p;", "proof x;"),
        (
            "eq_congr[0][0] Nat Nat Nat::succ (nat_add p Nat::zero) p s",
            "eq_congr[0][0] Nat Nat Nat::succ p (nat_add p Nat::zero) s",
        ),
    ];
    for (before, after) in mutations {
        assert!(original.contains(before), "stale mutation: {before}");
        fs::write(p.join("src/lib.fe"), original.replace(before, after)).unwrap();
        assert!(
            check_proofs(&p).is_err(),
            "accepted mutation {before} -> {after}"
        );
        let out = cli(&p);
        assert!(!out.status.success());
        assert!(out.stdout.is_empty());
        assert!(!p.join(".neco").exists());
    }
    fs::write(p.join("src/lib.fe"), original).unwrap();
    check_proofs(&p).unwrap();
    assert!(cli(&p).status.success());
}

#[test]
fn indexed_family_elimination_preserves_constructor_declaration_order() {
    let source = r#"
#type Fin : Nat -> Type[0] {
    zero : (n : Nat) -> Fin (Nat::succ n),
    successor : (n : Nat) -> Fin n -> Fin (Nat::succ n),
}
#fn motive : (n : Nat) -> (f : Fin n) -> Type[0] {Nat}
#fn first : (n : Nat) -> Nat {Nat::zero}
#fn second : (n : Nat) -> (f : Fin n) -> Nat {Nat::succ Nat::zero}
#fn index : (n : Nat) -> (f : Fin n) -> Nat {proof_eliminate motive f first second}
#theorem t : Eq[0] Nat (index (Nat::succ Nat::zero) (Fin::zero Nat::zero)) Nat::zero {
#fn proof : Eq[0] Nat (index (Nat::succ Nat::zero) (Fin::zero Nat::zero)) Nat::zero {Eq[0]::refl Nat Nat::zero}}
"#;
    let (_temp, p) = induction_case(source);
    check_proofs(&p).unwrap();
    assert!(cli(&p).status.success());
    for invalid in [
        source.replace("motive f first second", "motive f second first"),
        source.replace("Fin::zero Nat::zero", "Fin::zero True::yes"),
    ] {
        fs::write(p.join("src/lib.fe"), format!("{NAT_EQ} {invalid}")).unwrap();
        assert!(check_proofs(&p).is_err());
        assert!(!cli(&p).status.success());
    }
}

#[test]
fn recursive_family_and_function_universes_are_instantiated_consistently() {
    let source = r#"
#type List[u] : (a : Type[u]) -> Type[u] {
    nil : (a : Type[u]) -> List[u] a,
    cons : (a : Type[u]) -> a -> List[u] a -> List[u] a,
}
#fn last[u] : (a : Type[u]) -> (fallback : a) -> (xs : List[u] a) -> a {
    #match xs {List::nil => fallback, List::cons x tail => last[u] a x tail,}
}
#theorem t : Eq[0] Nat (last[0] Nat Nat::zero (List[0]::nil Nat)) Nat::zero {
#fn proof : Eq[0] Nat (last[0] Nat Nat::zero (List[0]::nil Nat)) Nat::zero {Eq[0]::refl Nat Nat::zero}}
"#;
    let (_temp, p) = induction_case(source);
    check_proofs(&p).unwrap();
    assert!(cli(&p).status.success());
    fs::write(
        p.join("src/lib.fe"),
        format!(
            "{NAT_EQ} {}",
            source.replace("last[u] a x tail", "last[succ u] a x tail")
        ),
    )
    .unwrap();
    let err = check_proofs(&p).unwrap_err();
    assert!(err.message.contains("polymorphic recursion"), "{err}");
    assert!(!cli(&p).status.success());
}

#[test]
fn verified_list_functions_and_general_length_proofs_use_checked_bodies() {
    let example = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/verified-list");
    let expected = [
        "verified-list::add_one",
        "verified-list::append_length",
        "verified-list::empty_example",
        "verified-list::reverse_length",
        "verified-list::singleton_example",
    ];
    assert_eq!(check_proofs(&example).unwrap().target_theorems(), expected);
    assert!(cli(&example).status.success());
    let original = fs::read_to_string(example.join("src/lib.fe")).unwrap();
    let temp = Temp::new();
    let package = temp.package("verified-list", &original, "{}");
    // Keep the theorem statements and proof terms while changing their actual
    // referenced definitions. No cached success may survive these edits.
    for (before, after, kind) in [
        (
            "append a (reverse a tail) (List::cons a x (List::nil a))",
            "reverse a tail",
            ProofErrorKind::InvalidProof,
        ),
        (
            "Nat::succ p => congruence (add p (Nat::succ Nat::zero)) (Nat::succ p) (proof p)",
            "Nat::succ p => Eq::refl Nat (Nat::succ p)",
            ProofErrorKind::InvalidProof,
        ),
        (
            "List::nil => ys",
            "List::nil => unchecked a ys",
            ProofErrorKind::NameResolution,
        ),
    ] {
        assert!(original.contains(before), "stale mutation {before}");
        fs::write(package.join("src/lib.fe"), original.replace(before, after)).unwrap();
        assert_eq!(check_proofs(&package).unwrap_err().kind, kind);
        let output = cli(&package);
        assert!(!output.status.success());
        assert!(output.stdout.is_empty());
        assert!(!package.join(".neco").exists());
    }
    // Merely declaring a helper does not certify it: a referenced non-total
    // body must be rejected before it can unfold in a theorem.
    let non_total = original.replace("List::nil => ys", "List::nil => unchecked a ys");
    fs::write(package.join("src/lib.fe"), format!(
        "{non_total}\n#fn unchecked : (a : Type[0]) -> (xs : List a) -> List a {{ #loop {{ #continue; }} }}"
    )).unwrap();
    assert_eq!(
        check_proofs(&package).unwrap_err().kind,
        ProofErrorKind::UnsupportedForm
    );
    let output = cli(&package);
    assert!(!output.status.success());
    assert!(output.stdout.is_empty());
    assert!(!package.join(".neco").exists());
    // A same-spelled function in another module has its own checked body.
    fs::write(package.join("src/other.fe"),
        "#use #package::List; #pub #fn reverse : (a : Type[0]) -> (xs : List a) -> List a { List::nil a }").unwrap();
    let substituted = original.replace("length a (reverse a xs)", "length a (other::reverse a xs)");
    fs::write(
        package.join("src/lib.fe"),
        format!("#pub #mod other;\n{substituted}"),
    )
    .unwrap();
    let error = check_proofs(&package).unwrap_err();
    assert_eq!(error.kind, ProofErrorKind::InvalidProof, "{error}");
    let output = cli(&package);
    assert!(!output.status.success());
    assert!(output.stdout.is_empty());
    fs::remove_file(package.join("src/other.fe")).unwrap();
    fs::write(package.join("src/lib.fe"), original).unwrap();
    assert_eq!(check_proofs(&package).unwrap().target_theorems(), expected);
    assert!(cli(&package).status.success());
}

#[test]
fn normal_compilation_checks_proofs_before_publication_and_execution() {
    let temp = Temp::new();
    for mode in ["kernel-start", "libc-start"] {
        let root = temp.0.join(mode);
        fs::create_dir_all(root.join("src")).unwrap();
        fs::write(root.join("neco-package.json"), format!(r#"{{"name":"runtime","felis-bin-entrypoints":["src/main.fe"],"felis-test-entrypoints":["src/main.fe"],"native-link-mode":"{mode}"}}"# )).unwrap();
        let source = format!(
            "{PROPS}\n#theorem valid : P {{ #fn proof : P {{ P::p }} }}\n#entrypoint main; #fn main : () {{ () }}"
        );
        let path = root.join("src/main.fe");
        fs::write(&path, &source).unwrap();
        let elf = root.join("api-elf");
        neco_rs::compile_path_to_elf(&root, &elf).unwrap();
        assert!(Command::new(&elf).status().unwrap().success());
        for command in ["build", "run", "test"] {
            let result = Command::new(env!("CARGO_BIN_EXE_neco-rs"))
                .arg(command)
                .arg(&root)
                .output()
                .unwrap();
            assert!(result.status.success(), "{command}: {result:?}");
        }
        // A later compilation must inspect the changed helper/proof snapshot.
        fs::write(
            &path,
            source.replace("#fn proof : P { P::p }", "#fn proof : P { missing }"),
        )
        .unwrap();
        fs::write(&elf, b"old output").unwrap();
        let error = neco_rs::compile_path_to_elf(&root, &elf)
            .unwrap_err()
            .to_string();
        assert!(error.contains("proof checking"), "{error}");
        assert!(error.contains("runtime::valid"), "{error}");
        assert!(error.contains("main.fe:"), "{error}");
        assert_eq!(fs::read(&elf).unwrap(), b"old output");
        // A stale executable that fails if launched must never be used.
        let old = root.join(".neco/main");
        fs::write(&old, b"stale executable must not run").unwrap();
        for command in ["build", "run", "test"] {
            let result = Command::new(env!("CARGO_BIN_EXE_neco-rs"))
                .arg(command)
                .arg(&root)
                .output()
                .unwrap();
            assert!(!result.status.success(), "{command}: {result:?}");
            assert!(
                String::from_utf8_lossy(&result.stderr).contains("proof checking"),
                "{result:?}"
            );
        }
        assert_eq!(fs::read(&old).unwrap(), b"stale executable must not run");
    }
}

#[test]
fn normal_compilation_rejects_unused_modules_dependencies_and_nested_proofs() {
    let temp = Temp::new();
    fs::write(
        temp.0.join("neco-package.json"),
        r#"{"workspace":{"members":["base","consumer","unselected"]}}"#,
    )
    .unwrap();
    let base = temp.package("base", PROPS, "{}");
    temp.package(
        "unselected",
        "#theorem bad : Missing { #fn proof : Missing { missing } }",
        "{}",
    );
    let consumer = temp.package(
        "consumer",
        "#entrypoint main; #fn main : () { () }",
        r#"{"base":{"workspace":true}}"#,
    );
    fs::write(consumer.join("neco-package.json"), r#"{"name":"consumer","felis-bin-entrypoints":["src/lib.fe"],"dependencies":{"base":{"workspace":true}}}"#).unwrap();
    let output = consumer.join("output");
    neco_rs::compile_path_to_elf(&consumer, &output).unwrap();
    for invalid in [
        "#theorem unused : P { #fn proof : P { missing } }",
        "#theorem t : P { #fn proof : P { P::p } } #theorem t : P { #fn proof : P { P::p } }",
        "#fn container : () { #theorem nested : P { #fn proof : P { P::p } } () }",
        "#fn spin : (p : P) -> P { spin p } #theorem t : P { #fn proof : P { spin P::p } }",
    ] {
        fs::write(base.join("src/lib.fe"), format!("{PROPS}\n{invalid}")).unwrap();
        fs::remove_file(&output).unwrap();
        let error = neco_rs::compile_path_to_elf(&consumer, &output)
            .unwrap_err()
            .to_string();
        assert!(error.contains("proof checking"), "{error}");
        assert!(!output.exists());
        fs::write(base.join("src/lib.fe"), PROPS).unwrap();
        neco_rs::compile_path_to_elf(&consumer, &output).unwrap();
    }
    fs::write(base.join("src/lib.fe"), format!("{PROPS}\n#mod unused;")).unwrap();
    fs::write(
        base.join("src/unused.fe"),
        "#theorem bad : Missing { #fn proof : Missing { missing } }",
    )
    .unwrap();
    assert!(
        neco_rs::compile_path_to_elf(&consumer, &output)
            .unwrap_err()
            .to_string()
            .contains("proof checking")
    );
}

#[test]
fn proof_failure_prevents_ptx_and_sidecar_publication() {
    let temp = Temp::new();
    let package = temp.package("ptx-proof", "", "{}");
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"ptx-proof","felis-bin-entrypoints":["src/lib.fe"]}"#,
    )
    .unwrap();
    let source = format!(
        "{PROPS}\n#theorem t : P {{ #fn proof : P {{ P::p }} }}\n#use std_core::ptx::PTX; #fn kernel : (n : i32) -> () #with PTX {{ () }} #compile_ptx kernel #to code; #entrypoint main; #fn main : () {{ () }}"
    );
    let input = package.join("src/lib.fe");
    fs::write(&input, &source).unwrap();
    let elf = package.join("out");
    let map = package.join("map.json");
    neco_rs::compile_path_to_elf_with_source_map(&package, &elf, &map).unwrap();
    let ptx = package.join(".neco/kernel.ptx");
    assert!(ptx.exists());
    fs::remove_file(&elf).unwrap();
    fs::remove_file(&map).unwrap();
    fs::remove_file(&ptx).unwrap();
    fs::write(
        &input,
        source.replace("#fn proof : P { P::p }", "#fn proof : P { missing }"),
    )
    .unwrap();
    assert!(
        neco_rs::compile_path_to_elf_with_source_map(&package, &elf, &map)
            .unwrap_err()
            .to_string()
            .contains("proof checking")
    );
    assert!(!elf.exists() && !map.exists() && !ptx.exists());
}
