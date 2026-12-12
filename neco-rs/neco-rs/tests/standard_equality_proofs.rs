//! Public standard Eq/Nat proof API: symbolic clients and negative boundaries.
use neco_rs::proofs::{ProofErrorKind, check_proofs};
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
fn cli(command: &str, package: &Path) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_neco-rs"))
        .arg(command)
        .arg(package)
        .output()
        .unwrap()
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
struct Fixture(PathBuf);
impl Fixture {
    fn new() -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let dir = std::env::temp_dir().join(format!(
            "felis-standard-equality-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&dir).unwrap();
        fs::write(
            dir.join("neco-package.json"),
            r#"{"workspace":{"members":["std_math","std_core","consumer"]}}"#,
        )
        .unwrap();
        for name in ["std_math", "std_core"] {
            let source = root().join("std").join(name);
            let dest = dir.join(name);
            copy_tree(&source.join("src"), &dest.join("src"));
            fs::copy(
                source.join("neco-package.json"),
                dest.join("neco-package.json"),
            )
            .unwrap();
        }
        fs::create_dir_all(dir.join("consumer/src")).unwrap();
        fs::write(dir.join("consumer/neco-package.json"), r#"{"name":"consumer","felis-lib-entrypoint":"src/lib.fe","dependencies":{"std_math":{"workspace":true}}}"#).unwrap();
        Self(dir)
    }
    fn package(&self) -> PathBuf {
        self.0.join("consumer")
    }
    fn source(&self, source: &str) {
        fs::write(self.package().join("src/lib.fe"), source).unwrap();
    }
    fn reject(&self) {
        let err = check_proofs(&self.package()).unwrap_err();
        assert!(
            matches!(
                err.kind,
                ProofErrorKind::InvalidProof
                    | ProofErrorKind::NameResolution
                    | ProofErrorKind::UnsupportedForm
            ),
            "{err}"
        );
        let out = cli("check-proofs", &self.package());
        assert!(!out.status.success(), "{out:?}");
        assert!(out.stdout.is_empty(), "{out:?}");
        assert!(!self.package().join(".neco").exists());
    }
}
impl Drop for Fixture {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
fn example() -> String {
    fs::read_to_string(root().join("std/std_math/examples/equality/src/lib.fe")).unwrap()
}

#[test]
fn public_standard_equality_example_checks_symbolic_universes_and_nat_laws() {
    let package = root().join("std/std_math/examples/equality");
    let report = check_proofs(&package).unwrap();
    assert_eq!(
        report.target_theorems(),
        [
            "standard-equality-example::congruent",
            "standard-equality-example::replace_right_addend",
            "standard-equality-example::rotate_sum",
            "standard-equality-example::symmetric",
            "standard-equality-example::transitive",
            "standard-equality-example::transported",
            "standard-equality-example::types_symmetric",
        ]
    );
    assert_eq!(
        report.dependency_theorems(),
        [
            "std_math::math::eq::eq::eq_congr",
            "std_math::math::eq::eq::eq_sym",
            "std_math::math::eq::eq::eq_trans",
            "std_math::math::eq::eq::eq_transport",
            "std_math::math::nat::nat_add::nat_add_assoc",
            "std_math::math::nat::nat_add::nat_add_comm",
            "std_math::math::nat::nat_add::nat_add_x_succ_y_eq_succ_add_x_y",
            "std_math::math::nat::nat_add::nat_add_x_zero_eq_x",
        ]
    );
    let out = cli("check-proofs", &package);
    assert!(out.status.success(), "{out:?}");
}

#[test]
fn public_helpers_reject_wrong_endpoints_middle_function_family_and_universe() {
    let f = Fixture::new();
    let original = example();
    f.source(&original);
    assert_eq!(
        check_proofs(&f.package()).unwrap().target_theorems().len(),
        7
    );
    for (before, after) in [
        ("eq_sym[u] a x y e", "eq_sym[u] a y x e"),
        ("eq_trans[u] a x y z e f", "eq_trans[u] a x x z e f"),
        ("eq_congr[u][v] a b f x y e", "eq_congr[u][v] a b f y x e"),
        ("eq_congr[u][v] a b f x y e", "eq_congr[u][u] a a f x y e"),
        (
            "eq_transport[u] a family x y e px",
            "eq_transport[u] a family y x e px",
        ),
        ("eq_sym[1] Type[0] a b e", "eq_sym[0] Type[0] a b e"),
    ] {
        assert!(original.contains(before), "stale mutation: {before}");
        f.source(&original.replace(before, after));
        f.reject();
    }
    // Two functions / families of the same kind still have distinct values.
    for (binder, call, wrong) in [
        (
            "(f : a -> b) ->",
            "eq_congr[u][v] a b f x y e",
            "eq_congr[u][v] a b g x y e",
        ),
        (
            "(family : a -> Prop[0]) ->",
            "eq_transport[u] a family x y e px",
            "eq_transport[u] a other x y e px",
        ),
    ] {
        let extra = if binder.starts_with("(f :") {
            "(g : a -> b) ->"
        } else {
            "(other : a -> Prop[0]) ->"
        };
        let extended = original.replace(binder, &format!("{binder} {extra}"));
        f.source(&extended);
        assert!(check_proofs(&f.package()).is_ok());
        f.source(&extended.replace(call, wrong));
        f.reject();
    }
    // A separately declared same-spelled Eq is never the standard identity.
    fs::write(f.package().join("src/other.fe"), "#pub #prop Eq[u] : (a : Type[u]) -> a -> a -> Prop[0] { #pub eq_refl : (a : Type[u]) -> (x : a) -> Eq[u] a x x, }").unwrap();
    f.source(&format!(
        "#pub #mod other;\n{}",
        original.replace(
            "#use std_math::math::eq::eq::Eq;",
            "#use #package::other::Eq;"
        )
    ));
    f.reject();
    f.source(&original);
    assert!(check_proofs(&f.package()).is_ok());
    assert!(cli("check-proofs", &f.package()).status.success());
}

#[test]
fn referenced_standard_helpers_and_nat_proofs_are_rechecked_after_mutation() {
    let f = Fixture::new();
    f.source(&example());
    for (relative, before, after) in [
        ("eq/eq.fe", "proof_eliminate motive e branch", "branch x"),
        (
            "nat/nat_add.fe",
            "(nat_add p (nat_add y z)) (proof p y z)",
            "(nat_add p (nat_add y z)) (proof x y z)",
        ),
        (
            "nat/nat_add.fe",
            "(nat_add y (Nat::succ p)) step right",
            "(nat_add y (Nat::succ p)) right step",
        ),
        (
            "nat/nat_add.fe",
            "(nat_add y (Nat::succ p)) step right",
            "(nat_add y (Nat::succ p)) step missing_helper",
        ),
    ] {
        let path = f.0.join("std_math/src/math").join(relative);
        let original = fs::read_to_string(&path).unwrap();
        assert!(original.contains(before), "stale mutation: {before}");
        fs::write(&path, original.replace(before, after)).unwrap();
        f.reject();
        fs::write(path, original).unwrap();
        assert!(check_proofs(&f.package()).is_ok());
    }
}

// Load the actual declarations in one package to isolate build's proof gate
// from the separate standard Nat runtime-import/lowering limitation.
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn normal_build_rejects_invalid_standard_proofs_without_publishing_artifacts() {
    let f = Fixture::new();
    fs::write(
        f.package().join("neco-package.json"),
        r#"{"name":"consumer","felis-bin-entrypoints":["src/lib.fe"]}"#,
    )
    .unwrap();
    std::os::unix::fs::symlink(root().join("std"), f.0.join("std")).unwrap();
    let math = root().join("std/std_math/src/math");
    let original = ["eq/eq.fe", "nat/nat.fe", "nat/nat_add.fe"]
        .into_iter()
        .map(|p| fs::read_to_string(math.join(p)).unwrap())
        .collect::<Vec<_>>()
        .join("\n")
        .lines()
        .filter(|l| !l.starts_with("#use "))
        .collect::<Vec<_>>()
        .join("\n")
        + "\n#entrypoint main; #fn main : () #with IO { () }\n";
    f.source(&original);
    let api = f.0.join("api.elf");
    let api_map = f.0.join("api.json");
    let output = f.0.join("cli.elf");
    let output_map = f.0.join("cli.json");
    let build = || {
        Command::new(env!("CARGO_BIN_EXE_neco-rs"))
            .arg("build")
            .arg(f.package())
            .arg("--output")
            .arg(&output)
            .arg("--source-map")
            .arg(&output_map)
            .output()
            .unwrap()
    };
    neco_rs::compile_path_to_elf_with_source_map(&f.package(), &api, &api_map).unwrap();
    let valid = build();
    assert!(valid.status.success(), "{valid:?}");
    assert_eq!(fs::read(&api).unwrap(), fs::read(&output).unwrap());
    assert_eq!(Command::new(&output).status().unwrap().code(), Some(0));
    let paths = [&api, &api_map, &output, &output_map];
    let old = paths.map(|p| fs::read(p).unwrap());
    for (before, after) in [
        ("Eq[u] a r l\n", "Eq[u] a l r\n"),
        ("result e", "branch x e"),
        ("Eq[v] b (f l) (f r)\n", "Eq[v] b (f l) (f l)\n"),
        ("result px", "px"),
        (
            "(nat_add p (nat_add y z)) (proof p y z)",
            "(nat_add p (nat_add y z)) (proof x y z)",
        ),
        (
            "(nat_add y (Nat::succ p)) step right",
            "(nat_add y (Nat::succ p)) right step",
        ),
    ] {
        assert!(original.contains(before), "stale mutation: {before}");
        f.source(&original.replace(before, after));
        assert!(check_proofs(&f.package()).is_err());
        let error = neco_rs::compile_path_to_elf_with_source_map(&f.package(), &api, &api_map)
            .unwrap_err()
            .to_string();
        assert!(error.contains("proof"), "unexpected build failure: {error}");
        let out = build();
        assert!(!out.status.success(), "{out:?}");
        assert!(
            String::from_utf8_lossy(&out.stderr).contains("proof"),
            "{out:?}"
        );
        for (p, bytes) in paths.iter().zip(&old) {
            assert_eq!(&fs::read(p).unwrap(), bytes, "modified {}", p.display());
        }
        let fresh = f.0.join("fresh.elf");
        let fresh_map = f.0.join("fresh.json");
        assert!(
            neco_rs::compile_path_to_elf_with_source_map(&f.package(), &fresh, &fresh_map).is_err()
        );
        assert!(!fresh.exists() && !fresh_map.exists());
    }
    f.source(&original);
    assert!(check_proofs(&f.package()).is_ok());
    assert!(build().status.success());
}
