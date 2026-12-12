//! Finite CPU data/pattern contracts through API and an actual CLI process.
#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use std::{
    fs,
    path::PathBuf,
    process::Command,
    sync::atomic::{AtomicUsize, Ordering},
};

struct Fixture(PathBuf);
impl Fixture {
    fn new(mode: &str) -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let dir = std::env::temp_dir().join(format!(
            "felis-data-pattern-{}-{}",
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
        // Each fixture uses a byte-checked private CLI copy, never a relink target.
        let compiler = std::env::var_os("FELIS_CONFORMANCE_COMPILER")
            .map(PathBuf::from)
            .unwrap_or_else(|| PathBuf::from(env!("CARGO_BIN_EXE_neco-rs")));
        let bytes = fs::read(&compiler).unwrap();
        fs::copy(&compiler, dir.join("compiler")).unwrap();
        assert_eq!(bytes, fs::read(&compiler).unwrap());
        assert_eq!(bytes, fs::read(dir.join("compiler")).unwrap());
        let mut permissions = fs::metadata(dir.join("compiler")).unwrap().permissions();
        permissions.set_readonly(true);
        fs::set_permissions(dir.join("compiler"), permissions).unwrap();
        Self(dir)
    }
    fn source(&self, source: &str) {
        fs::write(self.0.join("app/main.fe"), source).unwrap();
    }
    fn paths(&self) -> Vec<PathBuf> {
        ["api", "api.json", "cli", "cli.json", "app/.neco/kernel.ptx"]
            .map(|p| self.0.join(p))
            .into()
    }
    fn snapshot(&self) -> Vec<Vec<u8>> {
        self.paths().iter().map(|p| fs::read(p).unwrap()).collect()
    }
    fn cli(&self) -> std::process::Output {
        Command::new(self.0.join("compiler"))
            .arg("build")
            .arg(self.0.join("app"))
            .arg("--output")
            .arg(self.0.join("cli"))
            .arg("--source-map")
            .arg(self.0.join("cli.json"))
            .output()
            .unwrap()
    }
    fn runs(&self, code: i32, stdout: &[u8]) -> Vec<Vec<u8>> {
        neco_rs::compile_path_to_elf_with_source_map(
            &self.0.join("app"),
            &self.0.join("api"),
            &self.0.join("api.json"),
        )
        .unwrap_or_else(|e| panic!("{e}"));
        let result = self.cli();
        assert!(result.status.success(), "{result:?}");
        for name in ["api", "cli"] {
            let out = Command::new(self.0.join(name)).output().unwrap();
            assert_eq!(out.status.code(), Some(code), "{out:?}");
            assert_eq!(out.stdout, stdout, "{out:?}");
            assert!(out.stderr.is_empty(), "{out:?}");
        }
        let files = self.snapshot();
        assert_eq!(files[0], files[2]);
        assert_eq!(files[1], files[3]);
        assert!(String::from_utf8_lossy(&files[4]).contains(".entry kernel"));
        files
    }
    fn owner_resources(&self) {
        self.owner_resources_with_allocations(1);
    }
    fn owner_resources_with_allocations(&self, allocations: usize) {
        let trace = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("../../tests/testcases/owned-memory/trace.py");
        for binary in ["api", "cli"] {
            let out = Command::new("python3")
                .arg(&trace)
                .arg(self.0.join(binary))
                .args(["0", "0", "--program-only"])
                .output()
                .unwrap();
            assert!(out.status.success(), "{out:?}");
            let report = String::from_utf8(out.stdout).unwrap();
            for (name, expected) in [
                ("allocations", allocations),
                ("frees", allocations),
                ("live", 0),
                ("exit", 37),
            ] {
                let actual: usize = report
                    .split_once(&format!("\"{name}\": "))
                    .unwrap()
                    .1
                    .split([',', '}'])
                    .next()
                    .unwrap()
                    .trim()
                    .parse()
                    .unwrap();
                assert_eq!(actual, expected, "{report}");
            }
            eprintln!("DATA OWNER {binary}: {report}");
        }
    }
    fn rejects(&self, diagnostic: &str, old: Option<&Vec<Vec<u8>>>) {
        let error = neco_rs::compile_path_to_elf_with_source_map(
            &self.0.join("app"),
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
        let result = self.cli();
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
const DATA: &str = r#"
#type Bit : Type[0] { zero : Bit, one : Bit, }
#struct Pair : Type[0] { left : Bit, right : i32, }
#type Wrap : Type[0] { wrap : (Bit, Pair) -> Wrap, }
#fn kernel : (n : i32) -> () #with PTX { () }
#compile_ptx kernel #to blob;
"#;
fn source(defs: &str, body: &str) -> String {
    format!("{DATA}\n{defs}\n#entrypoint main; #fn main : () #with IO {{ {body} () }}")
}
fn exit(expr: &str) -> String {
    format!("#let n = {expr}; #let _ <- IO::sys_exit n;")
}

#[test]
fn data_patterns_cover_all_nested_choices_and_reordered_fields() {
    let defs = r#"
#fn pick : (v : Wrap) -> i32 { #match v {
    Wrap::wrap (Bit::zero, Pair { right = n, left = Bit::zero }) => i32_add n 1i32,
    Wrap::wrap (Bit::zero, Pair { left = Bit::one, right = n }) => i32_add n 2i32,
    Wrap::wrap (Bit::one, Pair { right = n, left = Bit::zero }) => i32_add n 4i32,
    Wrap::wrap (Bit::one, Pair { left = Bit::one, right = n }) => i32_add n 8i32,
} }
"#;
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode);
        for (outer, inner, code) in [
            ("zero", "zero", 21),
            ("zero", "one", 22),
            ("one", "zero", 24),
            ("one", "one", 28),
        ] {
            f.source(&source(defs, &exit(&format!("pick (Wrap::wrap (Bit::{outer}, Pair {{ right = 20i32, left = Bit::{inner} }}))"))));
            f.runs(code, b"");
        }
    }
}

#[test]
fn data_patterns_evaluate_scrutinee_once_and_skip_unselected_traps() {
    let defs = r#"
#fn mark : (text : StaticBytes) -> (n : i32) -> i32 #with IO {
    #let stdout <- IO::stdout; #let _ <- IO::sys_write stdout text 1i32; n
}
#fn make : (u : ()) -> (Bit, Pair) #with IO {
    #let a <- mark "a" 20i32;
    #let b <- mark "b" 17i32;
    (Bit::one, Pair { left = Bit::zero, right = i32_add a b })
}
#fn pick : (v : (Bit, Pair)) -> i32 { #match v {
    (Bit::zero, Pair { left = _, right = n }) #if i32_eq (i32_div n 0i32) 0i32 => 1i32,
    (Bit::one, Pair { left = Bit::zero, right = n }) #if false => i32_div n 0i32,
    (Bit::one, Pair { right = n, left = Bit::zero }) #if i32_eq n 37i32 => n,
    (_, Pair { left = _, right = n }) => i32_div n 0i32,
} }
"#;
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode);
        f.source(&source(
            defs,
            "#let v <- make (); #let n = pick v; #let n <- mark \"c\" n; #let _ <- IO::sys_exit n;",
        ));
        f.runs(37, b"abc");
    }
}

#[test]
fn data_pattern_guards_leave_io_and_loop_transfers_to_the_selected_body() {
    let defs = r#"
#fn mark : (text : StaticBytes) -> () #with IO {
    #let stdout <- IO::stdout; #let _ <- IO::sys_write stdout text 1i32; ()
}
#fn pick : (stop : i32) -> i32 #with IO {
    #loop (i : i32 = 0i32) {
        #match (Pair { left = Bit::one, right = i }) {
            Pair { left = Bit::one, right = n } #if i32_lt n stop => {
                #let _ <- mark "a";
                #continue (i32_add n 1i32);
            },
            Pair { right = n, left = Bit::one } #if i32_lt n 2i32 => {
                #let _ <- mark "b";
                #break (i32_add n 36i32);
            },
            Pair { left = Bit::one, right = n } #if i32_eq (i32_div n 0i32) 0i32 => {
                #break 98i32;
            },
            _ => { #break 99i32; },
        };
    }
}
"#;
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode);
        for (stop, status, output) in [(0, 36, &b"bc"[..]), (1, 37, &b"abc"[..])] {
            f.source(&source(
                defs,
                &format!(
                    "#let n <- pick {stop}i32; #let _ <- mark \"c\"; #let _ <- IO::sys_exit n;"
                ),
            ));
            f.runs(status, output);
        }
    }
}

#[test]
fn data_pattern_guards_reject_io_and_nonreturning_conditions() {
    let helper = |guard: &str, body: &str| {
        format!(
            r#"
#use std_core::primitive::never::never;
#fn spin : (u : ()) -> never {{ #loop {{}} }}
#fn write_a : () #with IO {{
    #let stdout <- IO::stdout; #let _ <- IO::sys_write stdout "a" 1i32; ()
}}
#fn pick : (limit : i32) -> i32 #with IO {{
    #let result = #loop (i : i32 = 0i32) {{
        #match (Bit::one, i) {{
            (Bit::one, n) #if {{ {guard} }} => {{ {body} }},
            (_, n) => {{ #break (i32_add n 35i32); }},
        }};
    }};
    i32_add result 1i32
}}
"#
        )
    };
    let cases = [
        (
            "#let _ <- write_a; i32_lt n limit",
            "#let _ <- write_a; #break 36i32;",
            "<- requires IO or PTX",
            &b"a"[..],
        ),
        (
            "#return 37i32;",
            "#return 37i32;",
            "match guard cannot escape control flow",
            &b""[..],
        ),
        (
            "#break 36i32;",
            "#break 36i32;",
            "match guard cannot escape control flow",
            &b""[..],
        ),
        (
            "#continue (i32_add n 1i32);",
            "#continue (i32_add n 1i32);",
            "match guard cannot escape control flow",
            &b""[..],
        ),
        (
            "spin ()",
            "#break 36i32;",
            "match guard cannot return Never",
            &b""[..],
        ),
    ];
    for mode in ["kernel-start", "libc-start"] {
        for (guard, body, reason, output) in cases {
            let f = Fixture::new(mode);
            f.source(&source(&helper(guard, body), &exit("37i32")));
            f.rejects(reason, None);
            f.source(&source(
                &helper("i32_lt n limit", body),
                "#let n <- pick 1i32; #let _ <- IO::sys_exit n;",
            ));
            f.runs(37, output);
        }
    }
}

#[test]
fn data_patterns_reject_gaps_redundancy_and_bad_binders_then_execute_repairs() {
    // The bad helper is unused by main; each repair is then actually called.
    let valid = "#fn pick : (v : (Bit, Bit)) -> i32 { #match v { (Bit::zero, _) => 11i32, (Bit::one, Bit::zero) => 23i32, (Bit::one, Bit::one) => 37i32, } }";
    let cases = [
        (
            "#fn pick : (v : (Bit, Bit)) -> i32 { #match v { (Bit::zero, _) => 11i32, (Bit::one, Bit::zero) => 23i32, } }",
            "nonexhaustive",
        ),
        (
            "#fn pick : (v : (Bit, Bit)) -> i32 { #match v { (Bit::zero, _) => 11i32, (Bit::one, _) => 23i32, (_, Bit::zero) => 37i32, } }",
            "unreachable",
        ),
        (
            "#fn pick : (v : (Bit, Bit)) -> i32 { #match v { (a, a) => 37i32, } }",
            "duplicate pattern binding",
        ),
        (
            "#fn pick : (v : (Bit, Bit)) -> i32 { #match v { (a,) => 37i32, } }",
            "arity",
        ),
        (
            "#fn pick : (v : (Bit, Bit)) -> i32 { #match v { (Bit::zero, _) => 11i32, (Bit::one, _) #if true => 37i32, } }",
            "nonexhaustive",
        ),
        (
            "#fn pick : (v : (Bit, Bit)) -> i32 { #match v { (Bit::zero, _) #if 1i32 => 11i32, (_, _) => 37i32, } }",
            "expected bool",
        ),
        (
            "#fn pick : (v : (Bit, Bit)) -> i32 { #match v { (Bit::zero, _) #if false => true, (_, _) => 37i32, } }",
            "type mismatch",
        ),
    ];
    for mode in ["kernel-start", "libc-start"] {
        for (bad, diagnostic) in cases {
            let f = Fixture::new(mode);
            f.source(&source(bad, &exit("37i32")));
            f.rejects(diagnostic, None);
            f.source(&source(valid, &exit("pick (Bit::one, Bit::one)")));
            let old = f.runs(37, b"");
            if matches!(diagnostic, "nonexhaustive" | "unreachable") {
                f.source(&source(bad, &exit("37i32")));
                f.rejects(diagnostic, Some(&old));
            }
        }
    }
}

#[test]
fn data_patterns_require_complete_typed_struct_fields_then_execute_repairs() {
    let valid = "#fn pick : (v : Pair) -> i32 { #match v { Pair { right = n, left = _ } => n, } }";
    let cases = [
        (
            "#fn pick : (v : Pair) -> i32 { #match v { Pair { left = _ } => 37i32, } }",
            "every field",
        ),
        (
            "#fn pick : (v : Pair) -> i32 { #match v { Pair { left = _, right = _, extra = _ } => 37i32, } }",
            "every field",
        ),
        (
            "#fn pick : (v : Pair) -> i32 { #match v { Pair { left = _, right = Bit::zero } => 37i32, } }",
            "constructor type mismatch",
        ),
    ];
    for mode in ["kernel-start", "libc-start"] {
        for (bad, diagnostic) in cases {
            let f = Fixture::new(mode);
            f.source(&source(bad, &exit("37i32")));
            f.rejects(diagnostic, None);
            f.source(&source(
                valid,
                &exit("pick (Pair { left = Bit::one, right = 37i32 })"),
            ));
            f.runs(37, b"");
        }
    }
}

#[test]
fn data_declarations_check_unused_kinds_fields_and_constructor_results() {
    let repaired = "#type Value : Type[0] { value : (n : i32) -> Value, } #struct Cell : Type[0] { n : i32, } #fn read : (v : Value) -> i32 { #match v { Value::value n => (Cell { n = n }).n, } }";
    let cases = [
        (
            "#type Value : i32 { value : Value, }",
            "kind must end in `Type[0]`",
        ),
        (
            "#struct Cell : i32 { n : i32, }",
            "kind must end in `Type[0]`",
        ),
        (
            "#type Value : Type[0] { value : i32 -> Bit, }",
            "result type must be `Value`",
        ),
        (
            "#type Value : Type[0] { value : (n : i32) -> (n : i32) -> Value, }",
            "duplicate parameter `n`",
        ),
        (
            "#struct Cell : Type[0] { n : i32, n : i32, }",
            "duplicate field `n`",
        ),
    ];
    for mode in ["kernel-start", "libc-start"] {
        for (bad, diagnostic) in cases {
            let f = Fixture::new(mode);
            f.source(&source(bad, &exit("37i32")));
            f.rejects(diagnostic, None);
            f.source(&source(repaired, &exit("read (Value::value 37i32)")));
            f.runs(37, b"");
        }
    }
}

#[test]
fn data_patterns_recursive_tree_and_generic_adt_execute() {
    let defs = r#"
#type Tree : Type[0] { leaf : i32 -> Tree, node : (Tree, Tree) -> Tree, }
#type Option : (t : Type[0]) -> Type[0] { none : (t : Type[0]) -> Option t, some : (t : Type[0]) -> t -> Option t, }
#fn sum : (t : Tree) -> i32 { #match t {
    Tree::leaf n => n,
    Tree::node ((Tree::leaf n), rest) => i32_add n (sum rest),
    Tree::node (left, right) => i32_add (sum left) (sum right),
} }
#fn read : (v : Option Pair) -> i32 { #match v {
    Option::none _ => 99i32,
    Option::some _ (Pair { left = _, right = n }) => n,
} }
"#;
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode);
        for (expr, expected) in [
            ("sum (Tree::leaf 7i32)", 7),
            (
                "sum (Tree::node (Tree::leaf 10i32, Tree::node (Tree::leaf 20i32, Tree::leaf 7i32)))",
                37,
            ),
            (
                "sum (Tree::node (Tree::node (Tree::leaf 10i32, Tree::leaf 20i32), Tree::leaf 7i32))",
                37,
            ),
            ("read (Option::none Pair)", 99),
            (
                "read (Option::some Pair (Pair { left = Bit::one, right = 37i32 }))",
                37,
            ),
        ] {
            f.source(&source(defs, &exit(expr)));
            f.runs(expected, b"");
        }
    }
}

#[test]
fn data_patterns_keep_nominal_payload_types_and_ptx_boundary() {
    let valid = "#type Other : Type[0] { one : Other, } #type Number : Type[0] { number : i32 -> Number, } #fn pick : (v : Number) -> i32 { #match v { Number::number n => n, } }";
    let cases = [
        (
            "#type Other : Type[0] { one : Other, } #fn unused : (u : ()) -> Pair { Pair { left = Other::one, right = 37i32 } }",
            "expected Bit",
        ),
        (
            "#type Number : Type[0] { number : i32 -> Number, } #fn unused : (u : ()) -> Number { Number::number true }",
            "expected i32",
        ),
        (
            "#fn unused : (u : ()) -> i32 { #if false { #match Bit::zero { Bit::zero => 37i32, Bit::one => true, } } #else { 37i32 } }",
            "type mismatch",
        ),
        (
            "#fn unused : (n : i32) -> i32 #with PTX { #match n { x => x, } }",
            "PTX",
        ),
    ];
    for mode in ["kernel-start", "libc-start"] {
        for (bad, diagnostic) in cases {
            let f = Fixture::new(mode);
            f.source(&source(bad, &exit("37i32")));
            f.rejects(diagnostic, None);
            f.source(&source(valid, &exit("pick (Number::number 37i32)")));
            f.runs(37, b"");
        }
    }
}

// Bare inferred instances with unused kind parameters have concrete fields.
// Explicit argument-bearing specializations are a separate unresolved contract.
const BARE: &str = r#"
#type_alias Plain = Pair;
#struct Cell : (t : Type[0]) -> Type[0] { payload : Plain, number : i32, }
#struct OtherCell : (t : Type[0]) -> Type[0] { payload : Plain, number : i32, }
"#;
const CELL: &str = "Cell { number = 30i32, payload = Pair { left = Bit::one, right = 7i32 } }";

#[test]
fn bare_unused_kind_structs_construct_project_bind_match_and_nest() {
    let bodies = [
        format!(
            "#let v = {CELL}; #let alias = v; #let n = i32_add alias.number alias.payload.right;"
        ),
        format!(
            "#let v = {CELL}; #let Cell {{ number = n, payload = Pair {{ right = m, left = _ }} }} = v; #let n = i32_add n m;"
        ),
        format!(
            "#let v = ({CELL}, 0i32); #let n = #match v {{ (Cell {{ payload = Pair {{ left = Bit::zero, right = m }}, number = n }}, _) => i32_add n m, (Cell {{ number = n, payload = Pair {{ right = m, left = Bit::one }} }}, _) => i32_add n m, }};"
        ),
    ];
    for mode in ["kernel-start", "libc-start"] {
        for body in &bodies {
            let f = Fixture::new(mode);
            f.source(&source(BARE, &format!("{body} #let _ <- IO::sys_exit n;")));
            f.runs(37, b"");
        }
    }
}

#[test]
fn bare_unused_kind_structs_keep_nominal_field_and_pattern_checks() {
    let cases = [
        (
            "#let v = OtherCell { number = 30i32, payload = Pair { left = Bit::one, right = 7i32 } }; #let n = #match v { Cell { payload = _, number = n } => n, };",
            "struct pattern identity mismatch",
        ),
        (
            "#let v = Cell { number = true, payload = Pair { left = Bit::one, right = 7i32 } };",
            "expected i32",
        ),
        (
            "#let v = Cell { number = 30i32, payload = 7i32 };",
            "expected Pair",
        ),
        (
            "#let v = CELL; #let n = #match v { Pair { left = _, right = n } => n, };",
            "struct pattern identity mismatch",
        ),
        (
            "#let v = CELL; #let Cell { number = n } = v;",
            "every field",
        ),
        (
            "#let v = CELL; #let n = #match v { Cell { payload = Pair { left = Bit::zero, right = m }, number = n } => n, };",
            "nonexhaustive",
        ),
    ];
    for mode in ["kernel-start", "libc-start"] {
        for (bad, diagnostic) in cases {
            let f = Fixture::new(mode);
            let bad = bad.replace("CELL", CELL);
            let defs = format!("{BARE}\n#fn unused : () {{ {bad} () }}");
            f.source(&source(&defs, &exit("37i32")));
            f.rejects(diagnostic, None);
            f.source(&source(
                BARE,
                &format!(
                    "#let v = {CELL}; #let _ <- IO::sys_exit (i32_add v.number v.payload.right);"
                ),
            ));
            f.runs(37, b"");
        }
    }
}

const BARE_OWNER: &str = r#"
#struct Held : (t : Type[0]) -> Type[0] { number : i32, owner : Rc i32, }
"#;
const HELD: &str = "Held { number = 30i32, owner = rc_new i32 7i32 }";
#[test]
fn bare_unused_kind_structs_preserve_owner_consumption() {
    let bodies = [
        "#let n = #match v { Held { number = n, owner = r } #if false => { rc_release i32 r; 0i32 }, Held { owner = r, number = n } => { #let (r,m) = rc_read i32 r; rc_release i32 r; i32_add n m }, };",
        "#let Held { owner = r, number = n } = v; #let (r,m) = rc_read i32 r; rc_release i32 r; #let n = i32_add n m;",
    ];
    let cases = [
        (
            "#let n = #match v { Held { number = n, owner = _ } => n, };",
            "discard",
        ),
        ("#let Held { number = n, owner = r } = v;", "unconsumed"),
        (
            "#let Held { number = n, owner = r } = v; rc_release i32 r; rc_release i32 r;",
            "reused",
        ),
        ("#let n = v.number;", "discard"),
    ];
    for mode in ["kernel-start", "libc-start"] {
        for body in bodies {
            let f = Fixture::new(mode);
            f.source(&source(
                BARE_OWNER,
                &format!("#let v = {HELD}; {body} #let _ <- IO::sys_exit n;"),
            ));
            f.runs(37, b"");
            f.owner_resources();
        }
        for (bad, diagnostic) in cases {
            let f = Fixture::new(mode);
            f.source(&source(
                &format!("{BARE_OWNER}\n#fn unused : () {{ #let v = {HELD}; {bad} () }}"),
                &exit("37i32"),
            ));
            f.rejects(diagnostic, None);
            f.source(&source(
                BARE_OWNER,
                &format!("#let v = {HELD}; {} #let _ <- IO::sys_exit n;", bodies[0]),
            ));
            f.runs(37, b"");
        }
    }
}

#[test]
fn bare_unused_kind_structs_guard_nested_copy_field_without_moving_owner() {
    let defs = r#"
#struct Guarded : (t : Type[0]) -> Type[0] { probe : (i32, bool), owner : Rc i32, }
#fn takes_owner : (r : Rc i32) -> bool { rc_release i32 r; true }
#fn pick : (key : i32) -> i32 {
    #let v = Guarded { probe = (key, true), owner = rc_new i32 7i32 };
    #match v {
        Guarded { owner = r, probe = (n, _) } #if i32_eq n 30i32 => {
            #let (r, m) = rc_read i32 r;
            rc_release i32 r;
            i32_add n m
        },
        Guarded { probe = (n, _), owner = r } => {
            #let (r, m) = rc_read i32 r;
            rc_release i32 r;
            i32_sub (i32_add n m) 1i32
        },
    }
}
"#;
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode);
        // Check the altered guard even when the function is never called.
        let bad = defs.replace("#if i32_eq n 30i32", "#if takes_owner r");
        f.source(&source(&bad, &exit("37i32")));
        f.rejects("unavailable in match guard", None);

        // Both inputs match the first pattern. Only 30 passes its guard.
        // Selecting the wrong arm gives 36 or 38 instead of 37.
        for call in ["pick 30i32", "pick 31i32"] {
            f.source(&source(defs, &exit(call)));
            f.runs(37, b"");
            f.owner_resources();
        }
    }
}

// Applied ADTs already have a constructor-parameter substitution contract.
// These controls do not establish argument-bearing struct specialization.
const GENERIC: &str = r#"
#use std_core::primitive::bool::bool;
#type Choice : (a : Type[0]) -> (b : Type[0]) -> Type[0] {
    left : (x : Type[0]) -> (y : Type[0]) -> x -> Choice x y,
    right : (x : Type[0]) -> (y : Type[0]) -> y -> Choice x y,
}
#type Parcel : (a : Type[0]) -> (b : Type[0]) -> Type[0] {
    parcel : (x : Type[0]) -> (y : Type[0]) -> (x, y) -> Parcel x y,
}
#fn forward : (t : Type[0]) -> (v : t) -> t { v }
#fn swap : (a : Type[0]) -> (b : Type[0]) -> (v : Choice a b) -> Choice b a {
    #match v {
        Choice::left _ _ x => Choice::right b a x,
        Choice::right _ _ y => Choice::left b a y,
    }
}
#type_alias Selected = Choice Pair bool;
#fn read : (v : Selected) -> i32 { #match v {
    Choice::left _ _ (Pair { right = n, left = Bit::zero }) => i32_add n 1i32,
    Choice::left _ _ (Pair { left = Bit::one, right = n }) => i32_add n 2i32,
    Choice::right _ _ flag => #if flag { 47i32 } #else { 43i32 },
} }
"#;

#[test]
fn generic_adts_substitute_distinct_arguments_through_calls_aliases_and_nested_products() {
    let defs = format!(
        r#"{GENERIC}
#fn nested : (v : Parcel Selected (Choice i32 bool)) -> i32 {{ #match v {{
    Parcel::parcel _ _ ((Choice::left _ _ (Pair {{ left = Bit::one, right = n }})), (Choice::left _ _ m)) => i32_add n m,
    _ => 99i32,
}} }}
"#
    );
    let cases = [
        (
            "read (Choice::left Pair bool (Pair { left = Bit::zero, right = 20i32 }))",
            21,
        ),
        (
            "read (Choice::left Pair bool (Pair { left = Bit::one, right = 20i32 }))",
            22,
        ),
        ("read (Choice::right Pair bool false)", 43),
        ("read (Choice::right Pair bool true)", 47),
        ("read (swap bool Pair (Choice::left bool Pair true))", 47),
        (
            "read (swap bool Pair (Choice::right bool Pair (Pair { left = Bit::one, right = 35i32 })))",
            37,
        ),
        (
            "read (forward Selected (Choice::left Pair bool (Pair { left = Bit::one, right = 35i32 })))",
            37,
        ),
        (
            "nested (Parcel::parcel Selected (Choice i32 bool) (Choice::left Pair bool (Pair { left = Bit::one, right = 30i32 }), Choice::left i32 bool 7i32))",
            37,
        ),
        (
            "nested (Parcel::parcel Selected (Choice i32 bool) (Choice::right Pair bool false, Choice::right i32 bool true))",
            99,
        ),
    ];
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode);
        for (expr, expected) in cases {
            f.source(&source(&defs, &exit(expr)));
            f.runs(expected, b"");
        }
    }
}

#[test]
fn generic_adts_reject_argument_order_nominal_payload_and_nested_coverage_errors() {
    let selected = "Choice::left Pair bool (Pair { left = Bit::one, right = 35i32 })";
    let make = "#fn checked : Selected { Choice::left Pair bool (Pair { left = Bit::one, right = 35i32 }) }";
    let exhaustive = "#fn checked : (v : Selected) -> i32 { #match v { Choice::left _ _ (Pair { left = Bit::zero, right = n }) => n, Choice::left _ _ (Pair { left = Bit::one, right = n }) => i32_add n 2i32, Choice::right _ _ flag => #if flag { 47i32 } #else { 43i32 }, } }";
    let cases = [
        (
            "#fn checked : Selected { Choice::left bool Pair true }",
            make,
            "read checked".into(),
            37,
            "expected (Choice Pair bool)",
        ),
        (
            "#fn checked : Selected { Choice::left Pair bool true }",
            make,
            "read checked".into(),
            37,
            "expected Pair",
        ),
        (
            "#fn checked : Selected { Choice::right Pair bool 7i32 }",
            "#fn checked : Selected { Choice::right Pair bool true }",
            "read checked".into(),
            47,
            "expected bool",
        ),
        (
            "#type Other : Type[0] { one : Other, } #fn checked : Selected { Choice::left Pair bool (Pair { left = Other::one, right = 35i32 }) }",
            make,
            "read checked".into(),
            37,
            "expected Bit",
        ),
        (
            "#fn checked : (v : Selected) -> i32 { #match v { Choice::left _ _ (Pair { left = Bit::zero, right = n }) => n, Choice::right _ _ _ => 37i32, } }",
            exhaustive,
            format!("checked ({selected})"),
            37,
            "nonexhaustive",
        ),
        (
            "#fn checked : (v : Selected) -> i32 { #match v { Choice::left _ _ _ => 1i32, Choice::right _ _ _ => 2i32, Choice::right _ _ flag => 37i32, } }",
            "#fn checked : (v : Selected) -> i32 { #match v { Choice::left _ _ _ => 1i32, Choice::right _ _ _ => 2i32, } }",
            "checked (Choice::right Pair bool true)".into(),
            2,
            "unreachable",
        ),
        (
            "#fn checked : (v : Selected) -> i32 { #match v { Choice::left _ _ (Pair { left = _, right = n }) => n, Choice::right _ _ n => n, } }",
            exhaustive,
            "checked (Choice::right Pair bool true)".into(),
            47,
            "type mismatch",
        ),
        (
            "#fn checked : Selected { #if false { Choice::right Pair bool 7i32 } #else { Choice::left Pair bool (Pair { left = Bit::one, right = 35i32 }) } }",
            "#fn checked : Selected { #if false { Choice::right Pair bool true } #else { Choice::left Pair bool (Pair { left = Bit::one, right = 35i32 }) } }",
            "read checked".into(),
            37,
            "expected bool",
        ),
    ];
    for mode in ["kernel-start", "libc-start"] {
        for (bad, good, expr, code, diagnostic) in &cases {
            let f = Fixture::new(mode);
            f.source(&source(&format!("{GENERIC}\n{bad}"), &exit("37i32")));
            f.rejects(diagnostic, None);
            // Retain and execute the repaired helper, including its formerly
            // missing coverage or wrongly typed constructor payload.
            f.source(&source(&format!("{GENERIC}\n{good}"), &exit(expr)));
            let old = f.runs(*code, b"");
            f.source(&source(&format!("{GENERIC}\n{bad}"), &exit("37i32")));
            f.rejects(diagnostic, Some(&old));
        }
    }
}

const GENERIC_OWNERS: &str = r#"
#fn release_pair : (v : Parcel (Rc i32) (Rc i32)) -> i32 { #match v {
    Parcel::parcel _ _ (a,b) #if false => { rc_release i32 a; rc_release i32 b; 99i32 },
    Parcel::parcel _ _ (a,b) => {
        #let (a,n) = rc_read i32 a; #let (b,m) = rc_read i32 b;
        rc_release i32 a; rc_release i32 b; i32_add n m
    },
} }
"#;
const OWNER_PARCEL: &str = "Parcel::parcel (Rc i32) (Rc i32) (rc_new i32 30i32, rc_new i32 7i32)";

#[test]
fn generic_adts_preserve_two_stored_owners_through_forwarding_and_false_guards() {
    let repaired = "#fn checked : (v : Parcel (Rc i32) (Rc i32)) -> i32 { #match v { Parcel::parcel _ _ (a,b) => { #let (a,n) = rc_read i32 a; #let (b,m) = rc_read i32 b; rc_release i32 a; rc_release i32 b; i32_add n m }, } }";
    let cases = [
        (
            "#fn checked : (v : Parcel (Rc i32) (Rc i32)) -> i32 { #match v { Parcel::parcel _ _ (_,_) => 37i32, } }",
            repaired,
            "discard",
        ),
        (
            "#fn checked : (v : Parcel (Rc i32) (Rc i32)) -> i32 { #match v { Parcel::parcel _ _ (a,b) => { rc_release i32 a; 37i32 }, } }",
            repaired,
            "unconsumed",
        ),
        (
            "#fn checked : (v : Parcel (Rc i32) (Rc i32)) -> i32 { #match v { Parcel::parcel _ _ (a,b) => { rc_release i32 a; rc_release i32 a; rc_release i32 b; 37i32 }, } }",
            repaired,
            "reused",
        ),
        (
            "#fn checked : (v : Parcel (Rc i32) (Rc i32)) -> i32 { #let alias = forward (Parcel (Rc i32) (Rc i32)) v; #let n = release_pair v; #let m = release_pair alias; i32_add n m }",
            "#fn checked : (v : Parcel (Rc i32) (Rc i32)) -> i32 { #let alias = forward (Parcel (Rc i32) (Rc i32)) v; release_pair alias }",
            "reused",
        ),
    ];
    for mode in ["kernel-start", "libc-start"] {
        let defs = format!("{GENERIC}\n{GENERIC_OWNERS}");
        let f = Fixture::new(mode);
        f.source(&source(
            &defs,
            &exit(&format!(
                "release_pair (forward (Parcel (Rc i32) (Rc i32)) ({OWNER_PARCEL}))"
            )),
        ));
        f.runs(37, b"");
        // The Parcel box plus two separately allocated Rc bodies.
        f.owner_resources_with_allocations(3);
        for (bad, good, diagnostic) in cases {
            let f = Fixture::new(mode);
            f.source(&source(&format!("{defs}\n{bad}"), &exit("37i32")));
            f.rejects(diagnostic, None);
            f.source(&source(
                &format!("{defs}\n{good}"),
                &exit(&format!("checked ({OWNER_PARCEL})")),
            ));
            f.runs(37, b"");
        }
    }
}

#[test]
fn generic_adts_phantom_mutable_argument_is_not_stored_owner_or_mutable_payload() {
    let defs = r#"
#use std_core::primitive::array::ArrayVL;
#use std_core::primitive::i32::i32;
#type Phantom : (t : Type[0]) -> Type[0] { tag : (u : Type[0]) -> i32 -> Phantom u, }
#type_alias Marker = Phantom (ArrayVL i32);
#fn number : (v : Marker) -> i32 { #match v { Phantom::tag _ n => n, } }
#fn twice : (v : Marker) -> i32 { i32_add (number v) (number v) }
"#;
    let body = "#let v = Phantom::tag (ArrayVL i32) 18i32; #let total = twice v; #let owner = rc_new Marker v; #let (owner,v) = rc_read Marker owner; rc_release Marker owner; #let n = i32_add total (i32_sub (number v) 17i32); #let _ <- IO::sys_exit n;";
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode);
        f.source(&source(defs, body));
        f.runs(37, b"");
        // The Copy Phantom payload is inline; only the Rc body allocates.
        f.owner_resources_with_allocations(1);
    }
}

#[test]
fn generic_adts_pattern_type_binders_reconstruct_a_different_instance() {
    let defs = format!(
        r#"{GENERIC}
#fn rebox : (v : Parcel Pair bool) -> Parcel bool Pair {{ #match v {{
    Parcel::parcel first second (x,y) => Parcel::parcel second first (y,x),
}} }}
#fn observe : (v : Parcel bool Pair) -> i32 {{ #match v {{
    Parcel::parcel _ _ (flag, Pair {{ left = _, right = n }}) => #if flag {{ n }} #else {{ i32_add n 10i32 }},
}} }}
"#
    );
    for mode in ["kernel-start", "libc-start"] {
        let f = Fixture::new(mode);
        for (flag, expected) in [("true", 37), ("false", 47)] {
            f.source(&source(&defs, &exit(&format!("observe (rebox (Parcel::parcel Pair bool (Pair {{ left = Bit::one, right = 37i32 }}, {flag})))"))));
            f.runs(expected, b"");
        }
    }
}
