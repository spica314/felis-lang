use std::{
    fs,
    path::{Path, PathBuf},
    process::{Command, Output},
    sync::atomic::{AtomicU64, Ordering},
};
// An immutable compiler copy can be selected for external CLI verification.
fn format_compiler() -> PathBuf {
    std::env::var_os("NECO_FMT_COMPILER")
        .map(PathBuf::from)
        .unwrap_or_else(|| PathBuf::from(env!("CARGO_BIN_EXE_neco-rs")))
}

struct Fixture(PathBuf);
impl Fixture {
    fn new() -> Self {
        static NEXT: AtomicU64 = AtomicU64::new(0);
        let path = std::env::temp_dir().join(format!(
            "neco-fmt-cli-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
    fn put(&self, path: &str, source: &str) {
        let path = self.0.join(path);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, source).unwrap();
    }
    fn fmt(&self, cwd: &Path, args: &[&str]) -> Output {
        Command::new(format_compiler())
            .arg("fmt")
            .args(args)
            .current_dir(cwd)
            .output()
            .unwrap()
    }
}
impl Drop for Fixture {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
fn code(output: &Output) -> i32 {
    output.status.code().unwrap()
}
const DIRTY: &str = "#fn f:()->i32{1i32}";

#[test]
fn binary_help_arguments_and_no_manifest_exit_codes() {
    let f = Fixture::new();
    let help = f.fmt(&f.0, &["--help"]);
    assert_eq!(code(&help), 0);
    let text = String::from_utf8(help.stdout).unwrap();
    assert!(text.contains("ALL declared members"));
    assert!(text.contains("Exit codes: 0"));
    for args in [
        vec!["--unknown"],
        vec!["--check", "--check"],
        vec!["a", "b"],
        vec![],
    ] {
        let result = f.fmt(&f.0, &args);
        assert_eq!(code(&result), 2, "{result:?}");
        assert!(!result.stderr.is_empty());
    }
    f.put("neco-package.json", r#"{"name":"p"}"#);
    f.put("src/main.fe", DIRTY);
    let file = f.0.join("src/main.fe");
    let result = f.fmt(&f.0, &[file.to_str().unwrap()]);
    assert_eq!(code(&result), 2);
}

#[test]
fn ancestor_default_check_is_readonly_then_write_and_clean_check() {
    let f = Fixture::new();
    f.put("neco-package.json", r#"{"name":"p"}"#);
    f.put("src/unreachable.fe", DIRTY);
    let nested = f.0.join("src/deep");
    fs::create_dir_all(&nested).unwrap();
    let file = f.0.join("src/unreachable.fe");
    let before = fs::metadata(&file).unwrap();
    let result = f.fmt(&nested, &["--check"]);
    assert_eq!(code(&result), 1);
    assert!(
        String::from_utf8(result.stdout)
            .unwrap()
            .contains("unreachable.fe")
    );
    assert_eq!(fs::read_to_string(&file).unwrap(), DIRTY);
    assert_eq!(
        before.modified().unwrap(),
        fs::metadata(&file).unwrap().modified().unwrap()
    );
    assert_eq!(code(&f.fmt(&nested, &[])), 0);
    assert_eq!(code(&f.fmt(&nested, &["--check"])), 0);
    assert_eq!(code(&f.fmt(&nested, &["../..", "--check"])), 0);
}

#[test]
fn syntax_and_io_errors_take_precedence_over_check_differences_without_writes() {
    let f = Fixture::new();
    f.put("neco-package.json", r#"{"name":"p"}"#);
    f.put("src/a.fe", DIRTY);
    let good = f.0.join("src/a.fe");
    for source in [
        "#fn broken : () {",
        "#fn broken : () { (1i32,,) }",
        "/* unterminated",
        "#unknown",
        "#fn broken : () { ☃ }",
        "// protected\r", // valid syntax, rejected rather than changing comment bytes
    ] {
        f.put("src/z.fe", source);
        for args in [vec![], vec!["--check"]] {
            let result = f.fmt(&f.0, &args);
            assert_eq!(code(&result), 2, "{result:?}");
            let message = String::from_utf8(result.stderr).unwrap();
            assert!(message.contains("z.fe"), "{message}");
            assert!(
                message.contains(":0:") || message.contains("at 0:"),
                "missing position: {message}"
            );
            assert_eq!(fs::read_to_string(&good).unwrap(), DIRTY);
            assert!(result.stdout.is_empty());
        }
    }
    fs::write(f.0.join("src/z.fe"), [0xff]).unwrap();
    assert_eq!(code(&f.fmt(&f.0, &["--check"])), 2);
    f.put(
        "neco-package.json",
        r#"{"name":"p","felis-lib-entrypoint":"missing.fe"}"#,
    );
    let result = f.fmt(&f.0, &[]);
    assert_eq!(code(&result), 2);
    assert!(
        String::from_utf8(result.stderr)
            .unwrap()
            .contains("missing.fe")
    );
    assert_eq!(fs::read_to_string(good).unwrap(), DIRTY);
}

#[test]
fn executable_fixture_behavior_before_and_after_formatting() {
    // Real parser/compiler syntax and normal library lookup; no typecheck is
    // required by fmt itself. Only temporary copies are ever formatted.
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    for (name, source_path, expected) in [
        ("enum-match-basic", "enum-match-basic.fe", 42),
        ("exit-42", "exit-42.fe", 42),
        ("hello-world", "hello-world.fe", 0),
        ("loop-values", "sum.fe", 3),
    ] {
        let source_root = root.join("tests/testcases").join(name);
        let source = fs::read_to_string(source_root.join("src").join(source_path)).unwrap();
        let f = Fixture::new();
        f.put(
            "neco-package.json",
            &fs::read_to_string(source_root.join("neco-package.json")).unwrap(),
        );
        f.put(&format!("src/{source_path}"), &source.replace('\n', "\r\n"));
        let run = || {
            Command::new(format_compiler())
                .arg("run")
                .arg(&f.0)
                .output()
                .unwrap()
        };
        let before = run();
        assert_eq!(code(&before), expected, "{before:?}");
        assert_eq!(code(&f.fmt(&f.0, &[])), 0);
        let after = run();
        assert_eq!(code(&after), expected, "{after:?}");
        if name == "hello-world" {
            assert_eq!(before.stdout, b"Hello, world!\n");
        }
        assert_eq!(before.stdout, after.stdout);
        assert_eq!(before.stderr, after.stderr);
        assert_eq!(code(&f.fmt(&f.0, &["--check"])), 0);
    }
}

#[test]
fn syntax_style_goldens_through_public_cli() {
    for (source, expected) in [
        (
            include_str!("../../neco-rs-parser/tests/fixtures/format/comment-wrap.before.fe"),
            include_str!("../../neco-rs-parser/tests/fixtures/format/comment-wrap.after.fe"),
        ),
        (
            include_str!("../../neco-rs-parser/tests/fixtures/format/if-branches.before.fe"),
            include_str!("../../neco-rs-parser/tests/fixtures/format/if-branches.after.fe"),
        ),
        (
            include_str!("../../neco-rs-parser/tests/fixtures/format/commented-tuples.before.fe"),
            include_str!("../../neco-rs-parser/tests/fixtures/format/commented-tuples.after.fe"),
        ),
        (
            include_str!("../../neco-rs-parser/tests/fixtures/format/struct-fields.before.fe"),
            include_str!("../../neco-rs-parser/tests/fixtures/format/struct-fields.after.fe"),
        ),
        (
            include_str!("../../neco-rs-parser/tests/fixtures/format/compact-policy.before.fe"),
            include_str!("../../neco-rs-parser/tests/fixtures/format/compact-policy.after.fe"),
        ),
        (
            include_str!("../../neco-rs-parser/tests/fixtures/format/generic-types.before.fe"),
            include_str!("../../neco-rs-parser/tests/fixtures/format/generic-types.after.fe"),
        ),
        (
            include_str!("../../neco-rs-parser/tests/fixtures/format/function-types.before.fe"),
            include_str!("../../neco-rs-parser/tests/fixtures/format/function-types.after.fe"),
        ),
        (
            include_str!("../../neco-rs-parser/tests/fixtures/format/short-blocks.before.fe"),
            include_str!("../../neco-rs-parser/tests/fixtures/format/short-blocks.after.fe"),
        ),
        (
            include_str!(
                "../../neco-rs-parser/tests/fixtures/format/declaration-headers.before.fe"
            ),
            include_str!("../../neco-rs-parser/tests/fixtures/format/declaration-headers.after.fe"),
        ),
        (
            include_str!(
                "../../neco-rs-parser/tests/fixtures/format/compound-applications.before.fe"
            ),
            include_str!(
                "../../neco-rs-parser/tests/fixtures/format/compound-applications.after.fe"
            ),
        ),
        (
            include_str!("../../neco-rs-parser/tests/fixtures/format/applications.before.fe"),
            include_str!("../../neco-rs-parser/tests/fixtures/format/applications.after.fe"),
        ),
    ] {
        let f = Fixture::new();
        f.put("neco-package.json", r#"{"name":"syntax-styles"}"#);
        f.put("src/types.fe", source);
        let file = f.0.join("src/types.fe");
        let check = f.fmt(&f.0, &["--check"]);
        assert_eq!(code(&check), 1, "{check:?}");
        assert_eq!(fs::read_to_string(&file).unwrap(), source);
        let write = f.fmt(&f.0, &[]);
        assert_eq!(code(&write), 0, "{write:?}");
        assert_eq!(fs::read_to_string(&file).unwrap(), expected);
        assert_eq!(code(&f.fmt(&f.0, &["--check"])), 0);
        let modified = fs::metadata(&file).unwrap().modified().unwrap();
        let again = f.fmt(&f.0, &[]);
        assert_eq!(code(&again), 0, "{again:?}");
        assert!(again.stdout.is_empty(), "{again:?}");
        assert_eq!(fs::metadata(&file).unwrap().modified().unwrap(), modified);
        assert_eq!(fs::read_to_string(file).unwrap(), expected);
    }
}

#[test]
fn comment_width_wrap_preserves_conditional_and_loop_execution() {
    let f = Fixture::new();
    f.put(
        "neco-package.json",
        r#"{"name":"comment-width","felis-bin-entrypoints":["src/main.fe"]}"#,
    );
    let source = "
#use std_core::io::IO;
#use std_core::primitive::i32::i32;
#use std_core::primitive::i32::i32_eq;
#entrypoint main;
#fn main:() #with IO {
    #let initial_value_with_descriptive_name:i32 = 42i32;
    #let should_run_the_loop_with_this_initial_value = i32_eq INPUTi32 42i32;
    #let result = #if /* keep this description at the start of the conditional 猫 */ should_run_the_loop_with_this_initial_value {
        #loop (state_with_descriptive_name:i32 = /* this description belongs to the initial state 猫 */ initial_value_with_descriptive_name) {
            #break /* the only iteration returns the state as the result 猫 */ state_with_descriptive_name;
        }
    } #else { 41i32 };
    #let _:() <- IO::sys_exit result;
    ()
}";
    let run = || {
        Command::new(format_compiler())
            .arg("run")
            .arg(&f.0)
            .output()
            .unwrap()
    };
    for (input, exit) in [("42", 42), ("0", 41)] {
        f.put("src/main.fe", &source.replace("INPUT", input));
        let before = run();
        assert_eq!(code(&before), exit, "{before:?}");
        assert_eq!(code(&f.fmt(&f.0, &["--check"])), 1);
        let write = f.fmt(&f.0, &[]);
        assert_eq!(code(&write), 0, "{write:?}");
        let formatted = fs::read_to_string(f.0.join("src/main.fe")).unwrap();
        for line in [
            "\n    should_run_the_loop_with_this_initial_value {",
            "\n                initial_value_with_descriptive_name\n",
            "\n            state_with_descriptive_name;",
        ] {
            assert!(formatted.contains(line), "missing {line:?} in\n{formatted}");
        }
        let after = run();
        assert_eq!(code(&after), exit, "{after:?}");
        assert_eq!(before.stdout, after.stdout);
        assert_eq!(before.stderr, after.stderr);
        assert_eq!(code(&f.fmt(&f.0, &["--check"])), 0);
    }
}

#[test]
fn long_application_generic_and_loop_layout_preserves_executable_behavior() {
    let imports = "#use std_core::io::IO; #use std_core::primitive::i32::i32; #use std_core::primitive::i32::i32_add; #use std_core::primitive::i32::i32_eq; #entrypoint main;";
    for (source, expected_exit, required_layout) in [
        (
            include_str!("../../neco-rs-parser/tests/fixtures/format/commented-tuples.before.fe"),
            42,
            "#let (first, second) = (\n        left, /* first element 猫 */\n",
        ),
        (
            "#fn sum_with_descriptive_function_name:(limit_with_descriptive_parameter_name:i32)->i32{#loop (index_with_descriptive_state_name:i32=0i32) (sum_with_descriptive_state_name:i32=0i32){#if i32_eq index_with_descriptive_state_name limit_with_descriptive_parameter_name{#break sum_with_descriptive_state_name;};#continue (i32_add index_with_descriptive_state_name 1i32) (i32_add sum_with_descriptive_state_name index_with_descriptive_state_name);}} #fn main:() #with IO{#let result=sum_with_descriptive_function_name 3i32;#let _:()<-IO::sys_exit result;()}",
            3,
            "#loop\n",
        ),
        (
            "#fn identity_with_descriptive_function_name:(t:Type[0])->(value:t)->t{value} #fn main:() #with IO{#let argument_with_descriptive_local_variable_name:i32=42i32;#let result:i32=identity_with_descriptive_function_name[i32] argument_with_descriptive_local_variable_name;#let _:()<-IO::sys_exit result;()}",
            42,
            "\n        [i32]\n",
        ),
    ] {
        let f = Fixture::new();
        f.put(
            "neco-package.json",
            r#"{"name":"long-layout","felis-bin-entrypoints":["src/main.fe"]}"#,
        );
        f.put("src/main.fe", &format!("{imports}\r\n{source}"));
        let run = || {
            Command::new(format_compiler())
                .arg("run")
                .arg(&f.0)
                .output()
                .unwrap()
        };
        let before = run();
        assert_eq!(code(&before), expected_exit, "{before:?}");
        let check = f.fmt(&f.0, &["--check"]);
        assert_eq!(code(&check), 1, "{check:?}");
        let write = f.fmt(&f.0, &[]);
        assert_eq!(code(&write), 0, "{write:?}");
        let formatted = fs::read_to_string(f.0.join("src/main.fe")).unwrap();
        assert!(formatted.contains(required_layout), "{formatted}");
        let after = run();
        assert_eq!(code(&after), expected_exit, "{after:?}");
        assert_eq!(before.stdout, after.stdout);
        assert_eq!(before.stderr, after.stderr);
        assert_eq!(code(&f.fmt(&f.0, &["--check"])), 0);
        let no_op = f.fmt(&f.0, &[]);
        assert_eq!(code(&no_op), 0, "{no_op:?}");
        assert!(no_op.stdout.is_empty(), "{no_op:?}");
    }
}

#[test]
#[cfg(unix)]
fn declaration_headers_preserve_generic_trait_dispatch_and_constraint_behavior() {
    let f = Fixture::new();
    // Trait evidence resolution needs the real standard package, whereas
    // primitive-only execution can use builtin lowering without loading it.
    std::os::unix::fs::symlink(
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../../std"),
        f.0.join("std"),
    )
    .unwrap();
    f.put(
        "neco-package.json",
        r#"{"name":"header-layout","felis-bin-entrypoints":["src/main.fe"]}"#,
    );
    f.put("src/main.fe", "#use std_core::io::IO; #use std_core::primitive::i32::i32; #use std_core::primitive::i32::i32_add; #entrypoint main;
#trait Identity:(t:Type[0])->Type[0]{identity:t -> t,}
#impl Identity i32{#fn identity:(value:i32)->i32{value}}
#type Pair:(a:Type[0])->(b:Type[0])->Type[0]{pair:(a:Type[0])->(b:Type[0])->a -> b -> Pair a b,}
#impl (first_type_parameter_with_descriptive_name:Type[0]) (second_type_parameter_with_descriptive_name:Type[0]):Identity (Pair first_type_parameter_with_descriptive_name second_type_parameter_with_descriptive_name) #requires Identity first_type_parameter_with_descriptive_name #requires Identity second_type_parameter_with_descriptive_name{#fn identity:(value:(Pair first_type_parameter_with_descriptive_name second_type_parameter_with_descriptive_name))->(Pair first_type_parameter_with_descriptive_name second_type_parameter_with_descriptive_name){value}}
#fn choose:(first_type_parameter:Type[0])->(second_type_parameter:Type[0])->(value:Pair first_type_parameter second_type_parameter)->Pair first_type_parameter second_type_parameter #requires Identity first_type_parameter #requires Identity second_type_parameter{value}
#fn main:() #with IO{#let pair=choose[i32][i32] (Identity::identity (Pair i32 i32) (Pair::pair i32 i32 40i32 2i32));#let result=#match pair{Pair::pair _ _ first second=>i32_add first second,};#let _:()<-IO::sys_exit result;()}");
    let run = || {
        Command::new(format_compiler())
            .arg("run")
            .arg(&f.0)
            .output()
            .unwrap()
    };
    let before = run();
    assert_eq!(code(&before), 42, "{before:?}");
    let check = f.fmt(&f.0, &["--check"]);
    assert_eq!(code(&check), 1, "{check:?}");
    let original = fs::read_to_string(f.0.join("src/main.fe")).unwrap();
    let write = f.fmt(&f.0, &[]);
    assert_eq!(code(&write), 0, "{write:?}");
    let formatted = fs::read_to_string(f.0.join("src/main.fe")).unwrap();
    assert_ne!(original, formatted);
    assert!(
        formatted.contains("#impl\n    (first_type_parameter_with_descriptive_name"),
        "{formatted}"
    );
    assert!(
        formatted.contains("\n    #requires Identity first_type_parameter\n"),
        "{formatted}"
    );
    let after = run();
    assert_eq!(code(&after), 42, "{after:?}");
    assert_eq!(before.stdout, after.stdout);
    assert_eq!(before.stderr, after.stderr);
    assert_eq!(code(&f.fmt(&f.0, &["--check"])), 0);
    let no_op = f.fmt(&f.0, &[]);
    assert_eq!(code(&no_op), 0, "{no_op:?}");
    assert!(no_op.stdout.is_empty(), "{no_op:?}");
}

#[test]
fn compound_argument_layout_preserves_block_struct_and_branch_execution() {
    for (declarations, expression, required_layout) in [
        (
            "",
            "(i32_add) {#let value:i32=41i32;value} 1i32",
            "\n        {\n",
        ),
        (
            "#struct Point:Type[0]{x:i32,y:i32,} #fn sum_point_with_descriptive_function_name:(point:Point)->(extra:i32)->i32{i32_add (i32_add point.x point.y) extra}",
            "sum_point_with_descriptive_function_name Point{x=20i32,y=21i32} 1i32",
            "\n        Point {\n",
        ),
        (
            "#fn add_with_descriptive_function_name:(first:i32)->(second:i32)->i32{i32_add first second}",
            "add_with_descriptive_function_name #if i32_eq 1i32 1i32{41i32} #else{0i32} 1i32",
            "\n        #if ",
        ),
    ] {
        let f = Fixture::new();
        f.put(
            "neco-package.json",
            r#"{"name":"compound-layout","felis-bin-entrypoints":["src/main.fe"]}"#,
        );
        f.put("src/main.fe", &format!("#use std_core::io::IO; #use std_core::primitive::i32::i32; #use std_core::primitive::i32::i32_add; #use std_core::primitive::i32::i32_eq; #entrypoint main; {declarations} #fn main:() #with IO{{#let result:i32={expression};#let _:()<-IO::sys_exit result;()}}"));
        let run = || {
            Command::new(format_compiler())
                .arg("run")
                .arg(&f.0)
                .output()
                .unwrap()
        };
        let before = run();
        assert_eq!(code(&before), 42, "{before:?}");
        let write = f.fmt(&f.0, &[]);
        assert_eq!(code(&write), 0, "{write:?}");
        let formatted = fs::read_to_string(f.0.join("src/main.fe")).unwrap();
        assert!(formatted.contains(required_layout), "{formatted}");
        let after = run();
        assert_eq!(code(&after), 42, "{after:?}");
        assert_eq!(before.stdout, after.stdout);
        assert_eq!(before.stderr, after.stderr);
        assert_eq!(code(&f.fmt(&f.0, &["--check"])), 0);
        let no_op = f.fmt(&f.0, &[]);
        assert_eq!(code(&no_op), 0, "{no_op:?}");
        assert!(no_op.stdout.is_empty(), "{no_op:?}");
    }
}

#[test]
fn compact_comment_and_compound_tail_preserve_executable_behavior() {
    let f = Fixture::new();
    f.put(
        "neco-package.json",
        r#"{"name":"compact-policy","felis-bin-entrypoints":["src/main.fe"]}"#,
    );
    f.put("src/main.fe", "#use std_core::io::IO; #use std_core::primitive::i32::i32; #use std_core::primitive::i32::i32_add; #use std_core::primitive::bool::bool; #entrypoint main;
#fn choose:(c:bool)->i32{/* leading 猫 */#if c{{40i32}}#else{2i32}/* trailing */}
#fn apply:(value:i32)->i32{identity ({value}) /* argument */}
#fn identity:(value:i32)->i32{{value}}
#fn main:() #with IO{#let result=i32_add (apply (choose true)) (choose false);#let _:()<-IO::sys_exit result;()}");
    let run = || {
        Command::new(format_compiler())
            .arg("run")
            .arg(&f.0)
            .output()
            .unwrap()
    };
    let before = run();
    assert_eq!(code(&before), 42, "{before:?}");
    assert_eq!(code(&f.fmt(&f.0, &["--check"])), 1);
    let write = f.fmt(&f.0, &[]);
    assert_eq!(code(&write), 0, "{write:?}");
    let formatted = fs::read_to_string(f.0.join("src/main.fe")).unwrap();
    assert!(
        formatted
            .contains("{ /* leading 猫 */ #if c { { 40i32 } } #else { 2i32 } /* trailing */ }"),
        "{formatted}"
    );
    assert!(
        formatted.contains("{ identity ({ value }) /* argument */ }"),
        "{formatted}"
    );
    let after = run();
    assert_eq!(code(&after), 42, "{after:?}");
    assert_eq!(before.stdout, after.stdout);
    assert_eq!(before.stderr, after.stderr);
    assert_eq!(code(&f.fmt(&f.0, &["--check"])), 0);
    let no_op = f.fmt(&f.0, &[]);
    assert_eq!(code(&no_op), 0, "{no_op:?}");
    assert!(no_op.stdout.is_empty());
}

#[test]
fn match_arm_goldens_use_public_check_write_check_and_noop() {
    let f = Fixture::new();
    f.put("neco-package.json", r#"{"name":"match-layout"}"#);
    let before = include_str!("../../neco-rs-parser/tests/fixtures/format/match-arms.before.fe");
    let expected = include_str!("../../neco-rs-parser/tests/fixtures/format/match-arms.after.fe");
    f.put("src/main.fe", before);
    let check = f.fmt(&f.0, &["--check"]);
    assert_eq!(code(&check), 1, "{check:?}");
    assert_eq!(fs::read_to_string(f.0.join("src/main.fe")).unwrap(), before);
    let write = f.fmt(&f.0, &[]);
    assert_eq!(code(&write), 0, "{write:?}");
    assert_eq!(
        fs::read_to_string(f.0.join("src/main.fe")).unwrap(),
        expected
    );
    assert_eq!(code(&f.fmt(&f.0, &["--check"])), 0);
    let noop = f.fmt(&f.0, &[]);
    assert_eq!(code(&noop), 0, "{noop:?}");
    assert!(noop.stdout.is_empty(), "{noop:?}");
}

#[test]
fn guarded_match_layout_preserves_execution_and_arrow_comment_attachment() {
    let f = Fixture::new();
    f.put(
        "neco-package.json",
        r#"{"name":"match-execution","felis-bin-entrypoints":["src/main.fe"]}"#,
    );
    f.put("src/main.fe", "#use std_core::io::IO; #use std_core::primitive::i32::i32; #use std_core::primitive::i32::i32_add; #use std_core::primitive::i32::i32_eq; #entrypoint main;
#fn combine_values_with_descriptive_function_name:(first:i32)->(second:i32)->i32{i32_add (i32_add first second) 1i32}
#fn main:() #with IO{#let result=#match (20i32,21i32){(first_value_with_descriptive_name,second_value_with_descriptive_name) #if i32_eq first_value_with_descriptive_name 20i32=>// result attachment 猫
combine_values_with_descriptive_function_name first_value_with_descriptive_name second_value_with_descriptive_name,_=>{#let fallback=0i32;fallback}};#let _:()<-IO::sys_exit result;()}");
    let run = || {
        Command::new(format_compiler())
            .arg("run")
            .arg(&f.0)
            .output()
            .unwrap()
    };
    let before = run();
    assert_eq!(code(&before), 42, "{before:?}");
    assert_eq!(code(&f.fmt(&f.0, &["--check"])), 1);
    let write = f.fmt(&f.0, &[]);
    assert_eq!(code(&write), 0, "{write:?}");
    let formatted = fs::read_to_string(f.0.join("src/main.fe")).unwrap();
    assert!(formatted.contains("=> // result attachment 猫\n            combine_values_with_descriptive_function_name\n"), "{formatted}");
    assert!(
        formatted.contains("\n            #if i32_eq"),
        "{formatted}"
    );
    let after = run();
    assert_eq!(code(&after), 42, "{after:?}");
    assert_eq!(before.stdout, after.stdout);
    assert_eq!(before.stderr, after.stderr);
    assert_eq!(code(&f.fmt(&f.0, &["--check"])), 0);
    let noop = f.fmt(&f.0, &[]);
    assert_eq!(code(&noop), 0, "{noop:?}");
    assert!(noop.stdout.is_empty());
}

#[test]
fn struct_field_layout_preserves_executable_nested_values() {
    let f = Fixture::new();
    f.put(
        "neco-package.json",
        r#"{"name":"struct-field-execution","felis-bin-entrypoints":["src/main.fe"]}"#,
    );
    f.put("src/main.fe", "#use std_core::io::IO; #use std_core::primitive::i32::i32; #use std_core::primitive::i32::i32_add; #entrypoint main;
#struct Inner:Type[0]{value:i32,} #struct Outer:Type[0]{inner:Inner,other:i32,}
#fn combine_values_with_descriptive_function_name:(first:i32)->(second:i32)->i32{i32_add first second}
#fn main:() #with IO{#let first_argument_with_descriptive_name=20i32;#let second_argument_with_descriptive_name=21i32;#let result=Outer{inner=Inner{value=// field attachment 猫
combine_values_with_descriptive_function_name first_argument_with_descriptive_name second_argument_with_descriptive_name},other={#let one=1i32;one}};#let code=i32_add result.inner.value result.other;#let _:()<-IO::sys_exit code;()}");
    let run = || {
        Command::new(format_compiler())
            .arg("run")
            .arg(&f.0)
            .output()
            .unwrap()
    };
    let before = run();
    assert_eq!(code(&before), 42, "{before:?}");
    assert_eq!(code(&f.fmt(&f.0, &["--check"])), 1);
    let write = f.fmt(&f.0, &[]);
    assert_eq!(code(&write), 0, "{write:?}");
    let formatted = fs::read_to_string(f.0.join("src/main.fe")).unwrap();
    assert!(formatted.contains("inner =\n            Inner {\n                value = // field attachment 猫\n                    combine_values_with_descriptive_function_name\n"), "{formatted}");
    assert!(
        formatted.contains("other =\n            {\n"),
        "{formatted}"
    );
    let after = run();
    assert_eq!(code(&after), 42, "{after:?}");
    assert_eq!(before.stdout, after.stdout);
    assert_eq!(before.stderr, after.stderr);
    assert_eq!(code(&f.fmt(&f.0, &["--check"])), 0);
    let noop = f.fmt(&f.0, &[]);
    assert_eq!(code(&noop), 0, "{noop:?}");
    assert!(noop.stdout.is_empty());
}
