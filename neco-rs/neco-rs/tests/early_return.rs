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
            "felis-return-{}-{}",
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
fn check(source: &str, expected: Result<i32, &str>) {
    check_resources(source, expected, None);
}
struct Resources<'a> {
    allocations: usize,
    faults: &'a [(usize, i32)],
    rc_counts: Option<(usize, usize, usize)>,
}
fn check_resources(source: &str, expected: Result<i32, &str>, observe: Option<Resources<'_>>) {
    check_case(source, expected, observe, None);
}
fn check_case(
    source: &str,
    expected: Result<i32, &str>,
    observe: Option<Resources<'_>>,
    stdout: Option<&[u8]>,
) {
    for native in [false, true] {
        let temp = Temp::new();
        let package = temp.0.join("package");
        fs::create_dir(&package).unwrap();
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("../..")
            .canonicalize()
            .unwrap();
        std::os::unix::fs::symlink(root.join("std"), temp.0.join("std")).unwrap();
        fs::write(
            package.join("neco-package.json"),
            format!(
                r#"{{"name":"early_return","felis-bin-entrypoints":["main.fe"]{}}}"#,
                if native {
                    r#", "native-link-mode":"libc-start""#
                } else {
                    ""
                }
            ),
        )
        .unwrap();
        fs::write(package.join("main.fe"), source).unwrap();
        let api = temp.0.join("api");
        let cli = temp.0.join("cli");
        let result = compile_path_to_elf(&package, &api);
        let args = vec![
            "neco-rs".into(),
            "build".into(),
            package.to_string_lossy().into_owned(),
            "--output".into(),
            cli.to_string_lossy().into_owned(),
        ];
        let cli_result = run_cli(args);
        match expected {
            Ok(code) => {
                result.unwrap_or_else(|error| panic!("{error}\nsource:\n{source}"));
                cli_result.unwrap();
                assert_eq!(fs::read(&api).unwrap(), fs::read(&cli).unwrap());
                for binary in [&api, &cli] {
                    let output = Command::new(binary).output().unwrap();
                    assert_eq!(output.status.code(), Some(code));
                    if let Some(stdout) = stdout {
                        assert_eq!(output.stdout, stdout);
                    }
                }
                if let Some(Resources {
                    allocations,
                    faults,
                    rc_counts,
                }) = &observe
                {
                    let trace = root.join("tests/testcases/owned-memory/trace.py");
                    let output = Command::new("python3")
                        .arg(&trace)
                        .arg(&api)
                        .args(["0", "0", "--program-only"])
                        .output()
                        .unwrap();
                    assert!(output.status.success(), "{output:?}");
                    let report = String::from_utf8(output.stdout).unwrap();
                    for (name, count) in [
                        ("allocations", *allocations),
                        ("frees", *allocations),
                        ("live", 0),
                        ("exit", usize::try_from(code).unwrap()),
                    ] {
                        assert_eq!(field(&report, name), count, "{report}");
                    }
                    eprintln!("RETURN RESOURCES native={native}: {report}");
                    if let Some((initializes, retains, releases)) = rc_counts {
                        let output = Command::new("python3")
                            .arg(root.join("tests/testcases/owned-memory/trace-rc-counts.py"))
                            .arg(&api)
                            .args(["32", "--program-only"])
                            .output()
                            .unwrap();
                        assert!(output.status.success(), "{output:?}");
                        let report = String::from_utf8(output.stdout).unwrap();
                        for (field, count) in [
                            ("initializes", *initializes),
                            ("retains", *retains),
                            ("releases", *releases),
                        ] {
                            assert_eq!(self::field(&report, field), count, "{report}");
                        }
                        eprintln!("RETURN RC native={native}: {report}");
                    }
                    for (index, (live, signal)) in faults.iter().enumerate() {
                        let output = Command::new("python3")
                            .arg(&trace)
                            .arg(&api)
                            .arg((index + 1).to_string())
                            .arg(live.to_string())
                            .arg("--program-only")
                            .output()
                            .unwrap();
                        assert!(output.status.success(), "fault {}: {output:?}", index + 1);
                        let report = String::from_utf8(output.stdout).unwrap();
                        if *signal == 0 {
                            assert_eq!(field(&report, "exit"), 101, "{report}");
                        } else {
                            assert_eq!(
                                field(&report, "signal"),
                                usize::try_from(*signal).unwrap(),
                                "{report}"
                            );
                        }
                        assert_eq!(field(&report, "live"), *live, "{report}");
                        assert_eq!(field(&report, "attempts"), index + 1, "{report}");
                        assert_eq!(field(&report, "allocations"), index, "{report}");
                        eprintln!("RETURN ENOMEM native={native} site={}: {report}", index + 1);
                    }
                }
            }
            Err(message) => {
                let diagnostic = result.unwrap_err().to_string();
                assert!(diagnostic.contains(message), "{diagnostic}");
                assert_eq!(cli_result.unwrap_err().to_string(), diagnostic);
                assert!(!api.exists());
                assert!(!cli.exists());
            }
        }
    }
}
#[test]
fn early_return_scalar() {
    check(
        "#entrypoint main; #fn f : i32 { #return 37i32; } #fn main : () #with IO { #let n = f; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
}
#[test]
fn early_return_control() {
    check(
        "#entrypoint main; #fn f : (x : i32) -> i32 { #if i32_eq x 0i32 { #return 17i32; }; 37i32 } #fn main : () #with IO { #let n = f 1i32; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
    check(
        "#entrypoint main; #fn f : (x : i32) -> i32 { #if i32_eq x 0i32 { #return 37i32; } #else { #return 19i32; }; } #fn main : () #with IO { #let n = f 0i32; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
    check(
        "#entrypoint main; #fn f : i32 { #loop { #loop { #return 37i32; }; }; } #fn main : () #with IO { #let n = f; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
}
#[test]
fn early_return_rejects_invalid_source() {
    for (body, message) in [
        ("#return true;", "expected i32, got bool"),
        ("#return;", "return operand"),
        ("#return 37i32; 0i32", "unreachable"),
        ("#return 37i32; #let n = 0i32;", "unreachable"),
        (
            "#let a = arrayvl_new i32 1i32; #return 37i32;",
            "unconsumed",
        ),
    ] {
        check(
            &format!("#entrypoint main; #fn unused : i32 {{ {body} }} #fn main : () {{ () }}"),
            Err(message),
        );
    }
}
#[test]
fn early_return_recursion_and_metadata() {
    check(
        "#entrypoint main; #fn f : (n:i32)->i32 { #if i32_eq n 0i32 { #return 37i32; }; #return (f (i32_sub n 1i32)); } #fn main : () #with IO { #let n=f 4i32; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
    check(
        "#entrypoint main; #fn f : (n:i32)->i32 { #if i32_eq n 0i32 { #return 37i32; }; g (i32_sub n 1i32) } #fn g : (n:i32)->i32 { #return (f n); } #fn main : () #with IO { #let n=f 4i32; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
    check(
        "#entrypoint main; #fn meta : (T:Type[0])->Type[0] { #return T; } #fn id : (T:Type[0])->(x:T)->T { #return x; } #fn main : () #with IO { #let T=meta i32; #let n=id T 37i32; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
    check(
        "#fn meta : (T:Type[0])->Type[0] { #return T; } #struct Info : Type[0] { kind:Type[0], value:i32, } #fn make : (n:i32)->Info { #if i32_eq n 0i32 { #return (Info {kind=meta i32,value=37i32}); }; Info {kind=meta i32,value=n} } #entrypoint main; #fn main : () #with IO { #let p=make 0i32; #let n: p.kind = p.value; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
}
#[test]
fn early_return_owned_values() {
    check(
        "#fn f : (a:ArrayVL i32)->ArrayVL i32 { #return a; } #entrypoint main; #fn main : () #with IO { #let a=arrayvl_new i32 1i32; #let a=f a; array_free a; #let _ : () <- IO::sys_exit 37i32; () }",
        Ok(37),
    );
    check(
        "#fn f : (r:Rc i32)->Rc i32 { #loop (r:Rc i32=r) { #return r; }; } #entrypoint main; #fn main : () #with IO { #let r=f (rc_new i32 37i32); #let (r,n)=rc_read i32 r; rc_release i32 r; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
    check(
        "#fn f : (n:i32)->(ArrayVL i32, Rc i32) { #let a=arrayvl_new i32 1i32; #let r=rc_new i32 n; #return (a,r); } #entrypoint main; #fn main : () #with IO { #let (a,r)=f 37i32; array_free a; #let (r,n)=rc_read i32 r; rc_release i32 r; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
}
#[test]
fn early_return_operand_control() {
    check(
        "#fn f : i32 { #let n = #loop { #return ({ #break 37i32; }); }; n } #entrypoint main; #fn main : () #with IO { #let n=f; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
    check(
        "#fn f : i32 { #loop (n:i32=0i32) { #if i32_eq n 0i32 { #return ({ #continue 1i32; }); }; #return 37i32; } } #entrypoint main; #fn main : () #with IO { #let n=f; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
}
#[test]
fn early_return_checks_unselected_arms_and_ptx() {
    check(
        "#fn f : i32 { #if true { #return 37i32; } #else { #return false; }; } #entrypoint main; #fn main : () { () }",
        Err("expected i32, got bool"),
    );
    check(
        "#fn f : i32 { #if true { #return 37i32; } #else { #let a=arrayvl_new i32 1i32; #return 19i32; }; } #entrypoint main; #fn main : () { () }",
        Err("unconsumed"),
    );
    check(
        "#fn f : i32 #with PTX { #return 37i32; } #compile_ptx f #to ptx; #entrypoint main; #fn main : () { () }",
        Err("#return is not supported"),
    );
}
#[test]
fn early_return_resource_counts_and_allocation_faults() {
    check_resources(
        r#"
#use std_core::primitive::rc::Rc;
#use std_core::primitive::rc::rc_new;
#use std_core::primitive::rc::rc_read;
#use std_core::primitive::rc::rc_share;
#use std_core::primitive::rc::rc_release;
#use std_core::string::String;
#use std_core::string::string_new;
#use std_core::string::string_free;
#fn forward : (a:ArrayVL i32)->(s:String)->(r:Rc i32)->(ArrayVL i32,String,Rc i32) {
    #return (a,s,r);
}
#entrypoint main;
#fn main : () #with IO {
    #let a=arrayvl_new i32 1i32;
    #let s=string_new 1i32;
    #let r=rc_new i32 37i32;
    #let (r,extra)=rc_share i32 r;
    rc_release i32 extra;
    #let (a,s,r)=forward a s r;
    array_free a;
    string_free s;
    #let (r,n)=rc_read i32 r;
    rc_release i32 r;
    #let _ : () <- IO::sys_exit n;
    ()
}
"#,
        Ok(37),
        Some(Resources {
            allocations: 5,
            faults: &[(0, 4), (1, 4), (2, 0), (3, 0), (4, 0)],
            rc_counts: Some((1, 1, 2)),
        }),
    );
}
#[test]
fn early_return_nested_operands_and_unit() {
    check(
        "#fn f:i32 { #return (i32_add ({ #return 37i32; }) 0i32); } #entrypoint main; #fn main:() #with IO { #let n=f; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
    check("#entrypoint main; #fn main:() { #return (); }", Ok(0));
    check(
        "#type Choice:Type[0] { yes:Choice,no:Choice, } #fn f:(n:Choice)->i32 { #match n { Choice::yes => { #return 37i32; }, Choice::no => { #return 19i32; }, } } #entrypoint main; #fn main:() #with IO { #let n=f Choice::yes; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
    check(
        "#entrypoint main; #fn main:() { #let a=arrayvl_new i32 1i32; array_free a; #return a; }",
        Err("reused at"),
    );
}
#[test]
fn early_return_effect_order_and_once() {
    check_case(
        r#"
#fn first : i32 #with IO {
    #return ({
        #let stdout <- IO::stdout;
        #let _ <- IO::sys_write stdout "a" 1i32;
        37i32
    });
}
#entrypoint main;
#fn main : () #with IO {
    #let n <- first;
    #let stdout <- IO::stdout;
    #let _ <- IO::sys_write stdout "b" 1i32;
    #let _ : () <- IO::sys_exit (i32_sub (i32_add n n) 37i32);
    ()
}
"#,
        Ok(37),
        None,
        Some(b"ab"),
    );
    check(
        "#fn f:i32 #with IO { #return (IO::argc ()); } #entrypoint main; #fn main:() { () }",
        Err("return operand IO must be bound with <-"),
    );
    check(
        "#return 37i32; #entrypoint main; #fn main:() { () }",
        Err("expected"),
    );
}
#[test]
fn early_return_recursive_owner_alternatives() {
    check(
        r#"
#fn meta : (T:Type[0])->Type[0] { #return T; }
#struct Info : Type[0] { kind:Type[0], value:i32, }
#type Chain : Type[0] { end:Chain, link:Info -> Rc Chain -> Chain, }
#use early_return::seed;
#fn seed : Rc Chain { rc_new Chain Chain::end }
#fn build : (n:i32)->Rc Chain {
    #if i32_eq n 0i32 { #return seed; };
    #return (rc_new Chain (Chain::link (Info {kind=meta i32,value=37i32}) (build (i32_sub n 1i32))));
}
#entrypoint main;
#fn main:() #with IO {
    #let r=build 2i32;
    rc_release Chain r;
    rc_release Chain seed;
    #let _ : () <- IO::sys_exit 37i32;
    ()
}
"#,
        Ok(37),
    );
}
#[test]
fn early_return_guard_and_unselected_effect_rejection() {
    check(
        "#fn f:(n:bool)->i32 { #match n { true #if ({ #return 37i32; }) => 37i32, _ => 0i32, } } #entrypoint main; #fn main:() { () }",
        Err("guard cannot"),
    );
    check(
        "#fn f:i32 { #if true { #return 37i32; } #else { #return (IO::argc ()); }; } #entrypoint main; #fn main:() { () }",
        Err("return operand IO must be bound with <-"),
    );
}

#[test]
fn early_return_nonreturning_operands() {
    check(
        "#fn f:(n:i32)->i32 { #if i32_eq n 0i32 { #return (#loop {}); }; #return 37i32; } #entrypoint main; #fn main:() #with IO { #let n=f 1i32; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
    check(
        "#fn f:i32 #with IO { #return ({ #let _ : () <- IO::sys_exit 37i32; }); } #entrypoint main; #fn main:() #with IO { #let _ <- f; () }",
        Ok(37),
    );
    check(
        "#fn f:i32 #with IO { #return ({ IO::argc () }); } #entrypoint main; #fn main:() { () }",
        Err("return operand IO must be bound with <-"),
    );
    check(
        "#fn f:i32 { #return ({ #let n <- IO::argc (); n }); } #entrypoint main; #fn main:() { () }",
        Err("requires IO"),
    );
}

#[test]
fn early_return_io_function_shadowing_is_lexical() {
    check(
        "#fn effect:i32 #with IO { 19i32 } #fn f:i32 { #let effect=37i32; #return effect; } #entrypoint main; #fn main:() #with IO { #let n=f; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
    check(
        "#fn effect:i32 #with IO { 19i32 } #fn f:i32 { #return ({ #let effect=37i32; effect }); } #entrypoint main; #fn main:() #with IO { #let n=f; #let _ : () <- IO::sys_exit n; () }",
        Ok(37),
    );
    check(
        "#fn effect:i32 #with IO { 19i32 } #fn f:i32 #with IO { #return effect; } #entrypoint main; #fn main:() { () }",
        Err("return operand IO must be bound with <-"),
    );
}

// Conformance additions cover interactions absent from the single-operand and
// single-owner return regressions above. Both startup modes and API/CLI run via
// the existing helper; successful exits alone must not replace the trap controls.
#[test]
fn early_return_skips_later_call_tuple_and_boolean_operands() {
    let cases = [
        // The later argument would divide by zero if evaluated before return.
        "i32_add ({ #return 37i32; }) (i32_div 1i32 0i32)",
        // Already evaluated scalar tuple fields need no cleanup; the third
        // field must not execute the signed overflow division.
        "{ #let (a,b,c) = (7i32, (#if flag { #return 37i32; } #else { 11i32 }), (i64_div -9223372036854775808i64 -1i64)); i32_add a b }",
        // Unselected boolean operands neither return nor perform division.
        "{ #let x = bool_and false ({ #return 19i32; }); #let y = bool_or true (i32_eq (i32_div 1i32 0i32) 0i32); 37i32 }",
        "{ #let x = bool_or true ({ #return 19i32; }); #let y = bool_and false (i32_eq (i32_mod 1i32 0i32) 0i32); 37i32 }",
        // Selected RHS return exits the function, rather than only the bool.
        "{ #let x = bool_and true ({ #return 37i32; }); 19i32 }",
        "{ #let x = bool_or false ({ #return 37i32; }); 19i32 }",
    ];
    for body in cases {
        check(
            &format!(
                "#fn f:(flag:bool)->i32 {{ {body} }} #entrypoint main; #fn main:() #with IO {{ #let _ <- IO::sys_exit (f true); () }}"
            ),
            Ok(37),
        );
    }
}

#[test]
fn early_return_owner_branch_preserves_only_normal_continuation() {
    for flag in ["true", "false"] {
        let expected = if flag == "true" { 1 } else { 3 };
        check_resources(
            &format!(
                r#"
#fn choose : (flag:bool)->(left:ArrayVL i32)->(right:ArrayVL i32)->ArrayVL i32 {{
    #if flag {{ array_free right; #return left; }};
    array_free left;
    right
}}
#entrypoint main;
#fn main:() #with IO {{
    #let a=choose {flag} (arrayvl_new i32 1i32) (arrayvl_new i32 3i32);
    #let (a,n)=array_len a;
    array_free a;
    #let _ <- IO::sys_exit n;
    ()
}}
"#
            ),
            Ok(expected),
            Some(Resources {
                allocations: 2,
                faults: &[],
                rc_counts: None,
            }),
        );
    }
    // A loop state is transferred by return on one path and by continue on
    // the other; the outer caller then consumes the returned owner once.
    for initial in [0, 2] {
        check_resources(
            &format!(
                r#"
#fn advance : (n:i32)->(a:ArrayVL i32)->ArrayVL i32 {{
    #loop (i:i32=n) (a:ArrayVL i32=a) {{
        #if i32_eq i 0i32 {{ #return a; }};
        #continue (i32_sub i 1i32) a;
    }}
}}
#entrypoint main;
#fn main:() #with IO {{
    #let a=advance {initial}i32 (arrayvl_new i32 3i32);
    #let (a,n)=array_len a;
    array_free a;
    #let _ <- IO::sys_exit n;
    ()
}}
"#
            ),
            Ok(3),
            Some(Resources {
                allocations: 1,
                faults: &[],
                rc_counts: None,
            }),
        );
    }
}

#[test]
fn early_return_owner_branches_still_check_unused_paths() {
    for body in [
        // Returning left does not implicitly free the other owner.
        "#if flag { #return left; }; array_free left; right",
        // The normal arm cannot reuse the owner it has already consumed.
        "#if flag { array_free right; #return left; }; array_free left; array_free left; right",
        // Even a literal-false return arm must consume its other live owner.
        "#if false { #return left; }; array_free left; right",
    ] {
        check(
            &format!(
                "#fn unused:(flag:bool)->(left:ArrayVL i32)->(right:ArrayVL i32)->ArrayVL i32 {{ {body} }} #entrypoint main; #fn main:() {{ () }}"
            ),
            Err(if body.contains("array_free left; array_free left") {
                "reused at"
            } else {
                "unconsumed"
            }),
        );
    }
}

#[test]
fn early_return_tuple_fields_preserve_effect_prefix_and_skip_suffix() {
    for (flag, code, stdout) in [
        ("true", 37, b"abd".as_slice()),
        ("false", 6, b"abcd".as_slice()),
    ] {
        check_case(
            &format!(
                r#"
#fn fields:(flag:bool)->i32 #with IO {{
    #let stdout <- IO::stdout;
    #let (a,b,c) <- (
        {{ #let _ <- IO::sys_write stdout "a" 1i32; 1i32 }},
        {{ #let _ <- IO::sys_write stdout "b" 1i32; #if flag {{ #return 37i32; }} #else {{ 2i32 }} }},
        {{ #let _ <- IO::sys_write stdout "c" 1i32; 3i32 }}
    );
    i32_add (i32_add a b) c
}}
#entrypoint main;
#fn main:() #with IO {{
    #let n <- fields {flag};
    #let stdout <- IO::stdout;
    #let _ <- IO::sys_write stdout "d" 1i32;
    #let _ <- IO::sys_exit n;
    ()
}}
"#
            ),
            Ok(code),
            None,
            Some(stdout),
        );
    }
}

#[test]
fn early_return_unconditional_tuple_fields() {
    // The original reachable lowering gap, plus first/last and nested fields.
    for body in [
        "#let (a,b,c) = (7i32, ({ #return 37i32; }), 0i32); i32_add a b",
        "#let (a,b) = (({ #return 37i32; }), (i32_div 1i32 0i32)); i32_add a b",
        "#let (a,b) = (7i32, ({ #return 37i32; })); i32_add a b",
        "#let (a,(b,c)) = (7i32, (({ #return 37i32; }), (i32_div 1i32 0i32))); i32_add a b",
    ] {
        check(
            &format!(
                "#fn f:i32 {{ {body} }} #entrypoint main; #fn main:() #with IO {{ #let _ <- IO::sys_exit f; () }}"
            ),
            Ok(37),
        );
    }
}

#[test]
fn early_return_unconditional_tuple_effect_order() {
    for (fields, stdout) in [
        (
            r#"({ #let _ <- IO::sys_write stdout "a" 1i32; #return 37i32; }, { #let _ <- IO::sys_write stdout "b" 1i32; 2i32 }, { #let _ <- IO::sys_write stdout "c" 1i32; 3i32 })"#,
            b"ad".as_slice(),
        ),
        (
            r#"({ #let _ <- IO::sys_write stdout "a" 1i32; 1i32 }, { #let _ <- IO::sys_write stdout "b" 1i32; #return 37i32; }, { #let _ <- IO::sys_write stdout "c" 1i32; 3i32 })"#,
            b"abd".as_slice(),
        ),
        (
            r#"({ #let _ <- IO::sys_write stdout "a" 1i32; 1i32 }, { #let _ <- IO::sys_write stdout "b" 1i32; 2i32 }, { #let _ <- IO::sys_write stdout "c" 1i32; #return 37i32; })"#,
            b"abcd".as_slice(),
        ),
        // The nested tuple also has no runtime layout. Neither its suffix nor
        // the outer suffix may execute; the caller must still continue once.
        (
            r#"({ #let _ <- IO::sys_write stdout "a" 1i32; 1i32 }, ({ #let _ <- IO::sys_write stdout "b" 1i32; #return 37i32; }, { #let _ <- IO::sys_write stdout "c" 1i32; 3i32 }), { #let _ <- IO::sys_write stdout "x" 1i32; 4i32 })"#,
            b"abd".as_slice(),
        ),
    ] {
        check_case(
            &format!(
                r#"
#fn f:i32 #with IO {{
    #let stdout <- IO::stdout;
    #let ignored <- {fields};
    19i32
}}
#entrypoint main;
#fn main:() #with IO {{
    #let n <- f;
    #let stdout <- IO::stdout;
    #let _ <- IO::sys_write stdout "d" 1i32;
    #let _ <- IO::sys_exit n;
    ()
}}
"#
            ),
            Ok(37),
            None,
            Some(stdout),
        );
    }
}

#[test]
fn early_return_unconditional_tuple_owner_transfer() {
    // Consume one owner in the evaluated prefix, transfer the second through
    // the return operand, and never allocate the suffix owner. The source
    // checker still checks the (unexecuted) normal continuation.
    check_resources(
        r#"
#fn f:(left:ArrayVL i32)->(right:ArrayVL i32)->ArrayVL i32 {
    #let (_,_,skipped) = (
        { array_free left; () },
        { #return right; },
        arrayvl_new i32 19i32
    );
    skipped
}
#entrypoint main;
#fn main:() #with IO {
    #let a=f (arrayvl_new i32 1i32) (arrayvl_new i32 3i32);
    #let (a,n)=array_len a;
    array_free a;
    #let _ <- IO::sys_exit n;
    ()
}
"#,
        Ok(3),
        Some(Resources {
            allocations: 2,
            faults: &[],
            rc_counts: None,
        }),
    );
}

#[test]
fn early_return_unconditional_tuple_keeps_source_checks() {
    for (body, diagnostic) in [
        // The return edge cannot discard another named owner, even if a later
        // tuple operand would have consumed it.
        (
            "#let (_,_,c) = ((), ({ #return 37i32; }), ({ array_free a; 0i32 })); 0i32",
            "unconsumed",
        ),
        (
            "#let (_,_,c) = (({ array_free a; () }), ({ #return 37i32; }), ({ array_free a; 0i32 })); 0i32",
            "reused at",
        ),
        // A dead suffix is still source checked for return type and effects.
        (
            "array_free a; #let (_,_,c) = ((), ({ #return 37i32; }), ({ #return false; })); 0i32",
            "expected i32, got bool",
        ),
        (
            "array_free a; #let (_,_,c) = ((), ({ #return 37i32; }), (IO::argc ())); 0i32",
            "IO expression must be bound with <-",
        ),
    ] {
        // An unused definition does not bypass source checking.
        check(
            &format!(
                "#fn unused:(a:ArrayVL i32)->i32 {{ {body} }} #entrypoint main; #fn main:() {{ () }}"
            ),
            Err(diagnostic),
        );
    }
}

#[test]
fn early_return_unconditional_tuple_does_not_drop_prefix_owner() {
    check(
        "#fn f:i32 { #let (a,b) = (arrayvl_new i32 1i32, ({ #return 37i32; })); array_free a; 0i32 } #entrypoint main; #fn main:() #with IO { #let _ <- IO::sys_exit f; () }",
        Err("unconsumed owners at return"),
    );
}

#[test]
fn early_return_unconditional_tuple_operand_can_escape_to_loop() {
    check(
        "#fn f:i32 { #return (#loop { #let (_,_) = (7i32, ({ #break 37i32; })); }); } #entrypoint main; #fn main:() #with IO { #let _ <- IO::sys_exit f; () }",
        Ok(37),
    );
    check(
        "#fn f:i32 { #loop (n:i32=0i32) { #if i32_eq n 0i32 { #let (_,_) = (7i32, ({ #continue 1i32; })); }; #return 37i32; } } #entrypoint main; #fn main:() #with IO { #let _ <- IO::sys_exit f; () }",
        Ok(37),
    );
}

#[test]
fn early_return_unconditional_tuple_keeps_metadata_and_branch_returns() {
    check(
        "#fn f:(T:Type[0])->i32 { #let (_,_) = (T, ({ #return 37i32; })); 0i32 } #entrypoint main; #fn main:() #with IO { #let _ <- IO::sys_exit (f i32); () }",
        Ok(37),
    );
    for (flag, expected) in [("true", 37), ("false", 19)] {
        check(
            &format!(
                r#"
#fn f:(flag:bool)->i32 {{
    #if flag {{
        #let (_,_) = (({{ #return 37i32; }}), (i32_div 1i32 0i32));
    }} #else {{
        #let (_,_) = (({{ #return 19i32; }}), (i32_div 1i32 0i32));
    }};
    0i32
}}
#entrypoint main;
#fn main:() #with IO {{ #let _ <- IO::sys_exit (f {flag}); () }}
"#
            ),
            Ok(expected),
        );
    }
}

#[test]
fn early_return_unconditional_tuple_returns_multiple_owners() {
    check_resources(
        r#"
#fn f:(a:ArrayVL i32)->(b:ArrayVL i32)->(ArrayVL i32,ArrayVL i32) {
    #let (_,_) = (7i32, ({ #return (a,b); }));
    (arrayvl_new i32 19i32,arrayvl_new i32 23i32)
}
#entrypoint main;
#fn main:() #with IO {
    #let (a,b)=f (arrayvl_new i32 3i32) (arrayvl_new i32 7i32);
    #let (a,n)=array_len a;
    #let (b,m)=array_len b;
    array_free a;
    array_free b;
    #let _ <- IO::sys_exit (i32_add n m);
    ()
}
"#,
        Ok(10),
        Some(Resources {
            allocations: 2,
            faults: &[],
            rc_counts: None,
        }),
    );
}

#[test]
fn builtin_never_transfers_owner_and_preserves_explicit_cleanup() {
    check_resources(
        r#"
        #use std_core::primitive::never::never;
        #fn stop : (a:ArrayVL i32) -> never #with IO {
            array_free a;
            #let _ <- IO::sys_exit 37i32;
            ()
        }
        #entrypoint main;
        #fn main : () #with IO {
            #let a = arrayvl_new i32 3i32;
            #let _ <- stop a;
            ()
        }
    "#,
        Ok(37),
        Some(Resources {
            allocations: 1,
            faults: &[],
            rc_counts: None,
        }),
    );
}

#[test]
fn builtin_never_owner_branch_keeps_only_normal_continuation() {
    for flag in ["true", "false"] {
        check_resources(
            &format!(
                r#"
            #use std_core::primitive::never::never;
            #fn stop : (a:ArrayVL i32) -> never #with IO {{
                array_free a;
                #let _ <- IO::sys_exit 37i32;
                ()
            }}
            #fn choose : (a:ArrayVL i32) -> (flag:bool) -> ArrayVL i32 #with IO {{
                #if flag {{ #let _ <- stop a; () }} #else {{ a }}
            }}
            #entrypoint main;
            #fn main : () #with IO {{
                #let a = arrayvl_new i32 3i32;
                #let a <- choose a {flag};
                array_free a;
                #let _ <- IO::sys_exit 42i32;
                ()
            }}
        "#
            ),
            Ok(if flag == "true" { 37 } else { 42 }),
            Some(Resources {
                allocations: 1,
                faults: &[],
                rc_counts: None,
            }),
        );
    }
}

#[test]
fn builtin_never_metadata_owner_argument_and_capture_preserve_cleanup() {
    for capture in [false, true] {
        let declaration = if capture {
            r#"
                #use early_return::context;
                #fn context : Context { Context { ty = never, code = 37i32 } }
                #fn stop : (a:ArrayVL i32) -> never #with IO {
                    #let T : Type[0] = context.ty;
                    array_free a;
                    #let stdout <- IO::stdout;
                    #let _ <- IO::sys_write stdout "b" 1i32;
                    #let _ <- IO::sys_exit context.code;
                    ()
                }
            "#
        } else {
            r#"
                #struct Packet : Type[0] { ty : Type[0], data : ArrayVL i32, }
                #fn stop : (p:Packet) -> never #with IO {
                    #let Packet { ty = T, data = a } = p;
                    array_free a;
                    #let stdout <- IO::stdout;
                    #let _ <- IO::sys_write stdout "b" 1i32;
                    #let _ <- IO::sys_exit 37i32;
                    ()
                }
            "#
        };
        let argument = if capture {
            "a"
        } else {
            "(Packet { ty = never, data = a })"
        };
        check_case(
            &format!(
                r#"
            #use std_core::primitive::never::never;
            #struct Context : Type[0] {{ ty : Type[0], code : i32, }}
            {declaration}
            #entrypoint main;
            #fn main : () #with IO {{
                #let a = arrayvl_new i32 3i32;
                #let stdout <- IO::stdout;
                #let _ <- IO::sys_write stdout "a" 1i32;
                #let _ <- stop {argument};
                #let _ <- IO::sys_write stdout "c" 1i32;
                ()
            }}
        "#
            ),
            Ok(37),
            Some(Resources {
                allocations: 1,
                faults: &[],
                rc_counts: None,
            }),
            Some(b"ab"),
        );
    }
}

#[test]
fn builtin_never_process_mixed_adt_argument_preserves_release_rights() {
    check_resources(
        r#"
            #use std_core::primitive::never::never;
            #type Bundle : Type[0] { wrap : (ArrayVL i32,ArrayVL i32,Rc i32) -> Bundle, }
            #use early_return::seed;
            #fn seed : ArrayVL i32 { arrayvl_new i32 3i32 }
            #fn stop : (bundle:Bundle) -> never #with IO {
                #match bundle {
                    Bundle::wrap (a,b,r) => {
                        #let (a,n) = array_len a;
                        #let (b,m) = array_len b;
                        #let (r,k) = rc_read i32 r;
                        array_free a;
                        array_free b;
                        rc_release i32 r;
                        #let _ <- IO::sys_exit (i32_add (i32_add n m) k);
                        ()
                    },
                }
            }
            #entrypoint main;
            #fn main : () #with IO {
                #let b = arrayvl_new i32 4i32;
                #let r = rc_new i32 30i32;
                #let bundle = Bundle::wrap (seed,b,r);
                #let _ <- stop bundle;
                ()
            }
        "#,
        Ok(37),
        Some(Resources {
            allocations: 4,
            faults: &[],
            rc_counts: Some((1, 0, 1)),
        }),
    );
}
