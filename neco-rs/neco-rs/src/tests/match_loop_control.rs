use super::codegen_cli::{parse_inline_binary_package, run_source_module};
use crate::{compiler_pipeline::lower_package_to_ssa, lowering::source_ssa::SourceModule};

const CHOICE: &str = "#type Choice : Type[0] { left : i32 -> Choice, right : i32 -> Choice, }";
const OWNED: &str =
    "#type Choice : Type[0] { left : ArrayVL i32 -> Choice, right : ArrayVL i32 -> Choice, }";
fn compile(decls: &str, body: &str) -> crate::Result<SourceModule> {
    lower_package_to_ssa(&parse_inline_binary_package(
        "match-loop-control",
        &format!("{decls} #entrypoint main; #fn main : () #with IO {{ {body} () }}"),
    ))
}
fn run(decls: &str, body: &str, expected: i32) {
    let program = compile(decls, body).unwrap_or_else(|e| panic!("{body}\n{e}"));
    assert_eq!(
        run_source_module(&program, "match-loop-control"),
        expected,
        "{body}"
    );
}

#[test]
fn match_loop_control_copy_all_arms_and_positions() {
    for variant in ["left", "right"] {
        for position in ["statement", "let", "tail"] {
            let expr = "#match c { Choice::left n => { #break n; }, Choice::right n => { #break (i32_add n 1i32); }, }";
            let expr = match position {
                "statement" => format!("{expr};"),
                "let" => format!("#let impossible : i64 = ({expr});"),
                _ => expr.into(),
            };
            run(
                CHOICE,
                &format!(
                    "#let c = Choice::{variant} 41i32; #let x = #loop (c : Choice = c) {{ {expr} }}; #let _ : () <- IO::sys_exit x;"
                ),
                if variant == "left" { 41 } else { 42 },
            );
        }
    }
}

#[test]
fn match_loop_control_copy_partial_and_nested() {
    for variant in ["left", "right"] {
        for reverse in [false, true] {
            let arms = if reverse {
                "Choice::right n => n, Choice::left n => { #break n; },"
            } else {
                "Choice::left n => { #break n; }, Choice::right n => n,"
            };
            run(
                CHOICE,
                &format!(
                    "#let x = #loop (c : Choice = Choice::{variant} 42i32) {{ #let n : i32 = #match c {{ {arms} }}; #break n; }}; #let _ : () <- IO::sys_exit x;"
                ),
                42,
            );
        }
    }
    run(
        CHOICE,
        r#"
        #let x = #loop (c : Choice = Choice::left 0i32) (a : i32 = 3i32) (b : i32 = 8i32) {
            #match c {
                Choice::left n => {
                    #let ignored = #loop { #break 99i32; };
                    #if i32_eq n 0i32 { #continue (Choice::right 1i32) b a; };
                    #break 100i32;
                },
                Choice::right n => ({ #match (a,b) { pair => { #let (x,y) = pair; #break (i32_add (i32_mul x 10i32) y); }, } }),
            }
        };
        #let _ : () <- IO::sys_exit x;
    "#,
        83,
    );
}

#[test]
fn match_loop_control_unit_static_and_tuple() {
    run(
        "",
        "#loop { #match (1i32,2i32) { pair => { #break; }, }; }; #let _ : () <- IO::sys_exit 42i32;",
        42,
    );
    run(
        CHOICE,
        "#loop { #match Choice::left 1i32 { Choice::left n => { #loop { #break; }; #break; }, Choice::right n => { #continue; }, }; }; #let _ : () <- IO::sys_exit 42i32;",
        42,
    );
    run(
        "",
        "#let x = #loop { #match () { _ => (#if true { #break 42i32; } #else { #break 1i32; }), } }; #let _ <- IO::sys_exit x;",
        42,
    );
    // Nullary variants use the same runtime Copy ADT representation.
    run(
        "#type Only : Type[0] { only : Only, }",
        "#let x = #loop { #let never : i32 = #match Only::only { Only::only => { #break 42i32; }, }; }; #let _ : () <- IO::sys_exit x;",
        42,
    );
}

#[test]
fn match_loop_control_owned_payload_edges() {
    for variant in ["left", "right"] {
        run(
            OWNED,
            &format!(
                r#"
            #let a = arrayvl_new i32 1i32;
            #let a = array_set a 0i32 42i32;
            #let a = #loop (c : Choice = Choice::{variant} a) {{
                #match c {{
                    Choice::left a => {{ #continue (Choice::right a); }},
                    Choice::right a => {{ #break a; }},
                }}
            }};
            #let (a,x) = array_get a 0i32;
            array_free a;
            #let _ : () <- IO::sys_exit x;
        "#
            ),
            42,
        );
        run(
            OWNED,
            &format!(
                r#"
            #let a = arrayvl_new i32 1i32;
            #let a = array_set a 0i32 42i32;
            #let a = #loop (c : Choice = Choice::{variant} a) {{
                #let a = #match c {{ Choice::left a => {{ #break a; }}, Choice::right a => a, }};
                #break a;
            }};
            #let (a,x) = array_get a 0i32; array_free a;
            #let _ : () <- IO::sys_exit x;
        "#
            ),
            42,
        );
    }
}

#[test]
fn match_loop_control_rejects_invalid_edges() {
    let cases = [
        ("", "#match () { _ => { #break; }, };"),
        ("#fn bad : () { #break; }", "#loop { bad; #break; };"),
        (
            CHOICE,
            "#loop (c : Choice = Choice::left 0i32) { #match c { Choice::left n => { #continue; }, Choice::right n => { #break; }, }; };",
        ),
        (
            CHOICE,
            "#loop (c : Choice = Choice::left 0i32) { #match c { Choice::left n => { #continue 1i32; }, Choice::right n => { #break; }, }; };",
        ),
        (
            CHOICE,
            "#let x = #loop { #match Choice::left 0i32 { Choice::left n => { #break 1i32; }, Choice::right n => { #break 1i64; }, }; };",
        ),
        (
            CHOICE,
            "#let x = #loop { #let x = #match Choice::left 0i32 { Choice::left n => 1i32, Choice::right n => 1i64, }; #break x; };",
        ),
        (
            CHOICE,
            "#loop { #match Choice::left 0i32 { Choice::left n => { #break; }, }; };",
        ),
        (
            OWNED,
            "#let a = arrayvl_new i32 1i32; #loop (c : Choice = Choice::left a) { #match c { Choice::left a => { #break; }, Choice::right a => { array_free a; #break; }, }; };",
        ),
        (
            OWNED,
            "#let a = arrayvl_new i32 1i32; #loop (c : Choice = Choice::left a) { #match c { Choice::left a => { array_free a; array_free a; #break; }, Choice::right a => { array_free a; #break; }, }; };",
        ),
        (
            OWNED,
            "#let a = arrayvl_new i32 1i32; #loop (c : Choice = Choice::left a) { #match c { Choice::left a => { #continue (Choice::left a); array_free a; }, Choice::right a => { array_free a; #break; }, }; };",
        ),
    ];
    for (decls, body) in cases {
        assert!(compile(decls, body).is_err(), "accepted: {decls} {body}");
    }
}

#[test]
fn match_loop_control_stateless_continue_and_selected_effects() {
    let program = compile(
        CHOICE,
        r#"
        #let input <- IO::stdin;
        #let output <- IO::stdout;
        #loop {
            #let a = arrayvl_new u8 1i32;
            #let (a,n) <- IO::sys_read input a 1i32;
            array_free a;
            #let c = #if i32_eq n 0i32 { Choice::right n } #else { Choice::left n };
            #match c {
                Choice::left n => { #let _ <- IO::sys_write output "x" 1i32; #continue; },
                Choice::right n => { #break; },
            }
        };
        #let _ <- IO::sys_exit 42i32;
    "#,
    )
    .unwrap();
    let out = super::owned_io::io_output(&program, b"abc");
    assert_eq!(out.status.code(), Some(42));
    assert_eq!(out.stdout, b"xxx");
    assert!(out.stderr.is_empty());
}

#[test]
fn match_loop_control_continue_argument_evaluation_order() {
    let program = compile(
        CHOICE,
        r#"
        #let output <- IO::stdout;
        #let x <- #loop (c : Choice = Choice::left 0i32) (a : i32 = 0i32) (b : i32 = 0i32) {
            #match c {
                Choice::left n => {
                    #continue (Choice::right n)
                        { #let _ <- IO::sys_write output "a" 1i32; 3i32 }
                        { #let _ <- IO::sys_write output "b" 1i32; 8i32 };
                },
                Choice::right n => { #break (i32_add (i32_mul a 10i32) b); },
            }
        };
        #let _ <- IO::sys_exit x;
    "#,
    )
    .unwrap();
    let out = super::owned_io::io_output(&program, b"");
    assert_eq!(out.status.code(), Some(38));
    assert_eq!(out.stdout, b"ab");
}

#[test]
fn match_loop_control_ptx_boundary() {
    let error = compile(
        r#"
        #fn kernel : (n : i32) -> i32 #with PTX {
            #loop (n : i32 = n) {
                #match (n,n) { pair => { #break n; }, }
            }
        }
        #compile_ptx kernel #to ptx;
    "#,
        "",
    )
    .err()
    .unwrap()
    .to_string();
    assert!(error.contains("PTX"), "{error}");
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn match_loop_control_scrutinee_once_and_owned_release() {
    let program = compile(&format!("{CHOICE} #fn choose : (n : i32) -> Choice {{ #let a = arrayvl_new i32 1i32; array_free a; Choice::left n }}"), r#"
        #let x = #loop { #let never : i64 = #match choose 42i32 {
            Choice::left n => { #break n; }, Choice::right n => { #break 0i32; },
        }; };
        #let _ <- IO::sys_exit x;
    "#).unwrap();
    let out = super::owned_memory::traced_program(program, 0);
    assert!(out.contains("\"allocations\": 1"), "{out}");
    assert!(out.contains("\"frees\": 1"), "{out}");
    let program = compile(
        OWNED,
        r#"
        #let a = arrayvl_new i32 1i32;
        #let a = #loop (c : Choice = Choice::left a) {
            #match c {
                Choice::left a => { #continue (Choice::right a); },
                Choice::right a => { #break a; },
            }
        };
        array_free a;
    "#,
    )
    .unwrap();
    let out = super::owned_memory::traced_program(program, 0);
    assert!(out.contains("\"allocations\": 3"), "{out}");
    assert!(out.contains("\"frees\": 3"), "{out}");
}

#[test]
fn match_loop_control_omits_checked_unreachable_values() {
    run(
        CHOICE,
        r#"#match Choice::left 0i32 { Choice::left n => { #let _ <- IO::sys_exit n; }, Choice::right n => { #let _ <- IO::sys_exit n; }, }; #let x = 1i32; #let _ <- IO::sys_exit 42i32;"#,
        0,
    );
    run(
        CHOICE,
        r#"#loop { #match Choice::left 0i32 { Choice::left n => { #break; 1i32 }, Choice::right n => { #break; }, }; }; #let _ <- IO::sys_exit 42i32;"#,
        42,
    );
    run(
        CHOICE,
        r#"#loop { #match Choice::left 0i32 { Choice::left n => { #break; }, Choice::right n => { #break; }, }; (); }; #let _ <- IO::sys_exit 42i32;"#,
        42,
    );
    assert!(compile(CHOICE, r#"#loop { #match Choice::left 0i32 { Choice::left n => { #break; }, Choice::right n => { #break; }, }; () };"#).is_err());
    assert!(compile(CHOICE, "#loop { #match Choice::left 0i32 { Choice::left n => { #break; i32_add 1i32 2i64 }, Choice::right n => { #break; }, }; };").is_err());
}
