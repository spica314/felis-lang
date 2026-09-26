use super::codegen_cli::{parse_inline_binary_package, run_lowered_program};
use crate::{ir::LoweredProgram, lowering::lower_package_to_program};
fn compile(decls: &str, body: &str) -> crate::Result<LoweredProgram> {
    lower_package_to_program(&parse_inline_binary_package(
        "owned-memory",
        &format!("{decls} #entrypoint main; #fn main : () #with IO {{ {body} () }}"),
    ))
}
fn run(decls: &str, body: &str, expected: i32) {
    let p = compile(decls, body).unwrap();
    assert_eq!(run_lowered_program(&p, "owned-memory"), expected);
}
#[test]
fn owned_memory_basic() {
    run(
        "",
        r#"
 #let a = array_new i32 4i32;
 #let a = array_set a 0i32 7i32;
 #let (a,x) = array_get a 0i32;
 #let _ = array_free a;
 #let _ : () <- IO::sys_exit x;
"#,
        7,
    );
}
#[test]
fn owned_vec_grows_from_zero_and_returns_owners() {
    run(
        "",
        r#"
 #let v = std_core::primitive::vec::vec_new i32 0i32;
 #let v = std_core::primitive::vec::vec_push i32 v 7i32;
 #let v = std_core::primitive::vec::vec_push i32 v 9i32;
 #let (v, capacity) = std_core::primitive::vec::vec_capacity i32 v;
 #let (v, len) = std_core::primitive::vec::vec_len i32 v;
 #let (v, first) = std_core::primitive::vec::vec_get i32 v 0i32;
 #let (v, second) = std_core::primitive::vec::vec_get i32 v 1i32;
 #let _ = std_core::primitive::vec::vec_free i32 v;
 #let _ : () <- IO::sys_exit (i32_add capacity (i32_add len (i32_add first second)));
"#,
        20,
    );
}
#[test]
fn owned_vec_set_and_copy_preserve_both_owners() {
    run(
        "",
        r#"
 #let v = std_core::primitive::vec::vec_new u8 1i32;
 #let v = std_core::primitive::vec::vec_push u8 v 5u8;
 #let v = std_core::primitive::vec::vec_set u8 v 0i32 8u8;
 #let dst = arrayvl_new u8 1i32;
 #let (v, dst) = std_core::primitive::vec::vec_copy_into u8 v dst;
 #let (v, x) = std_core::primitive::vec::vec_get u8 v 0i32;
 #let (dst, y) = array_get dst 0i32;
 #let _ = std_core::primitive::vec::vec_free u8 v;
 #let _ = array_free dst;
 #let _ : () <- IO::sys_exit (i32_add (i32_from_u8 x) (i32_from_u8 y));
"#,
        16,
    );
}
#[test]
fn owned_string_empty_push_and_length_boundary() {
    run(
        "",
        r#"
 #let s = std_core::string::string_new 0i32;
 #let (s, empty) = std_core::string::string_len s;
 #let s = std_core::string::string_push_u8 s 65u8;
 #let (s, len) = std_core::string::string_len s;
 #let (s, byte) = std_core::string::string_get_u8 s 0i32;
 #let s = std_core::string::string_with_len s 0i32;
 #let (s, zero) = std_core::string::string_len s;
 #let _ = std_core::string::string_free s;
 #let _ : () <- IO::sys_exit (i32_add empty (i32_add len (i32_add (i32_from_u8 byte) zero)));
"#,
        66,
    );
}
#[test]
fn owned_path_push_pop_keeps_nul() {
    run(
        "",
        r#"
 #let source = std_core::string::string_new 0i32;
 #let source = std_core::string::string_push_u8 source 97u8;
 #let source = std_core::string::string_push_u8 source 47u8;
 #let source = std_core::string::string_push_u8 source 98u8;
 #let path = std_core::path::pathbuf_new 0i32;
 #let (path, source) = std_core::path::pathbuf_push path source;
 #let _ = std_core::string::string_free source;
 #let spare = std_core::path::pathbuf_new 0i32;
 #let _ = std_core::path::pathbuf_free spare;
 #let path = std_core::path::pathbuf_pop path;
 #let result = #match path {
   PathBuf::path array len => {
     #let (array, first) = array_get array 0i32;
     #let (array, nul) = array_get array len;
     #let _ = array_free array;
     i32_add len (i32_add (i32_from_u8 first) (i32_from_u8 nul))
   },
 };
 #let _ : () <- IO::sys_exit result;
"#,
        98,
    );
}
#[test]
fn owned_memory_clone_resize() {
    run(
        "",
        r#"
 #let a = arrayvl_new i32 1i32;
 #let a = array_set a 0i64 7i32;
 #let (a,b) = array_clone a;
 #let b = array_set b 0i32 19i32;
 #let b = arrayvl_resize b 3i32;
 #let (b,z) = array_get b 2i64;
 #let b = arrayvl_resize b 1i32;
 #let (b,y) = array_get b 0i32;
 #let (a,x) = array_get a 0i32;
 #let _ = array_free a;
 #let _ = array_free b;
 #let _ : () <- IO::sys_exit (i32_add z (i32_add x y));
"#,
        26,
    );
}
#[test]
fn owned_memory_helpers_loops() {
    run(
        r#"
 #fn step : (a : ArrayVL i32) -> ArrayVL i32 { array_set a 0i32 11i32 }
 #fn work : (n : i32) -> i32 {
  #let a = arrayvl_new i32 1i32;
  #let a = #loop (a : ArrayVL i32 = a) (i : i32 = 0i32) {
   #if i32_gte i n { #break a; };
   #let a = step a;
   #continue a (i32_add i 1i32);
  };
  #let (a,x) = array_get a 0i32;
  #let _ = array_free a;
  x
 }
"#,
        "#let x = work 3i32; #let _ : () <- IO::sys_exit x;",
        11,
    );
}
#[test]
fn owned_memory_rejects_misuse() {
    for body in [
        "#let a = array_new i32 1i32; #let b = a; array_free a; array_free b;",
        "#let a = array_new i32 1i32;",
        "#let _ = array_new i32 1i32;",
        "array_new i32 1i32;",
        "#let a = array_new i32 1i32; #let p = (a,a);",
        "#let a = array_new i32 1i32; #let (a,_) = array_clone a; array_free a;",
        "#let a = array_new i32 1i32; #if true { array_free a; };",
        "#let a = array_new i32 1i32; #loop { array_free a; #break; };",
        "#let a = array_new i32 1i32; #let (a,b) = (a,a); array_free a; array_free b;",
        "#let a = array_new i32 1i32; #let (a,x) = array_get a 1i32; array_free a;",
        "#let a = arrayvl_new i32 -1i32; array_free a;",
    ] {
        assert!(compile("", body).is_err(), "accepted {body}");
    }
}
#[test]
fn owned_memory_checks_unused_functions_and_dead_branches() {
    assert!(compile("#fn bad : (a : ArrayVL i32) -> () { () }", "").is_err());
    assert!(compile("#fn bad : (a : ArrayVL i32) -> () { #if true { array_free a; } #else { array_free a; array_free a; }; () }","").is_err());
}
#[test]
fn owned_memory_elements_lengths_and_repeated_lifetimes() {
    for (ty, value, convert) in [
        ("i32", "17i32", "x"),
        ("i64", "17i64", "i32_from_i64 x"),
        ("f32", "17f32", "i32_from_f32 x"),
        ("u8", "17u8", "i32_from_u8 x"),
    ] {
        for n in [0, 1, 4] {
            run(
                "",
                &format!(
                    "#let a = array_new {ty} {n}i32; #let (a,n) = array_len a; #let _ = array_free a; #let _ : () <- IO::sys_exit n;"
                ),
                n,
            );
            run(
                "",
                &format!(
                    "#let a = arrayvl_new {ty} {n}i32; #let (a,n) = array_len a; #let _ = array_free a; #let _ : () <- IO::sys_exit n;"
                ),
                n,
            );
        }
        run(
            "",
            &format!(
                "#let a = arrayvl_new {ty} 1i32; #let a = array_set a 0i32 {value}; #let (a,x) = array_get a 0i32; #let _ = array_free a; #let _ : () <- IO::sys_exit ({convert});"
            ),
            17,
        );
    }
    run(
        "",
        r#"#loop (i : i32 = 0i32) {
  #if i32_gte i 10i32 { #break; };
  #let a = array_new i32 1i32;
  #let (a,z) = array_get a 0i32;
  #if i32_eq z 0i32 {} #else { #let _ : () <- IO::sys_exit 99i32; };
  #let a = array_set a 0i32 18i32;
  array_free a;
  #continue (i32_add i 1i32);
 };"#,
        0,
    );
}
#[test]
fn owned_memory_recursive_tuple_struct_and_aliases() {
    run(
        r#"
 #bind_builtin "array_free" #as dispose;
 #struct Box : Type[0] { value : ArrayVL i32, }
 #fn recur : (n : i32) -> (a : ArrayVL i32) -> ArrayVL i32 {
   #if i32_eq n 0i32 { a } #else { recur (i32_sub n 1i32) (array_set a 0i32 n) }
 }
 #fn identity : (t : Type[0]) -> (v : t) -> t { v }
 "#,
        r#"
 #let a = std_core::primitive::array::arrayvl_new i32 1i32;
 #let a = recur 3i32 a;
 #let b = identity Box (Box { value = a });
 #let b = #if true { b } #else { b };
 #let (a,x) = array_get b.value 0i32;
 #let _ = dispose a;
 #let _ : () <- IO::sys_exit x;
 "#,
        1,
    );
}
#[test]
fn owned_memory_simultaneous_swap_and_zero_iterations() {
    run(
        "",
        r#"
 #let a = array_new i32 1i32;
 #let a = array_set a 0i32 3i32;
 #let b = array_new i32 1i32;
 #let b = array_set b 0i32 8i32;
 #let (a,b) = #loop (a : Array i32 1i32 = a) (b : Array i32 1i32 = b) (i : i32 = 0i32) {
  #if i32_eq i 1i32 { #break (a,b); };
  #continue b a 1i32;
 };
 #let (a,x) = array_get a 0i32;
 #let b = #loop (b : Array i32 1i32 = b) { #break b; };
 array_free a; array_free b;
 #let _ : () <- IO::sys_exit x;
"#,
        8,
    );
}
#[test]
fn owned_memory_adt_branch_loop_and_function() {
    run(
        r#"
 #type Choice : Type[0] { left : (a : ArrayVL i32) -> Choice, right : (a : ArrayVL i32) -> Choice, }
 #fn pass : (x : Choice) -> Choice { x }
 "#,
        r#"
 #let a = arrayvl_new i32 1i32;
 #let a = array_set a 0i32 21i32;
 #let (a,x) = array_get a 0i32;
 #let choice = #if i32_eq x 21i32 { Choice::left a } #else { Choice::right a };
 #let choice = #loop (x : Choice = choice) { #break (pass x); };
 #let a = #match choice { Choice::left a => a, Choice::right a => a, };
 #let (a,x) = array_get a 0i32;
 array_free a;
 #let _ : () <- IO::sys_exit x;
 "#,
        21,
    );
}
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn traced(body: &str, fail: usize) -> String {
    traced_decls("", body, fail)
}
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn traced_decls(decls: &str, body: &str, fail: usize) -> String {
    traced_program(compile(decls, body).unwrap(), fail)
}
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
pub(super) fn traced_program(p: LoweredProgram, fail: usize) -> String {
    use std::{
        fs,
        process::Command,
        time::{SystemTime, UNIX_EPOCH},
    };
    let dir = std::env::temp_dir().join(format!(
        "felis-owned-trace-{}-{}",
        std::process::id(),
        SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir(&dir).unwrap();
    let exe = dir.join("fixture");
    fs::write(
        &exe,
        crate::codegen::build_linux_x86_64_program_executable(&p)
            .to_bytes()
            .unwrap(),
    )
    .unwrap();
    crate::cli::set_output_executable(&exe).unwrap();
    let out = Command::new("python3")
        .arg(
            std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("../../tests/testcases/owned-memory/trace.py"),
        )
        .arg(&exe)
        .arg(fail.to_string())
        .output()
        .unwrap();
    fs::remove_dir_all(dir).unwrap();
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8(out.stdout).unwrap()
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_memory_counts_actual_allocations_and_frees() {
    let out = traced(
        r#"#loop (i : i32 = 0i32) {
  #if i32_eq i 30i32 { #break; };
  #let a = arrayvl_new i64 0i32;
  #let a = arrayvl_resize a 4i32;
  #let (a,b) = array_clone a;
  #let b = arrayvl_resize b 1i32;
  array_free a; array_free b;
  #continue (i32_add i 1i32);
 };"#,
        0,
    );
    assert!(out.contains("\"allocations\": 120"), "{out}");
    assert!(out.contains("\"frees\": 120"), "{out}");
    assert!(out.contains("\"live\": 0"), "{out}");
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_memory_controlled_traps() {
    for (body, fail) in [
        ("#let a = arrayvl_new i32 4i32; array_free a;", 1),
        ("#let a = arrayvl_new i64 2147483647i32; array_free a;", 0),
        ("#let a = arrayvl_new i64 536870913i32; array_free a;", 0),
        (
            "#let a = arrayvl_new i32 1i32; #let (a,n) = array_len a; #let (a,x) = array_get a n; array_free a;",
            0,
        ),
        (
            "#let a = arrayvl_new i32 1i32; #let (a,n) = array_len a; array_free a; #let b = arrayvl_new i32 (i32_sub 0i32 n); array_free b;",
            0,
        ),
        (
            "#let a = arrayvl_new u8 0i32; #let a = arrayvl_resize a 8i32; array_free a;",
            2,
        ),
    ] {
        let out = traced(body, fail);
        assert!(out.contains("\"signal\": 4"), "{out}");
    }
}
#[test]
fn owned_memory_identity_classification_and_effects() {
    run(
        "#fn array_get : (x : i32) -> i32 { x }",
        "#let x = { array_get 9i32 }; #let _ : () <- IO::sys_exit x;",
        9,
    );
    for decl in [
        "#fn bad : (t : Type[0]) -> (a : t) -> (t,t) { (a,a) }",
        "#fn bad : () { #let a = arrayvl_new i32 -1i32; array_free a; () }",
        "#fn bad : () { #let a = arrayvl_new i32 1i32; #let _ : () <- IO::sys_exit 0i32; () }",
    ] {
        assert!(compile(decl, "").is_err(), "{decl}");
    }
    let e = compile(
        "",
        "#let a = arrayvl_new i32 1i32; #let b = a; array_free a; array_free b;",
    )
    .unwrap_err()
    .to_string();
    assert!(
        e.contains("defined at") && e.contains("first moved at") && e.contains("reused at"),
        "{e}"
    );
}
#[test]
fn owned_memory_generic_element_constraints() {
    run(
        r#"
 #fn make : (t : Type[0]) -> (n : i32) -> ArrayVL t { arrayvl_new t n }
 #fn first : (t : Type[0]) -> (a : ArrayVL t) -> (ArrayVL t,t) { array_get a 0i32 }
 "#,
        r#"#let a = make i64 1i32; #let (a,x) = first i64 a; array_free a; #let _ : () <- IO::sys_exit (i32_from_i64 x);"#,
        0,
    );
    assert!(compile("#fn unknown : (x : Missing) -> Missing { x }", "").is_err());
    assert!(
        compile(
            "#fn bad : (t : Type[0]) -> ArrayVL t { arrayvl_new t 1i32 }",
            "#let a = bad bool; array_free a;"
        )
        .is_err()
    );
}
#[test]
fn owned_memory_complete_struct_decomposition() {
    run(
        "#struct Pair : Type[0] { left : ArrayVL i32, right : ArrayVL u8, }",
        r#"
 #let a = arrayvl_new i32 1i32; #let b = arrayvl_new u8 1i32;
 #let p = Pair { left = a, right = b };
 #let Pair { right = b, left = a } = p;
 array_free a; array_free b;
 "#,
        0,
    );
    assert!(compile("#struct Pair : Type[0] { left : ArrayVL i32, right : ArrayVL i32, }","#let a = arrayvl_new i32 1i32; #let b = arrayvl_new i32 1i32; #let p = Pair { left = a, right = b }; #let Pair {left = a} = p; array_free a;").is_err());
}
#[test]
fn owned_memory_io_arguments_are_not_hidden() {
    let decl = "#fn io_length : (x : i32) -> i32 #with IO { x }";
    assert!(
        compile(
            decl,
            "#let a = arrayvl_new i32 ({ #let n : i32 <- io_length 1i32; n }); array_free a;"
        )
        .is_err()
    );
    run(
        decl,
        "#let n : i32 <- io_length 1i32; #let a = arrayvl_new i32 n; array_free a;",
        0,
    );
    run(
        "#fn helper : (n : i32) -> () #with IO { #let a = arrayvl_new i32 n; array_free a; () }",
        "#let _ : () <- helper 3i32;",
        0,
    );
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_memory_adt_descriptors_are_owned_and_freed() {
    let out = traced_decls(
        "#type Box : Type[0] { box : (a : ArrayVL i32) -> Box, } #fn pass : (b : Box) -> Box { b }",
        r#"
 #loop (i : i32 = 0i32) {
  #if i32_eq i 20i32 { #break; };
  #let a = arrayvl_new i32 1i32;
  #let b = pass (Box::box a);
  #let a = #match b { Box::box a => a, };
  array_free a;
  #continue (i32_add i 1i32);
 };
 "#,
        0,
    );
    assert!(out.contains("\"allocations\": 40"), "{out}");
    assert!(out.contains("\"frees\": 40"), "{out}");
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_memory_arguments_evaluate_once_and_reads_are_snapshots() {
    let out = traced_decls(
        "#fn size : (n : i32) -> i32 { #let a = arrayvl_new i32 n; #let (a,n) = array_len a; array_free a; n }",
        r#"
 #let a = arrayvl_new i32 (size 1i32);
 #let a = array_set a 0i32 7i32;
 #let (a,first) = array_get a 0i32;
 #let a = array_set a 0i32 19i32;
 array_free a;
 #let _ : () <- IO::sys_exit first;
 "#,
        0,
    );
    assert!(out.contains("\"allocations\": 2"), "{out}");
    assert!(out.contains("\"exit\": 7"), "{out}");
}
#[test]
fn owned_memory_public_compilation_api() {
    let root =
        std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/owned-memory");
    let out = std::env::temp_dir().join(format!("felis-owned-api-{}", std::process::id()));
    crate::compile_path_to_elf(&root, &out).unwrap();
    let status = std::process::Command::new(&out).status().unwrap();
    std::fs::remove_file(out).unwrap();
    assert_eq!(status.code(), Some(42));
}
#[test]
fn owned_memory_all_element_resize_clone_and_positive_zero() {
    for (ty, convert) in [
        ("i32", "x"),
        ("i64", "i32_from_i64 x"),
        ("f32", "i32_from_f32 x"),
        ("u8", "i32_from_u8 x"),
    ] {
        run(
            "",
            &format!(
                "#let a = arrayvl_new {ty} 1i32; #let a = array_set a 0i32 9{ty}; #let a = arrayvl_resize a 3i32; #let (a,x) = array_get a 2i32; #let zero = {convert}; #let (a,b) = array_clone a; #let b = array_set b 0i32 17{ty}; #let a = arrayvl_resize a 1i32; #let (a,x) = array_get a 0i32; #let old = {convert}; array_free a; #let (b,x) = array_get b 0i32; array_free b; #let result = i32_add zero (i32_add old ({convert})); #let _ : () <- IO::sys_exit result;"
            ),
            26,
        );
    }
    run(
        "",
        r#"#let a = arrayvl_new f32 0i32; #let a = arrayvl_resize a 1i32; #let (a,z) = array_get a 0i32; array_free a; #let x = #if f32_gt (f32_div 1f32 z) 0f32 { 0i32 } #else { 1i32 }; #let _ : () <- IO::sys_exit x;"#,
        0,
    );
}
#[test]
fn owned_memory_resolved_ids_do_not_collide_with_functions_or_locals() {
    run(
        r#"#fn array_get : (n : i32) -> i32 { n }
 #fn local : (array_free : i32) -> i32 { array_free }"#,
        r#"
 #let a = arrayvl_new i32 1i32;
 #let (a,x) = std_core::primitive::array::array_get a 0i32;
 array_free a;
 #let array_new = array_get (local 6i32);
 #let _ : () <- IO::sys_exit array_new;
 "#,
        6,
    );
}

#[test]
fn owned_static_bytes_copy_and_control_flow() {
    run(
        r#"
        #fn pick : (b : bool) -> StaticBytes { #if b { "abc" } #else { "de" } }
        #fn first : (s : StaticBytes) -> u8 { static_bytes_get s 0i32 }
        "#,
        r#"
        #let bytes : StaticBytes = pick true;
        #let s = std_core::string::string_from_static bytes;
        #let s = std_core::string::string_set_u8 s 0i32 7u8;
        #let (s, n) = std_core::string::string_len s;
        #let (s, x) = std_core::string::string_get_u8 s 0i32;
        std_core::string::string_free s;
        #let empty = std_core::string::string_from_static "";
        std_core::string::string_free empty;
        #let original = first bytes;
        #let _ : () <- IO::sys_exit (i32_add n (i32_add (i32_from_u8 x) (i32_from_u8 original)));
        "#,
        107,
    );
}

#[test]
fn owned_static_bytes_reject_mutation_and_owner_conversion() {
    for body in [
        "array_free \"abc\";",
        "#let x = array_set \"abc\" 0i32 0u8;",
        "#let (x, y) = array_get \"abc\" 0i32;",
        "#let x = arrayvl_new u8 1i32; #let y = static_bytes_len x; array_free x;",
        "#let a : ArrayVL u8 = \"abc\"; array_free a;",
    ] {
        assert!(compile("", body).is_err(), "{body}");
    }
}

#[test]
fn owned_static_bytes_recursive_abi_and_aggregate_storage() {
    run(
        r#"
        #type Holder : Type[0] { hold : StaticBytes -> ArrayVL u8 -> Holder, }
        #fn choose : (s : StaticBytes) -> (n : i32) -> StaticBytes {
            #if i32_eq n 0i32 { s } #else { choose "z" (i32_sub n 1i32) }
        }
        "#,
        r#"
        #let bytes = #loop (s : StaticBytes = "abc") (n : i32 = 0i32) {
            #if i32_eq n 1i32 { #break s; };
            #continue (choose s 1i32) 1i32;
        };
        #let holder = Holder::hold bytes (arrayvl_new u8 0i32);
        #let result = #match holder { Holder::hold s a => { array_free a; static_bytes_get s 0i32 }, };
        #let _ : () <- IO::sys_exit (i32_from_u8 result);
        "#,
        122,
    );
}

#[test]
fn owned_rc_explicit_share_read_release() {
    run(
        "",
        r#"
        #let r = rc_new i32 42i32;
        #let (r, s) = rc_share i32 r;
        rc_release i32 r;
        #let (s, x) = rc_read i32 s;
        rc_release i32 s;
        #let _ : () <- IO::sys_exit x;
    "#,
        42,
    );
}

#[test]
fn owned_rc_recursive_payload_typed_read() {
    run(
        r#"
        #type List : Type[0] { nil : List, cons : i32 -> Rc List -> List, }
        #bind_builtin "rc_read:List" #as list_read;
        #fn sum : (xs : Rc List) -> i32 {
            #let (xs, value) = list_read xs;
            rc_release List xs;
            #match value {
                List::nil => 0i32,
                List::cons n tail => i32_add n (sum tail),
            }
        }
    "#,
        r#"
        #let xs = rc_new List (List::nil);
        #let xs = rc_new List (List::cons 5i32 xs);
        #let xs = rc_new List (List::cons 7i32 xs);
        #let (xs, other) = rc_share List xs;
        #let a = sum xs;
        #let b = sum other;
        #let _ : () <- IO::sys_exit (i32_add a b);
    "#,
        24,
    );
}

#[test]
fn owned_rc_rejects_unique_payload_and_implicit_copy() {
    for (decls, body) in [
        (
            "",
            "#let a = arrayvl_new u8 1i32; #let r = rc_new (ArrayVL u8) a;",
        ),
        (
            "",
            "#let r = rc_new i32 1i32; rc_release i32 r; rc_release i32 r;",
        ),
        ("", "#let r = rc_new i32 1i32; #let _ = r;"),
        (
            "#struct Bad : Type[0] { a : ArrayVL u8, }",
            "#let a = arrayvl_new u8 1i32; #let r = rc_new Bad (Bad { a = a });",
        ),
        (
            "#type List : Type[0] { nil : List, cons : Rc List -> List, }",
            "#let r = rc_new List (List::nil); #let (r, xs) = rc_read List r;",
        ),
    ] {
        assert!(compile(decls, body).is_err(), "{body}");
    }
}

#[test]
fn owned_string_ranges_marks_and_scan_return_every_owner() {
    run(
        "",
        r#"
        #let s = std_core::string::string_from_static "ababc";
        #let (s, sub) = std_core::string::string_substring s 2i32 5i32;
        #let s = std_core::string::string_set_u8 s 2i32 0u8;
        #let expected = std_core::string::string_from_static "abc";
        #let (sub, expected, eq) = std_core::string::mark_string_eq sub expected;
        #let (sub, expected, prefix) = std_core::string::mark_string_starts_with_at sub 0i32 expected;
        #let (sub, index) = std_core::string::string_scan_u8 sub 0i32 99u8;
        #let (sub, missing) = std_core::string::string_scan_u8 sub 3i32 99u8;
        #let (s, empty) = std_core::string::string_substring s 5i32 5i32;
        std_core::string::string_free s;
        std_core::string::string_free empty;
        std_core::string::string_free sub;
        std_core::string::string_free expected;
        #let _ : () <- IO::sys_exit (i32_add eq (i32_add prefix (i32_add index missing)));
    "#,
        3,
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_rc_recursive_release_frees_each_allocation_once() {
    let out = traced_decls(
        r#"
        #type List : Type[0] { nil : List, cons : i32 -> Rc List -> List, }
        #bind_builtin "rc_read:List" #as list_read;
    "#,
        r#"
        #let xs = rc_new List (List::nil);
        #let xs = #loop (xs : Rc List = xs) (i : i32 = 0i32) {
            #if i32_eq i 10i32 { #break xs; };
            #continue (rc_new List (List::cons i xs)) (i32_add i 1i32);
        };
        #let (xs, other) = rc_share List xs;
        #let (xs, value) = list_read xs;
        rc_release List xs;
        rc_release List other;
        #match value {
            List::nil => (),
            List::cons _ tail => rc_release List tail,
        };
    "#,
        0,
    );
    assert!(out.contains("\"allocations\": 23"), "{out}");
    assert!(out.contains("\"frees\": 23"), "{out}");
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_rc_overflow_traps_and_allocation_failure_terminates() {
    use crate::ir::{I32Expr, Operation};
    let body = "#let r = rc_new i32 1i32; #let (r, s) = rc_share i32 r; rc_release i32 r; rc_release i32 s;";
    let mut program = compile("", body).unwrap();
    let (index, slot) = program
        .operations
        .iter()
        .enumerate()
        .find_map(|(i, op)| match op {
            Operation::RcRetainChecked { heap_slot } => Some((i, *heap_slot)),
            _ => None,
        })
        .unwrap();
    program.operations.insert(
        index,
        Operation::HeapStoreI32 {
            heap_slot: slot,
            byte_offset: 0,
            value: I32Expr::Literal(i32::MAX),
        },
    );
    let out = traced_program(program, 0);
    assert!(out.contains("\"signal\": 4"), "{out}");
    let out = traced(body, 1);
    assert!(out.contains("\"exit\": 101"), "{out}");
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_static_bytes_and_string_invalid_ranges_trap() {
    for body in [
        "#let b = static_bytes_get \"x\" -1i32;",
        "#let b = static_bytes_get \"x\" 1i32;",
        "#let b = static_bytes_get \"\" 0i32;",
        "#let s = std_core::string::string_from_static \"abc\"; #let (s,t) = std_core::string::string_substring s 2i32 1i32; std_core::string::string_free s; std_core::string::string_free t;",
        "#let s = std_core::string::string_from_static \"abc\"; #let (s,t) = std_core::string::string_substring s 4i32 4i32; std_core::string::string_free s; std_core::string::string_free t;",
    ] {
        let out = traced(body, 0);
        assert!(out.contains("\"signal\": 4"), "{out}");
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_rc_mixed_struct_and_loop_owners() {
    let out = traced_decls(
        r#"
        #struct Pair : Type[0] { x : Rc i32, y : Rc i32, }
        #struct CopyPayload : Type[0] { b : bool, f : f32, bytes : StaticBytes, }
    "#,
        r#"
        #let p = Pair { x = rc_new i32 3i32, y = rc_new i32 9i32 };
        #let p = #loop (p : Pair = p) (n : i32 = 0i32) {
            #if i32_eq n 4i32 { #break p; };
            #let Pair { x = a, y = b } = p;
            #continue (Pair { x = b, y = a }) (i32_add n 1i32);
        };
        #let Pair { x = a, y = b } = p;
        #let (a, n) = rc_read i32 a;
        rc_release i32 a;
        rc_release i32 b;
        #let r = rc_new CopyPayload (CopyPayload { b = true, f = 5f32, bytes = "ab" });
        #let (r, copy) = rc_read CopyPayload r;
        rc_release CopyPayload r;
        #let result = i32_add n (i32_from_f32 copy.f);
        #let _ : () <- IO::sys_exit result;
    "#,
        0,
    );
    assert!(out.contains("\"allocations\": 3"), "{out}");
    assert!(out.contains("\"frees\": 3"), "{out}");
    assert!(out.contains("\"exit\": 8"), "{out}");
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_rc_copyable_adt_read_can_be_reused_after_release() {
    let out = traced_decls(
        r#"
        #type Choice : Type[0] { empty : Choice, byte : u8 -> Choice, }
        #fn choose : (b : bool) -> Choice { #if b { Choice::byte 7u8 } #else { Choice::empty } }
        #fn score : (c : Choice) -> i32 { #match c { Choice::empty => 0i32, Choice::byte x => i32_from_u8 x, } }
    "#,
        r#"
        #let r = rc_new Choice (choose true);
        #let (r, copy) = rc_read Choice r;
        rc_release Choice r;
        #let first = score copy;
        #let second = score copy;
        #let _ : () <- IO::sys_exit (i32_add first second);
    "#,
        0,
    );
    assert!(out.contains("\"allocations\": 1"), "{out}");
    assert!(out.contains("\"frees\": 1"), "{out}");
    assert!(out.contains("\"exit\": 14"), "{out}");
}

#[test]
fn owned_rc_checks_unused_signatures() {
    for decls in [
        "#fn unused : (x : Rc (ArrayVL u8)) -> Rc (ArrayVL u8) { x }",
        "#fn unused : (x : Rc) -> Rc { x }",
        "#fn unused : (x : Rc i32 i32) -> Rc i32 i32 { x }",
        "#struct Bad : Type[0] { a : ArrayVL u8, } #fn unused : (x : Rc Bad) -> Rc Bad { x }",
    ] {
        assert!(compile(decls, "").is_err(), "{decls}");
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_json_success_and_failure_return_source_and_free_partial_values() {
    for (source, success) in [
        ("null", true),
        ("[1,[2],{\"k\":\"a\\nb\"}]", true),
        ("", false),
        ("[1,", false),
        ("[1,]", false),
        ("{\"k\":", false),
        ("{\"k\" 1}", false),
        ("\"unterminated", false),
        ("true false", false),
    ] {
        let literal = format!("{source:?}");
        let body = format!(
            r#"
            #let source = std_core::string::string_from_static {literal};
            #let (source, result) = std_json::json_parse source;
            #let (source, len) = std_core::string::string_len source;
            std_core::string::string_free source;
            #let success = #match result {{
                Result::ok _ _ value => {{ rc_release Json value; 1i32 }},
                Result::err _ _ _ => 0i32,
            }};
            #let _ : () <- IO::sys_exit success;
        "#
        );
        let out = traced(&body, 0);
        assert!(
            out.contains(&format!("\"exit\": {}", i32::from(success))),
            "{source}: {out}"
        );
    }
}

#[test]
fn owned_library_public_imports_compile_to_elf() {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../tests/testcases/owned-library");
    let out = std::env::temp_dir().join(format!("felis-owned-library-{}", std::process::id()));
    crate::compile_path_to_elf(&root, &out).unwrap();
    let status = std::process::Command::new(&out).status().unwrap();
    std::fs::remove_file(out).unwrap();
    assert_eq!(status.code(), Some(42));
}

#[test]
fn owned_json_preserves_array_order_and_decoded_string_bytes() {
    let decls = r#"
        #fn text_code : (text : Rc JsonString) -> (acc : i32) -> i32 {
            #let (text, fields) = json_string_read text;
            rc_release JsonString text;
            #match fields {
                JsonString::string_empty => acc,
                JsonString::string_cons byte tail => text_code tail (i32_add (i32_mul acc 2i32) (i32_from_u8 byte)),
            }
        }
        #fn array_code : (items : Rc JsonArray) -> (acc : i32) -> i32 {
            #let (items, fields) = json_array_read items;
            rc_release JsonArray items;
            #match fields {
                JsonArray::array_empty => acc,
                JsonArray::array_cons head tail => array_code tail (i32_add (i32_mul acc 10i32) (value_code head)),
            }
        }
        #fn value_code : (value : Rc Json) -> i32 {
            #let (value, fields) = json_read value;
            rc_release Json value;
            #match fields {
                Json::null => 0i32,
                Json::json_true => 1i32,
                Json::json_false => 2i32,
                Json::number_i32 n => n,
                Json::string text => text_code text 0i32,
                Json::array items => array_code items 0i32,
                Json::object entries => { rc_release JsonObject entries; 3i32 },
            }
        }
    "#;
    for (source, expected) in [("[7,2]", 72), ("\"a\\nb\"", 250)] {
        run(
            decls,
            &format!(
                r#"
            #let s = std_core::string::string_from_static {source:?};
            #let (s, parsed) = json_parse s;
            std_core::string::string_free s;
            #let code = #match parsed {{
                Result::ok _ _ value => value_code value,
                Result::err _ _ _ => 99i32,
            }};
            #let _ : () <- IO::sys_exit (i32_mod code 256i32);
        "#
            ),
            expected,
        );
    }
}

#[test]
fn owned_rc_tuple_payload_uses_concrete_type_arguments() {
    run(
        "",
        r#"
        #let r = rc_new (i32, u8) (3i32, 5u8);
        #let (r, copy) = rc_read (i32, u8) r;
        rc_release (i32, u8) r;
        #let (a, b) = copy;
        #let (c, d) = copy;
        #let _ : () <- IO::sys_exit (i32_add (i32_add a c) (i32_add (i32_from_u8 b) (i32_from_u8 d)));
    "#,
        16,
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_path_rejects_negative_capacity_before_nul_reservation() {
    let out = traced(
        r#"
        #let capacity = #loop (n : i32 = 0i32) { #break (i32_sub n 1i32); };
        #let path = std_core::path::pathbuf_new capacity;
        std_core::path::pathbuf_free path;
    "#,
        0,
    );
    assert!(out.contains("\"signal\": 4"), "{out}");
    assert!(out.contains("\"allocations\": 0"), "{out}");
}
