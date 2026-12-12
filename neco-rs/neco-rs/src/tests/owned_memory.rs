use super::codegen_cli::{parse_inline_binary_package, run_source_module};
use crate::{compiler_pipeline::lower_package_to_ssa, lowering::source_ssa::SourceModule};
fn compile(decls: &str, body: &str) -> crate::Result<SourceModule> {
    lower_package_to_ssa(&parse_inline_binary_package(
        "owned-memory",
        &format!("{decls} #entrypoint main; #fn main : () #with IO {{ {body} () }}"),
    ))
}
fn run(decls: &str, body: &str, expected: i32) {
    let p = compile(decls, body).unwrap();
    assert_eq!(run_source_module(&p, "owned-memory"), expected);
}
#[test]
fn leak_box_scalar_copies_and_reads() {
    run(
        "",
        r#"
 #let box = std_core::primitive::leak_box::leak_box_new i32 7i32;
 #let copy = box;
 #let a = std_core::primitive::leak_box::leak_box_read i32 box;
 #let b = leak_box_read i32 copy;
 #let _ : () <- IO::sys_exit (i32_add a b);
"#,
        14,
    );
}
#[test]
fn leak_box_recursive_copy_payload() {
    run(
        r#"
 #type List : Type[0] { nil : List, cons : i32 -> LeakBox List -> List, }
 #fn sum : (xs : LeakBox List) -> i32 {
   #match leak_box_read List xs {
     List::nil => 0i32,
     List::cons n tail => i32_add n (sum tail),
   }
 }
"#,
        r#"
 #let tail = leak_box_new List (List::nil);
 #let head = leak_box_new List (List::cons 5i32 tail);
 #let first = sum head;
 #let second = sum head;
 #let _ : () <- IO::sys_exit (i32_add first second);
"#,
        10,
    );
}
#[test]
fn leak_box_rejects_owned_payloads() {
    for (decls, body) in [
        (
            "",
            "#let a = arrayvl_new u8 1i32; #let b = leak_box_new (ArrayVL u8) a;",
        ),
        (
            "",
            "#let r = rc_new i32 1i32; #let b = leak_box_new (Rc i32) r;",
        ),
        (
            "#fn unused : (x : LeakBox (ArrayVL u8)) -> i32 { 0i32 }",
            "",
        ),
    ] {
        assert!(compile(decls, body).is_err(), "{body}");
    }
}
#[test]
fn leak_box_copies_do_not_allocate_or_retain() {
    let program = compile(
        "",
        r#"
 #let box = leak_box_new i32 7i32;
 #let copies = (box, box, box);
 #let (a, b, c) = copies;
 #let total = i32_add (leak_box_read i32 a) (i32_add (leak_box_read i32 b) (leak_box_read i32 c));
 #let _ : () <- IO::sys_exit total;
"#,
    )
    .unwrap();
    let out = traced_program_with_live(program, 0, 1);
    assert!(out.contains("\"exit\": 21"), "{out}");
    assert!(out.contains("\"allocations\": 1"), "{out}");
    assert!(out.contains("\"frees\": 0"), "{out}");
}
#[test]
fn leak_box_array_handle_copy_and_empty_slot() {
    run(
        "",
        r#"
 #let first = leak_box_new i32 7i32;
 #let second = leak_box_new i32 9i32;
 #let array = arrayvl_new (LeakBox i32) 2i32;
 #let array = array_set array 0i32 first;
 #let array = array_set array 1i32 second;
 #let (array, copy) = array_clone array;
 #let array = arrayvl_resize array 1i32;
 #let _ = array_free array;
 #let (copy, a) = array_get copy 0i32;
 #let (copy, b) = array_get copy 1i32;
 #let _ = array_free copy;
 #let _ : () <- IO::sys_exit (i32_add (leak_box_read i32 a) (leak_box_read i32 b));
"#,
        16,
    );
}
#[test]
fn leak_box_fixed_array_overwrite_keeps_old_payload() {
    let program = compile(
        "",
        r#"
 #let old = leak_box_new i32 7i32;
 #let replacement = leak_box_new i32 9i32;
 #let array = array_new (LeakBox i32) 1i32;
 #let array = array_set array 0i32 old;
 #let array = array_set array 0i32 replacement;
 #let (array, current) = array_get array 0i32;
 #let _ = array_free array;
 #let _ : () <- IO::sys_exit (i32_add (leak_box_read i32 old) (leak_box_read i32 current));
"#,
    )
    .unwrap();
    let out = traced_program_with_live(program, 0, 2);
    assert!(out.contains("\"exit\": 16"), "{out}");
    assert!(out.contains("\"allocations\": 3"), "{out}");
    assert!(out.contains("\"frees\": 1"), "{out}");
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn leak_box_array_handle_copies_leave_only_payload_allocations() {
    let program = compile("", r#"
        #let old = leak_box_new i32 7i32;
        #let replacement = leak_box_new i32 9i32;
        #let array = arrayvl_new (LeakBox i32) 1i32;
        #let array = array_set array 0i32 old;
        #let (array, copy) = array_clone array;
        #let array = array_set array 0i32 replacement;
        #let array = arrayvl_resize array 2i32;
        array_free array;
        array_free copy;
        #let _ : () <- IO::sys_exit (i32_add (leak_box_read i32 old) (leak_box_read i32 replacement));
    "#).unwrap();
    let out = traced_program_with_live(program, 0, 2);
    assert!(out.contains("\"exit\": 16"), "{out}");
    assert!(out.contains("\"allocations\": 5"), "{out}");
    assert!(out.contains("\"frees\": 3"), "{out}");
    assert!(out.contains("\"live\": 2"), "{out}");
}
#[test]
fn leak_box_array_parameter_keeps_payload_type() {
    run(
        r#"#fn first : (a : ArrayVL (LeakBox i32)) -> (ArrayVL (LeakBox i32), i32) {
        #let (a, handle) = array_get a 0i32;
        (a, leak_box_read i32 handle)
    }"#,
        r#"
        #let a = arrayvl_new (LeakBox i32) 1i32;
        #let a = array_set a 0i32 (leak_box_new i32 23i32);
        #let (a, value) = first a;
        array_free a;
        #let _ : () <- IO::sys_exit value;
    "#,
        23,
    );
}
#[test]
fn leak_box_vec_grows_and_reads() {
    run(
        "",
        r#"
 #let first = leak_box_new i32 7i32;
 #let second = leak_box_new i32 9i32;
 #let v = std_core::primitive::vec::vec_new (LeakBox i32) 0i32;
 #let v = std_core::primitive::vec::vec_push (LeakBox i32) v first;
 #let v = std_core::primitive::vec::vec_push (LeakBox i32) v second;
 #let destination = arrayvl_new (LeakBox i32) 2i32;
 #let (v, destination) = std_core::primitive::vec::vec_copy_into (LeakBox i32) v destination;
 #let _ = array_free destination;
 #let (v, a) = std_core::primitive::vec::vec_get (LeakBox i32) v 0i32;
 #let (v, b) = std_core::primitive::vec::vec_get (LeakBox i32) v 1i32;
 #let _ = std_core::primitive::vec::vec_free (LeakBox i32) v;
 #let _ : () <- IO::sys_exit (i32_add (leak_box_read i32 a) (leak_box_read i32 b));
"#,
        16,
    );
}
#[test]
fn leak_box_array_payload_types_are_distinct() {
    for (decls, body) in [
        (
            "",
            "#let a = arrayvl_new (LeakBox i32) 1i32; #let b = leak_box_new i64 9i64; #let a = array_set a 0i32 b; array_free a;",
        ),
        (
            "#fn unused : (a : ArrayVL (LeakBox i32)) -> (ArrayVL (LeakBox i64)) { a }",
            "",
        ),
        (
            "#fn unused : (a : (ArrayVL (LeakBox i32), i32)) -> (ArrayVL (LeakBox i64), i32) { a }",
            "",
        ),
        (
            "",
            "#let a = arrayvl_new (LeakBox (ArrayVL u8)) 1i32; array_free a;",
        ),
        (
            "#fn unused : (a : ArrayVLPTX (LeakBox i32)) -> () { () }",
            "",
        ),
    ] {
        assert!(compile(decls, body).is_err(), "{decls} {body}");
    }
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn leak_box_array_empty_slots_trap() {
    use std::os::unix::process::ExitStatusExt;
    for (decls, body) in [
        (
            "",
            "#let a = arrayvl_new (LeakBox i32) 1i32; #let (a, _) = array_get a 0i32; array_free a;",
        ),
        (
            "",
            "#let a = arrayvl_new (LeakBox i32) 0i32; #let a = arrayvl_resize a 1i32; #let (a, _) = array_get a 0i32; array_free a;",
        ),
        (
            "",
            "#let a = arrayvl_new (LeakBox i32) 1i32; #let (a, b) = array_clone a; array_free a; #let (b, _) = array_get b 0i32; array_free b;",
        ),
        (
            "#use std_core::primitive::vec::Vec;",
            "#let a = arrayvl_new (LeakBox i32) 1i32; #let v = std_core::primitive::vec::vec_from_arrayvl (LeakBox i32) a 1i32; std_core::primitive::vec::vec_free (LeakBox i32) v;",
        ),
    ] {
        let program = compile(decls, body).unwrap();
        let dir =
            std::env::temp_dir().join(format!("felis-leak-array-trap-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let exe = dir.join("fixture");
        std::fs::write(&exe, super::codegen_cli::source_bytes(&program)).unwrap();
        crate::cli::set_output_executable(&exe).unwrap();
        let status = std::process::Command::new(&exe).status().unwrap();
        std::fs::remove_dir_all(dir).unwrap();
        assert_eq!(status.signal(), Some(4), "{body}");
    }
}
#[test]
fn leak_box_json_results_survive_vec_growth_copy_and_free() {
    run(
        "",
        r#"
 #let source_a = std_core::string::string_from_static "7";
 #let source_b = std_core::string::string_from_static "9";
 #let (source_a, result_a) = json_parse_header source_a;
 std_core::string::string_free source_a;
 #let a = #match result_a {
   Result::ok _ _ value => value,
   Result::err _ _ _ => leak_box_new Json Json::null,
 };
 #let (source_b, result_b) = json_parse_header source_b;
 std_core::string::string_free source_b;
 #let b = #match result_b {
   Result::ok _ _ value => value,
   Result::err _ _ _ => leak_box_new Json Json::null,
 };
 #let v = std_core::primitive::vec::vec_new (LeakBox Json) 0i32;
 #let v = std_core::primitive::vec::vec_push (LeakBox Json) v a;
 #let v = std_core::primitive::vec::vec_push (LeakBox Json) v b;
 #let dest = arrayvl_new (LeakBox Json) 2i32;
 #let (v, dest) = std_core::primitive::vec::vec_copy_into (LeakBox Json) v dest;
 #let _ = std_core::primitive::vec::vec_free (LeakBox Json) v;
 #let (dest, cloned) = array_clone dest;
 #let _ = array_free dest;
 #let (cloned, a) = array_get cloned 0i32;
 #let (cloned, b) = array_get cloned 1i32;
 #let _ = array_free cloned;
 #let x = #match leak_box_read Json a { Json::number_i64 n => i32_from_i64 n, _ => 99i32, };
 #let y = #match leak_box_read Json b { Json::number_i64 n => i32_from_i64 n, _ => 99i32, };
 #let _ : () <- IO::sys_exit (i32_add x y);
"#,
        16,
    );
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
 #let (array, len) = std_core::path::pathbuf_into_parts path;
 #let result = {
     #let (array, first) = array_get array 0i32;
     #let (array, nul) = array_get array len;
     #let _ = array_free array;
     i32_add len (i32_add (i32_from_u8 first) (i32_from_u8 nul))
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
pub(super) fn traced_program(p: SourceModule, fail: usize) -> String {
    traced_program_with_live(p, fail, 0)
}
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn traced_program_with_live(p: SourceModule, fail: usize, expected_live: usize) -> String {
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
    fs::write(&exe, super::codegen_cli::source_bytes(&p)).unwrap();
    crate::cli::set_output_executable(&exe).unwrap();
    let out = Command::new("python3")
        .arg(
            std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("../../tests/testcases/owned-memory/trace.py"),
        )
        .arg(&exe)
        .arg(fail.to_string())
        .arg(expected_live.to_string())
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
    .err()
    .unwrap()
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
fn owned_rc_allocation_failure_terminates() {
    let body = "#let r = rc_new i32 1i32; #let (r, s) = rc_share i32 r; rc_release i32 r; rc_release i32 s;";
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
fn owned_json_success_and_failure_return_source() {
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
                Result::ok _ _ value => {{ 1i32 }},
                Result::err _ _ _ => 0i32,
            }};
            #let _ : () <- IO::sys_exit success;
        "#
        );
        run("", &body, i32::from(success));
    }
}

#[test]
fn owned_json_header_leak_box_result_and_error() {
    for (source, expected) in [("42", 42), ("[1,2]", 2), ("[1,]", 99)] {
        let literal = format!("{source:?}");
        let body = format!(
            r#"
            #let source = std_core::string::string_from_static {literal};
            #let (source, result) = std_json::json_parse_header source;
            std_core::string::string_free source;
            #let code = #match result {{
                Result::ok _ _ value => #match leak_box_read Json value {{
                    Json::number_i64 number => std_core::primitive::i32::i32_from_i64 number,
                    Json::array items => #match leak_box_read JsonArray items {{
                        JsonArray::array_cons _ tail => #match leak_box_read JsonArray tail {{
                            JsonArray::array_cons _ _ => 2i32,
                            JsonArray::array_empty => 0i32,
                        }},
                        JsonArray::array_empty => 0i32,
                    }},
                    Json::null => 0i32,
                    Json::json_true => 0i32,
                    Json::json_false => 0i32,
                    Json::number_i32 _ => 0i32,
                    Json::string _ => 0i32,
                    Json::object _ => 0i32,
                }},
                Result::err _ _ _ => 99i32,
            }};
            #let _ : () <- IO::sys_exit code;
        "#
        );
        run("", &body, expected);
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
        #fn text_code : (text : LeakBox JsonString) -> (acc : i32) -> i32 {
            #let fields = leak_box_read JsonString text;
            
            #match fields {
                JsonString::string_empty => acc,
                JsonString::string_cons byte tail => text_code tail (i32_add (i32_mul acc 2i32) (i32_from_u8 byte)),
            }
        }
        #fn array_code : (items : LeakBox JsonArray) -> (acc : i32) -> i32 {
            #let fields = leak_box_read JsonArray items;
            
            #match fields {
                JsonArray::array_empty => acc,
                JsonArray::array_cons head tail => array_code tail (i32_add (i32_mul acc 10i32) (value_code head)),
            }
        }
        #fn value_code : (value : LeakBox Json) -> i32 {
            #let fields = leak_box_read Json value;
            
            #match fields {
                Json::null => 0i32,
                Json::json_true => 1i32,
                Json::json_false => 2i32,
                Json::number_i32 n => n,
                Json::number_i64 n => std_core::primitive::i32::i32_from_i64 n,
                Json::string text => text_code text 0i32,
                Json::array items => array_code items 0i32,
                Json::object entries => { 3i32 },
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

#[test]
fn owned_memory_builtin_alias_and_function_shadowing_preserve_contracts() {
    for decls in [
        "#bind_builtin \"array_get\" #as get_owned; #fn array_get : (n : i32) -> i32 { n }",
        "#fn array_get : (n : i32) -> i32 { n } #bind_builtin \"array_get\" #as get_owned;",
    ] {
        let decls = format!(
            "{decls} #fn array_validate_prefix : (n : i32) -> i32 {{ n }} #fn file_descriptor_code : (n : i32) -> i32 {{ n }}"
        );
        run(
            &decls,
            r#"
            #let a = arrayvl_new i32 1i32;
            #let a = array_set a 0i32 12i32;
            #let (a, first) = get_owned a 0i32;
            #let (a, second) = std_core::primitive::array::array_get a 0i32;
            array_free a;
            #let array_free = array_get 5i32;
            #let _ : () <- IO::sys_exit (i32_add array_free (i32_add first second));
        "#,
            29,
        );
        for body in [
            "#let a = arrayvl_new i32 1i32; #let (a, x) = get_owned a 0u8; array_free a;",
            "#let a = arrayvl_new i32 1i32; #let (a, x) = get_owned a 0i32;",
            "#let a = arrayvl_new i32 1i32; #let (b, x) = get_owned a 0i32; array_free a; array_free b;",
        ] {
            assert!(compile(&decls, body).is_err(), "{body}");
        }
    }
}

#[test]
fn owned_recursive_json_in_statement_branches_emits_internal_functions() {
    for (flag, expected) in [(true, 42), (false, 43)] {
        let branch = |number: i32| {
            format!(
                r#"
                #let source = std_core::string::string_from_static "[{number}]";
                #let (source,result) = std_json::json_parse_header source;
                std_core::string::string_free source;
                #let code = #match result {{
                    Result::ok _ _ value => #match leak_box_read Json value {{
                        Json::array items => #match leak_box_read JsonArray items {{
                            JsonArray::array_cons item tail => #match leak_box_read Json item {{
                                Json::number_i64 value => std_core::primitive::i32::i32_from_i64 value,
                                _ => 90i32,
                            }},
                            _ => 91i32,
                        }},
                        _ => 92i32,
                    }},
                    _ => 93i32,
                }};
                #let _ <- IO::sys_exit code;
                "#
            )
        };
        let body = format!(
            "#let flag = {flag}; #if flag {{ {} }} #else {{ {} }};",
            branch(42),
            branch(43)
        );
        run("", &body, expected);
    }
}

#[test]
fn legacy_json_repeat_parse_minimal() {
    run(
        "",
        r#"
 #let source = std_core::string::string_from_static "7";
 #let (source, result) = json_parse source;
 std_core::string::string_free source;
 #let source = std_core::string::string_from_static "9";
 std_core::string::string_free source;
 #let _ : () <- IO::sys_exit 0i32;
"#,
        0,
    );
}

#[test]
fn legacy_json_repeat_parse_returns_independent_sources_and_results() {
    for (first, second, expected) in [
        ("7", "9", 16),
        ("[1,", "9", 109),
        ("7", "[1,", 107),
        ("[1,", "[1,", 200),
        ("[1,[2],{\"k\":\"a\\nb\"}]", "9", 59),
    ] {
        for free_first_before in [false, true] {
            let free_before = if free_first_before {
                "std_core::string::string_free source_a;"
            } else {
                ""
            };
            let free_after = if free_first_before {
                ""
            } else {
                "std_core::string::string_free source_a;"
            };
            let body = format!(
                r#"
 #let source_a = std_core::string::string_from_static {first:?};
 #let (source_a, result_a) = json_parse source_a;
 {free_before}
 #let source_b = std_core::string::string_from_static {second:?};
 #let (source_b, result_b) = json_parse source_b;
 {free_after}
 std_core::string::string_free source_b;
 #let a = #match result_a {{
   Result::ok _ _ value => #match leak_box_read Json value {{ Json::number_i32 n => n, _ => 50i32, }},
   Result::err _ _ _ => 100i32,
 }};
 #let b = #match result_b {{
   Result::ok _ _ value => #match leak_box_read Json value {{ Json::number_i32 n => n, _ => 50i32, }},
   Result::err _ _ _ => 100i32,
 }};
 #let _ : () <- IO::sys_exit (i32_add a b);
"#
            );
            run("", &body, expected);
        }
    }
}

#[test]
fn legacy_json_results_survive_vec_growth_copy_and_free() {
    run(
        "",
        r#"
 #let source_a = std_core::string::string_from_static "7";
 #let (source_a, result_a) = json_parse source_a;
 std_core::string::string_free source_a;
 #let a = #match result_a { Result::ok _ _ value => value, Result::err _ _ _ => leak_box_new Json Json::null, };
 #let source_b = std_core::string::string_from_static "9";
 #let (source_b, result_b) = json_parse source_b;
 std_core::string::string_free source_b;
 #let b = #match result_b { Result::ok _ _ value => value, Result::err _ _ _ => leak_box_new Json Json::null, };
 #let v = std_core::primitive::vec::vec_new (LeakBox Json) 0i32;
 #let v = std_core::primitive::vec::vec_push (LeakBox Json) v a;
 #let v = std_core::primitive::vec::vec_push (LeakBox Json) v b;
 #let dest = arrayvl_new (LeakBox Json) 2i32;
 #let (v, dest) = std_core::primitive::vec::vec_copy_into (LeakBox Json) v dest;
 #let _ = std_core::primitive::vec::vec_free (LeakBox Json) v;
 #let (dest, cloned) = array_clone dest;
 #let _ = array_free dest;
 #let (cloned, a) = array_get cloned 0i32;
 #let (cloned, b) = array_get cloned 1i32;
 #let _ = array_free cloned;
 #let x = #match leak_box_read Json a { Json::number_i32 n => n, _ => 99i32, };
 #let y = #match leak_box_read Json b { Json::number_i32 n => n, _ => 99i32, };
 #let _ : () <- IO::sys_exit (i32_add x y);
"#,
        16,
    );
}

#[test]
fn statement_branches_preserve_pure_call_scalar_slots() {
    let decls = r#"
#fn flags : (value : i32) -> (i32, i64, f32, u8, bool) {
    #loop (flag : bool = i32_eq value 7i32) {
        #break (value, 9i64, 3.0f32, 2u8, flag);
    }
}
"#;
    for body in [
        "#if true { #let _ = flags 7i32; }; #let _ <- IO::sys_exit 42i32;",
        "#if false { } #else { #let _ = flags 7i32; }; #let _ <- IO::sys_exit 42i32;",
        "#if true { #let _ = flags 7i32; } #else { #let _ = flags 8i32; }; #let _ <- IO::sys_exit 42i32;",
    ] {
        run(decls, body, 42);
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_rc_corrupt_refcounts_trap_before_share() {
    let program = compile("", "#let r = rc_new i32 1i32; #let (r,s) = rc_share i32 r; rc_release i32 r; rc_release i32 s;").unwrap();
    let dir = std::env::temp_dir().join(format!("neco-rc-corrupt-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    let binary = dir.join("fixture");
    std::fs::write(&binary, super::codegen_cli::source_bytes(&program)).unwrap();
    crate::cli::set_output_executable(&binary).unwrap();
    for count in [i32::MAX, 0, -1] {
        let result = super::common_ir_artifacts::command_output(
            std::process::Command::new("python3")
                .arg(
                    std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                        .join("../../tests/testcases/owned-memory/trace-rc-corruption.py"),
                )
                .arg(&binary)
                .arg(count.to_string()),
        );
        assert!(result.status.success(), "{count}: {result:?}");
        assert!(String::from_utf8_lossy(&result.stdout).contains("\"signal\": 4"));
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn owned_slots_moves_scalar_and_empty_state() {
    run(
        "",
        r#"
        #let slots = owned_slots_new i32 3i32;
        #let (slots, full) = owned_slots_occupied slots 1i32;
        #let slots = owned_slots_put_empty slots 1i32 37i32;
        #let (slots, n) = owned_slots_take_full slots 1i32;
        #let (slots, empty) = owned_slots_occupied slots 1i32;
        owned_slots_free_empty slots;
        #let _ : () <- IO::sys_exit (#if bool_or full empty { 99i32 } #else { n });
    "#,
        37,
    );
}

#[test]
fn owned_slots_rejects_invalid_source_and_erased_evidence() {
    for (declarations, body) in [
        (
            "#fn unused : (s : OwnedSlots Type[0]) -> () { owned_slots_free_empty s }",
            "()",
        ),
        (
            "",
            "#let a = owned_slots_new i32 1i32; #let b = a; owned_slots_free_empty a; owned_slots_free_empty b;",
        ),
        (
            "",
            "#let a = owned_slots_new i32 1i32; #let a = owned_slots_put_empty a 0i32 7u8; owned_slots_free_empty a;",
        ),
        ("", "#let a = owned_slots_new i32 1i32; ()"),
        (
            "",
            "#let a = owned_slots_new Type[0] 1i32; owned_slots_free_empty a;",
        ),
        (
            "#struct Info : Type[0] { kind : Type[0], number : i32, }",
            "#let a = owned_slots_new Info 1i32; owned_slots_free_empty a;",
        ),
        (
            "#struct Infinite : Type[0] { next : Infinite, }",
            "#let a = owned_slots_new Infinite 1i32; owned_slots_free_empty a;",
        ),
        (
            "",
            "#let a = owned_slots_new i32 (IO::argc ()); owned_slots_free_empty a;",
        ),
        (
            "",
            "#let a = owned_slots_new (DeviceView i32) 1i32; owned_slots_free_empty a;",
        ),
    ] {
        assert!(
            compile(declarations, body).is_err(),
            "accepted: {declarations} {body}"
        );
    }
}
