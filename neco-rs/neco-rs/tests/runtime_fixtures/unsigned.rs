#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{
    fs,
    io::Write,
    os::unix::fs::symlink,
    process::{Command, Stdio},
};

fn imports() -> String {
    let mut s = String::from("#use std_core::io::IO;\n#use std_core::ptx::PTX;\n");
    for module in [
        "i32", "i64", "u8", "u32", "u64", "array", "rc", "leak_box", "vec",
    ] {
        let text =
            fs::read_to_string(repo_root().join(format!("std/std_core/src/primitive/{module}.fe")))
                .unwrap();
        for line in text.lines() {
            if let Some(name) = line
                .strip_prefix("#pub #use ")
                .and_then(|s| s.strip_suffix(';'))
            {
                s.push_str(&format!("#use std_core::primitive::{module}::{name};\n"));
            }
        }
    }
    s
}
fn build(source: &str, gpu: bool, mode: &str) -> (std::path::PathBuf, std::path::PathBuf) {
    let temp = runtime_temp_dir("unsigned");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir_all(package.join("src")).unwrap();
    let libs = if gpu {
        ",\"native-libraries\":[\"cuda\"]"
    } else {
        ""
    };
    fs::write(package.join("neco-package.json"),format!("{{\"name\":\"unsigned\",\"felis-bin-entrypoints\":[\"src/main.fe\"],\"native-link-mode\":\"{mode}\"{libs}}}")).unwrap();
    fs::write(package.join("src/main.fe"), imports() + source).unwrap();
    let binary = compile_fixture(&package, "main");
    (temp, binary)
}
fn run(source: &str, gpu: bool, mode: &str, input: &[u8], expected: i32, execute: bool) {
    let (temp, binary) = build(source, gpu, mode);
    if gpu {
        let ptx = fs::read_to_string(temp.join("package/.neco/kernel.ptx")).unwrap();
        assert!(!ptx.contains('\0'));
        if source.contains("u64_mod") || source.contains("u32_mod") {
            for op in ["div.u", "rem.u", "setp.gt.u", "and.b", "trap;"] {
                assert!(ptx.contains(op), "missing {op}: {ptx}");
            }
        }
    }
    if execute {
        let mut child = Command::new(&binary)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        child.stdin.take().unwrap().write_all(input).unwrap();
        let output = child.wait_with_output().unwrap();
        assert_eq!(
            output.status.code(),
            Some(expected),
            "GPU={gpu}: {output:?}"
        );
        assert!(output.stdout.is_empty() && output.stderr.is_empty());
    }
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}
const OPS: [&str; 13] = [
    "add", "sub", "mul", "div", "mod", "xor", "shl", "shr", "eq", "lt", "lte", "gt", "gte",
];
fn vectors(bits: u32) -> Vec<[u64; 15]> {
    let mask = if bits == 64 {
        u64::MAX
    } else {
        u32::MAX as u64
    };
    let high = 1u64 << (bits - 1);
    let xs = [
        0,
        1,
        high - 1,
        high,
        mask - 1,
        mask,
        0x123456789abcdef & mask,
    ];
    let ys = [
        0,
        1,
        bits as u64 - 1,
        bits as u64,
        bits as u64 + 1,
        high,
        mask,
    ];
    xs.into_iter()
        .flat_map(|x| {
            ys.into_iter().map(move |y| {
                let count = (y & (bits as u64 - 1)) as u32;
                let divisor = y.max(1);
                [
                    x,
                    y,
                    x.wrapping_add(y) & mask,
                    x.wrapping_sub(y) & mask,
                    x.wrapping_mul(y) & mask,
                    x / divisor,
                    x % divisor,
                    x ^ y,
                    x.wrapping_shl(count) & mask,
                    x >> count,
                    (x == y) as u64,
                    (x < y) as u64,
                    (x <= y) as u64,
                    (x > y) as u64,
                    (x >= y) as u64,
                ]
            })
        })
        .collect()
}
fn expression(ty: &str, op: &str, x: &str, y: &str) -> String {
    if ["eq", "lt", "lte", "gt", "gte"].contains(&op) {
        format!("(#if {ty}_{op} {x} {y} {{ 1{ty} }} #else {{ 0{ty} }})")
    } else if matches!(op, "div" | "mod") {
        // Zero is a valid shift count; separate tests exercise actual zero divisors.
        format!("({ty}_{op} {x} (#if {ty}_eq {y} 0{ty} {{ 1{ty} }} #else {{ {y} }}))")
    } else {
        format!("({ty}_{op} {x} {y})")
    }
}
fn program(bits: u32, gpu: bool, literals: bool) -> (String, Vec<u8>) {
    let ty = format!("u{bits}");
    let vectors = vectors(bits);
    let n = vectors.len() * 15;
    let get = if gpu {
        "#let (view, x) <- device_get view i; #let (view, y) <- device_get view (i32_add i 1i32);"
    } else {
        "#let (view, x) = array_get view i; #let (view, y) = array_get view (i32_add i 1i32);"
    };
    let mut body = String::new();
    if literals {
        for (i, row) in vectors.iter().enumerate() {
            for (col, op) in OPS.iter().enumerate() {
                let expr = expression(
                    &ty,
                    op,
                    &format!("{}{ty}", row[0]),
                    &format!("{}{ty}", row[1]),
                );
                body += &format!(
                    "#let view {} {} view {}i32 {expr};\n",
                    if gpu { "<-" } else { "=" },
                    if gpu { "device_set" } else { "array_set" },
                    i * 15 + col + 2
                );
            }
        }
        body += "view";
    } else {
        body += &format!(
            "#loop (view : {} {ty} = view) (i : i32 = 0i32) {{ #if i32_eq i {n}i32 {{ #break view; }}; {get}\n",
            if gpu { "DeviceView" } else { "ArrayVL" }
        );
        for (col, op) in OPS.iter().enumerate() {
            let expr = expression(&ty, op, "x", "y");
            body += &format!(
                "#let view {} {} view (i32_add i {}i32) {expr};\n",
                if gpu { "<-" } else { "=" },
                if gpu { "device_set" } else { "array_set" },
                col + 2
            );
        }
        body += "#continue view (i32_add i 15i32); }";
    }
    let mut s = format!(
        "#fn kernel : (view : {} {ty}) -> {} {ty} {} {{ {body} }}\n",
        if gpu { "DeviceView" } else { "ArrayVL" },
        if gpu { "DeviceView" } else { "ArrayVL" },
        if gpu { "#with PTX" } else { "" }
    );
    if gpu {
        s += "#compile_ptx kernel #to kernel_ptx;\n";
    }
    s += &format!(
        r#"
#fn decode : (bytes : ArrayVL u8) -> (offset : i32) -> (ArrayVL u8, {ty}) {{
    #loop (bytes : ArrayVL u8 = bytes) (j : i32 = 0i32) (value : {ty} = 0{ty}) {{
        #if i32_eq j 8i32 {{ #break (bytes,value); }};
        #let (bytes,b) = array_get bytes (i32_add offset j);
        #continue bytes (i32_add j 1i32) ({ty}_add ({ty}_mul value 256{ty}) ({ty}_from_u8 b));
    }}
}}
#entrypoint main;
#fn main : () #with IO {{
    #let bytes = arrayvl_new u8 8192i32;
    #let stdin <- IO::stdin;
    #let (bytes,len) <- IO::sys_read stdin bytes 8192i32;
    #if i32_eq len {input_len}i32 {{}} #else {{ #let _ <- IO::sys_exit 7i32; }};
    #let values = arrayvl_new {ty} {n}i32;
    #let (bytes,values) = #loop (bytes : ArrayVL u8 = bytes) (values : ArrayVL {ty} = values) (i : i32 = 0i32) {{
        #if i32_eq i {n}i32 {{ #break (bytes,values); }};
        #let (bytes,x) = decode bytes (i32_mul i 8i32);
        #continue bytes (array_set values i x) (i32_add i 1i32);
    }};
    array_free bytes;
    #let (values,output) = array_clone values;
"#,
        input_len = n * 8
    );
    if gpu {
        s += &format!(
            r#"
    #let _ <- IO::cu_init 0i32;
    #let (_,device) <- IO::cu_device_get 0i32;
    #let (_,ctx) <- IO::cu_ctx_create_v2 0i32 device;
    #let (_,module) <- IO::cu_module_load_data kernel_ptx;
    #let (_,function) <- IO::cu_module_get_function module "kernel";
    #let (_,view) <- IO::arrayvlptx_new {ty} {n}i32;
    #let (output,view,_) <- IO::arrayvl_to_ptx output view {n}i32;
    #let (view,status) <- IO::cu_launch_kernel function view 1i32 1i32 1i32 1i32 1i32 1i32;
    #if i32_eq status 0i32 {{}} #else {{ #let _ <- IO::sys_exit 4i32; }};
    #let (view,output,status) <- IO::arrayvl_from_ptx view output {n}i32;
    #if i32_eq status 0i32 {{}} #else {{ #let _ <- IO::sys_exit 5i32; }};
    #let _ <- IO::device_free view;
"#
        );
    } else {
        s += "    #let output = kernel output;\n";
    }
    s += &format!(
        r#"
    #let (values,output) <- #loop (values : ArrayVL {ty} = values) (output : ArrayVL {ty} = output) (i : i32 = 0i32) {{
        #if i32_eq i {n}i32 {{ #break (values,output); }};
        #let (values,a) = array_get values i;
        #let (output,b) = array_get output i;
        #if {ty}_eq a b {{}} #else {{ #let _ <- IO::sys_exit 6i32; }};
        #continue values output (i32_add i 1i32);
    }};
    array_free values; array_free output;
"#
    );
    if gpu {
        s += "    #let _ <- IO::cu_module_unload module; #let _ <- IO::cu_ctx_destroy_v2 ctx;\n";
    }
    s += "() }";
    (
        s,
        vectors
            .iter()
            .flatten()
            .flat_map(|n| n.to_be_bytes())
            .collect(),
    )
}
#[test]
fn unsigned_vectors_cpu_both_startups() {
    for bits in [32, 64] {
        for literals in [false, true] {
            let (s, input) = program(bits, false, literals);
            for mode in ["kernel-start", "libc-start"] {
                run(&s, false, mode, &input, 0, true);
            }
        }
        for op in ["div", "mod"] {
            let source = format!(
                "#entrypoint main; #fn main : () #with IO {{ #let _ <- IO::sys_exit (i32_from_u{bits} (u{bits}_{op} 1u{bits} 0u{bits})); () }}"
            );
            for mode in ["kernel-start", "libc-start"] {
                run(&source, false, mode, &[], 101, true);
            }
        }
    }
}
#[test]
fn unsigned_vectors_ptx_generation() {
    for bits in [32, 64] {
        let (s, input) = program(bits, true, false);
        run(&s, true, "libc-start", &input, 0, false);
    }
}
#[test]
#[ignore = "requires CUDA device and libcuda.so.1"]
fn unsigned_vectors_cuda_runtime_and_literals() {
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }
    for bits in [32, 64] {
        for literals in [false, true] {
            let (s, input) = program(bits, true, literals);
            run(&s, true, "libc-start", &input, 0, true);
        }
    }
}

fn conversion_program(gpu: bool) -> (String, Vec<u8>) {
    // Independent host bit model: mask at source width, sign extend signed sources,
    // truncate at destination width, then sign extend signed destination storage.
    let types = [
        ("i32", 32, true),
        ("i64", 64, true),
        ("u8", 8, false),
        ("u32", 32, false),
        ("u64", 64, false),
    ];
    let raw = [
        0u64,
        1,
        127,
        128,
        255,
        256,
        0x7fffffff,
        0x80000000,
        0xffffffff,
        0x100000000,
        0x7fffffffffffffff,
        0x8000000000000000,
        u64::MAX,
    ];
    let mut expected = Vec::new();
    let mut body = String::new();
    for (src, src_bits, src_signed) in types {
        for (dest, dest_bits, dest_signed) in types {
            if src == dest || ![src, dest].iter().any(|t| matches!(*t, "u32" | "u64")) {
                continue;
            }
            for x in raw {
                let mask = |bits: u32| {
                    if bits == 64 {
                        u64::MAX
                    } else {
                        (1u64 << bits) - 1
                    }
                };
                let source_bits = x & mask(src_bits);
                let extended = if src_signed && source_bits & (1u64 << (src_bits - 1)) != 0 {
                    source_bits | !mask(src_bits)
                } else {
                    source_bits
                };
                let bits = extended & mask(dest_bits);
                let value = if dest_signed && bits & (1u64 << (dest_bits - 1)) != 0 {
                    bits | !mask(dest_bits)
                } else {
                    bits
                };
                let i = expected.len();
                expected.push(x);
                expected.push(value);
                let input = if src == "u64" {
                    "x".to_string()
                } else {
                    format!("({src}_from_u64 x)")
                };
                let converted = format!("({dest}_from_{src} {input})");
                let output = if dest == "u64" {
                    converted
                } else {
                    format!("(u64_from_{dest} {converted})")
                };
                if gpu {
                    body += &format!(
                        "#let (view,x) <- device_get view {i}i32; #let view <- device_set view {}i32 {output};\n",
                        i + 1
                    );
                } else {
                    body += &format!(
                        "#let (view,x) = array_get view {i}i32; #let view = array_set view {}i32 {output};\n",
                        i + 1
                    );
                }
            }
        }
    }
    // Reuse the public transfer/read/compare harness, replacing only its kernel
    // and input vector size; the actual operands are loaded from input memory.
    let (mut source, _) = program(64, gpu, false);
    let start = source.find(" { #loop").unwrap() + 3;
    let end = source
        .find("\n#compile_ptx")
        .unwrap_or_else(|| source.find("\n#fn decode").unwrap());
    source.replace_range(start..end, &format!("{body} view }}\n"));
    source = source
        .replace(
            &format!("{}i32", vectors(64).len() * 15),
            &format!("{}i32", expected.len()),
        )
        .replace(
            &format!("{}i32", vectors(64).len() * 15 * 8),
            &format!("{}i32", expected.len() * 8),
        );
    (
        source,
        expected.iter().flat_map(|x| x.to_be_bytes()).collect(),
    )
}
#[test]
fn unsigned_all_integer_conversion_pairs_cpu() {
    let (s, input) = conversion_program(false);
    for mode in ["kernel-start", "libc-start"] {
        run(&s, false, mode, &input, 0, true);
    }
}
#[test]
#[ignore = "requires CUDA device and libcuda.so.1"]
fn unsigned_all_integer_conversion_pairs_cuda() {
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }
    let (s, input) = conversion_program(true);
    // No binary arithmetic appears in this specialized kernel.
    let (temp, binary) = build(&s, true, "libc-start");
    let mut child = Command::new(&binary)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child.stdin.take().unwrap().write_all(&input).unwrap();
    let output = child.wait_with_output().unwrap();
    assert!(output.status.success(), "{output:?}");
    assert!(output.stdout.is_empty() && output.stderr.is_empty());
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}
#[test]
fn unsigned_containers_copy_clone_and_aggregate_round_trips() {
    let mut source = String::from(
        "#use std_core::Clone; #use std_core::Copy; #fn dup : (t : Type[0]) -> (x : t) -> (t,t) #requires Copy t { (x,x) }\n#struct Pair : Type[0] { a : u32, b : u64, } #impl Copy Pair {}\n#type Maybe : (t : Type[0]) -> Type[0] { some : (t : Type[0]) -> t -> Maybe t, none : (t : Type[0]) -> Maybe t, }\n#fn bounce : (p : Pair) -> Pair { #loop (p : Pair = p) { #break p; } }\n#entrypoint main; #fn main : () #with IO {\n",
    );
    for (ty, max) in [("u32", u32::MAX as u64), ("u64", u64::MAX)] {
        source += &format!(
            r#"
#let (x,y) = dup {ty} {max}{ty};
#if {ty}_eq x y {{}} #else {{ #let _ <- IO::sys_exit 1i32; }};
#let m = Maybe::some {ty} x;
#let (m,n) = Clone::clone (Maybe {ty}) m;
#let x = #match m {{ Maybe::some _ payload => payload, Maybe::none _ => 0{ty}, }};
#let y = #match n {{ Maybe::some _ payload => payload, Maybe::none _ => 0{ty}, }};
#if {ty}_eq x y {{}} #else {{ #let _ <- IO::sys_exit 2i32; }};
#let a = array_set (array_new {ty} 1i32) 0i32 x;
#let (a,b) = Clone::clone (Array {ty} 1i32) a;
#let (a,x) = array_get a 0i32; #let (b,y) = array_get b 0i32;
array_free a; array_free b;
#if {ty}_eq x y {{}} #else {{ #let _ <- IO::sys_exit 3i32; }};
#let a = array_set (arrayvl_new {ty} 1i32) 0i32 x;
#let a = arrayvl_resize a 2i32;
#let (a,b) = Clone::clone (ArrayVL {ty}) a;
#let (a,x) = array_get a 0i64; #let (b,y) = array_get b 0i32;
array_free a; array_free b;
#if {ty}_eq x y {{}} #else {{ #let _ <- IO::sys_exit 4i32; }};
#let v = vec_push {ty} (vec_new {ty} 0i32) x;
#let (v,w) = Clone::clone (Vec {ty}) v;
#let (v,x) = vec_get {ty} v 0i32; #let (w,y) = vec_get {ty} w 0i32;
#let _ = vec_free {ty} v; #let _ = vec_free {ty} w;
#if {ty}_eq x y {{}} #else {{ #let _ <- IO::sys_exit 5i32; }};
#let r = rc_new {ty} x; #let (r,s) = Clone::clone (Rc {ty}) r;
rc_release {ty} r; #let (s,x) = rc_read {ty} s; rc_release {ty} s;
#let l = leak_box_new {ty} x; #let (l,k) = Clone::clone (LeakBox {ty}) l;
#let x = leak_box_read {ty} l; #let y = leak_box_read {ty} k;
#if {ty}_eq x {max}{ty} {{}} #else {{ #let _ <- IO::sys_exit 6i32; }};
#if {ty}_eq y x {{}} #else {{ #let _ <- IO::sys_exit 7i32; }};
"#
        );
    }
    source += "#let p = bounce (Pair { a = 4294967295u32, b = 18446744073709551615u64 }); #let (p,q) = Clone::clone Pair p; #if u32_eq q.a 4294967295u32 { #if u64_eq p.b 18446744073709551615u64 {} #else { #let _ <- IO::sys_exit 8i32; }; } #else { #let _ <- IO::sys_exit 9i32; }; () }";
    for mode in ["kernel-start", "libc-start"] {
        run(&source, false, mode, &[], 0, true);
    }
}

fn typed_scalar_program() -> String {
    r#"
#fn kernel : (view : DeviceView u64) -> (x : u32) -> (y : u64) -> DeviceView u64 #with PTX {
    #let view <- device_set view 0i32 (u64_from_u32 x);
    #let view <- device_set view 1i32 y; view
}
#compile_ptx kernel #to kernel_ptx;
#entrypoint main; #fn main : () #with IO {
    #let _ <- IO::cu_init 0i32; #let (_,dev) <- IO::cu_device_get 0i32;
    #let (_,ctx) <- IO::cu_ctx_create_v2 0i32 dev;
    #let (_,view) <- IO::arrayvlptx_new u64 2i32;
    #let ((view,x,y),status) <- IO::cu_launch_typed kernel (view,4294967295u32,18446744073709551615u64) 1i32 1i32 1i32 1i32 1i32 1i32;
    #let output = arrayvl_new u64 2i32;
    #let (view,output,status) <- IO::arrayvl_from_ptx view output 2i32;
    #let (output,a) = array_get output 0i32; #let (output,b) = array_get output 1i32;
    array_free output; #let _ <- IO::device_free view; #let _ <- IO::cu_ctx_destroy_v2 ctx;
    #if u64_eq a (u64_from_u32 x) { #if u64_eq b y {} #else { #let _ <- IO::sys_exit 2i32; }; } #else { #let _ <- IO::sys_exit 1i32; }; ()
}
"#.into()
}
#[test]
fn unsigned_typed_scalar_launch_generation() {
    run(&typed_scalar_program(), true, "libc-start", &[], 0, false);
}
#[test]
#[ignore = "requires CUDA device and libcuda.so.1"]
fn unsigned_typed_scalar_launch_cuda() {
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }
    run(&typed_scalar_program(), true, "libc-start", &[], 0, true);
}
#[test]
#[ignore = "requires CUDA device and libcuda.so.1"]
fn unsigned_zero_division_cuda_uses_existing_failure_path() {
    use std::os::unix::process::ExitStatusExt;
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }
    for bits in [32, 64] {
        for op in ["div", "mod"] {
            let (mut source, mut input) = program(bits, true, false);
            let start = source.find(" { #loop").unwrap() + 3;
            let end = source.find("\n#compile_ptx").unwrap();
            source.replace_range(start..end,&format!("#let (view,x) <- device_get view 0i32; #let (view,y) <- device_get view 1i32; #let view <- device_set view 2i32 (u{bits}_{op} x y); view }}\n"));
            input[8..16].fill(0);
            let (temp, binary) = build(&source, true, "libc-start");
            let ptx = fs::read_to_string(temp.join("package/.neco/kernel.ptx")).unwrap();
            assert!(ptx.contains(" trap;"));
            let mut child = Command::new(&binary)
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()
                .unwrap();
            child.stdin.take().unwrap().write_all(&input).unwrap();
            let output = child.wait_with_output().unwrap();
            // Host CUDA synchronization already uses UD2 for Driver API errors.
            assert_eq!(output.status.signal(), Some(4), "{bits} {op}: {output:?}");
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
            cleanup_fixture_binary(&binary);
            fs::remove_dir_all(temp).unwrap();
        }
    }
}
