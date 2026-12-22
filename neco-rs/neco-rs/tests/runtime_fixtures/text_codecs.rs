#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{fs, os::unix::fs::symlink, process::Command};

fn array(name: &str, bytes: &[u8]) -> String {
    let mut s = format!("#let {name} = arrayvl_new u8 {}i32;\n", bytes.len());
    for (i, b) in bytes.iter().enumerate() {
        s += &format!("#let {name} = array_set {name} {i}i32 {b}u8;\n");
    }
    s
}
fn check_bytes(name: &str, bytes: &[u8]) -> String {
    let mut s = String::new();
    for (i, b) in bytes.iter().enumerate() {
        s += &format!(
            "#let ({name},b) = array_get {name} {i}i32; #let _ <- require (i32_eq (i32_from_u8 b) {b}i32);\n"
        );
    }
    s
}
#[test]
fn text_codecs_boundaries_and_cleanup_both_startups() {
    let mut body = String::new();
    // Independent Rust Unicode replacement oracle plus explicit malformed prefixes.
    for bytes in [
        vec![],
        b"ASCII".to_vec(),
        vec![0xc2, 0x80],
        vec![0xdf, 0xbf],
        vec![0xe0, 0xa0, 0x80],
        vec![0xed, 0x9f, 0xbf],
        vec![0xef, 0xbf, 0xbf],
        vec![0xf0, 0x90, 0x80, 0x80],
        vec![0xf4, 0x8f, 0xbf, 0xbf],
        vec![0xc0, 0x80],
        vec![0xed, 0xa0, 0x80],
        vec![0xf4, 0x90, 0x80, 0x80],
        vec![0x80],
        vec![0xe2, 0x82],
        vec![0xf0, 0x90, 0x80, b'x'],
        vec![0xe2, b'A', 0x80],
        vec![0xe6, 0x97, 0xa5],
    ] {
        let expected = String::from_utf8_lossy(&bytes).into_owned().into_bytes();
        body += &array("a", &bytes);
        body += &format!(
            "#let (a,r) = utf8_replace a {}i32; #let (out,n) <- replacement r; #let _ <- require (i32_eq n {}i32);\n",
            bytes.len(),
            expected.len()
        );
        body += &check_bytes("a", &bytes);
        body += &check_bytes("out", &expected);
        body += "array_free a; array_free out;\n";
    }
    for n in [-1, 2, i32::MAX] {
        body += &format!(
            "#let (a,r) = utf8_replace (arrayvl_new u8 1i32) {n}i32; #let _ <- require (#match r {{ Result::err _ _ e => #match e {{ Utf8Error::invalid_length => true, Utf8Error::size_overflow => false, }}, Result::ok _ _ pair => {{ #let (out,n) = pair; array_free out; false }}, }}); array_free a;\n"
        );
    }
    for (n, code) in [
        (-1, -1),
        (0, 0),
        (715827882, 2147483646),
        (715827883, -2),
        (i32::MAX, -2),
    ] {
        body += &format!(
            "#let code = #match utf8_replacement_capacity {n}i32 {{ Result::ok _ _ size => size, Result::err _ _ e => #match e {{ Utf8Error::invalid_length => -1i32, Utf8Error::size_overflow => -2i32, }}, }}; #let _ <- require (i32_eq code {code}i32);\n"
        );
    }
    // Success, malformed syntax before/after the budget, and aggregate budget.
    type JsonStringCase = (Vec<u8>, i32, i32, i32, Vec<u8>);
    let mut strings: Vec<JsonStringCase> = vec![
        (b"\"\"".to_vec(), 0, 0, 0, vec![]),
        (
            br#""\uD83D\uDCA9\n\"\\\/\b\f\r\t""#.to_vec(),
            20,
            20,
            0,
            "💩\n\"\\/\u{8}\u{c}\r\t".as_bytes().to_vec(),
        ),
        (br#""\uD800""#.to_vec(), 20, 20, 1, vec![]),
        (br#""\uDC00""#.to_vec(), 20, 20, 1, vec![]),
        (b"\"a\\".to_vec(), 20, 20, 1, vec![]),
        (b"\"\x01\"".to_vec(), 0, 0, 1, vec![]),
        (b"\"a\"".to_vec(), 0, 20, 2, vec![]),
        (b"\"a\"".to_vec(), 20, 0, 2, vec![]),
        (b"\"a\\x\"".to_vec(), 1, 1, 1, vec![]),
        (b"\"ab\\x\"".to_vec(), 1, 1, 2, vec![]),
        (br#""\uD83D\uDCA9""#.to_vec(), 4, 3, 2, vec![]),
    ];
    // Reuse a buffer after malformed input and a failed append, then decode
    // a shorter string without consuming the stale suffix.
    body += "#let out = arrayvl_new u8 4i32;\n";
    for (bytes, start, status, expected) in [
        (br#""\uD83D\uDCA9""#.as_slice(), 0, 0, "💩"),
        (br#""ab\x""#, 0, 1, ""),
        (br#""a\uD83D\uDCA9""#, 0, 2, ""),
        (br#" "z""#, 1, 0, "z"),
        (br#""""#, 0, 0, ""),
        (br#""abc""#, -1, 1, ""),
        (br#""abc""#, 5, 1, ""),
        (br#""abc""#, 1, 1, ""),
    ] {
        body += &array("a", bytes);
        body += &format!(
            "#let (a,next,out,n,status) = json_cursor_bytes_into a {start}i32 out; #let _ <- require (i32_eq status {status}i32); array_free a;\n"
        );
        if status == 0 {
            body += &format!(
                "#let _ <- require (i32_eq next {}i32); #let _ <- require (i32_eq n {}i32);\n",
                bytes.len(),
                expected.len()
            );
            body += &check_bytes("out", expected.as_bytes());
        }
    }
    body += "array_free out;\n";
    for n in [512, 513, 4096, 4097] {
        let mut s = vec![b'"'];
        s.extend(vec![b'a'; n]);
        s.push(b'"');
        strings.push((s, 4096, 4096, if n > 4096 { 2 } else { 0 }, vec![b'a'; n]));
    }
    for (bytes, max, total, expected, decoded) in strings {
        // Use a loop for large strings to keep the fixture source bounded.
        if bytes.len() > 500 {
            body += &format!(
                "#let a = arrayvl_new u8 {}i32; #let a = array_set a 0i32 34u8; #let a = #loop (a : ArrayVL u8 = a) (i : i32 = 1i32) {{ #if i32_eq i {}i32 {{ #break (array_set a i 34u8); }}; #continue (array_set a i 97u8) (i32_add i 1i32); }};\n",
                bytes.len(),
                bytes.len() - 1
            );
        } else {
            body += &array("a", &bytes);
        }
        body += &format!(
            "#let (a,r) = json_cursor_bytes_with_limits a 0i32 {max}i32 {total}i32; #let code <- #match r {{ Result::err _ _ e => error_code e, Result::ok _ _ value => {{ #let (next,out,n,left) = value; #let _ <- require (i32_eq next {}i32); #let _ <- require (i32_eq n {}i32); #let _ <- require (i32_eq left {}i32);",
            bytes.len(),
            decoded.len(),
            total - decoded.len() as i32
        );
        if decoded.len() < 500 {
            body += &check_bytes("out", &decoded);
        } else {
            body += "#let (out,b) = array_get out (i32_sub n 1i32); #let _ <- require (i32_eq (i32_from_u8 b) 97i32);";
        }
        body += &format!(
            "array_free out; 0i32 }}, }}; #let _ <- require (i32_eq code {expected}i32); array_free a;\n"
        );
    }
    for (bytes, start, max, total) in [
        (vec![], 0, 1, 1),
        (b"x".to_vec(), 0, 1, 1),
        (b"\"\"".to_vec(), -1, 1, 1),
        (b"\"\"".to_vec(), 2, 1, 1),
        (b"\"\"".to_vec(), 0, -1, 1),
        (b"\"\"".to_vec(), 0, 1, -1),
    ] {
        body += &array("a", &bytes);
        body += &format!(
            "#let (a,r) = json_cursor_bytes_with_limits a {start}i32 {max}i32 {total}i32; #let code = #match r {{ Result::err _ _ e => error_code e, Result::ok _ _ value => {{ #let (next,out,n,left) = value; array_free out; 0i32 }}, }}; #let _ <- require (i32_eq code 3i32);\n"
        );
        body += &check_bytes("a", &bytes);
        body += "array_free a;\n";
    }
    for bytes in [vec![0x80], vec![0xed, 0xa0, 0x80], vec![0xe2, 0x82]] {
        body += &array("a", &bytes);
        body += "#let (a,valid) = std_json::json_cursor_source a; #let _ <- require (bool_not valid);\n";
        body += &check_bytes("a", &bytes);
        body += "array_free a;\n";
    }
    // Preserve the old 512-byte API, even when the new one accepts 513.
    for (n, expected) in [(512, 0), (513, 2)] {
        body += &format!(
            "#let a = arrayvl_new u8 {}i32; #let a = array_set a 0i32 34u8; #let a = #loop (a : ArrayVL u8 = a) (i : i32 = 1i32) {{ #if i32_eq i {}i32 {{ #break (array_set a i 34u8); }}; #continue (array_set a i 97u8) (i32_add i 1i32); }}; #let (a,next,out,n,status) = json_cursor_bytes a 0i32; #let _ <- require (i32_eq status {expected}i32); array_free a; array_free out;\n",
            n + 2,
            n + 1
        );
    }
    // All failure paths return both owners and preserve every destination byte.
    for (bytes, n, used, limit, code) in [
        (b"abc".to_vec(), 3, 1, 4, 0),
        (b"\"\\\x00\x1f/".to_vec(), 5, 1, 24, 0),
        (b"\"\\\x00\x1f/".to_vec(), 5, 1, 16, 2),
        (vec![0xe2, 0x82], 2, 1, 24, 1),
        (vec![0x80], 1, 24, 24, 1),
        (vec![b'a'], -1, 0, 24, 3),
        (vec![b'a'], 2, 0, 24, 3),
        (vec![b'a'], 1, -1, 24, 3),
        (vec![b'a'], 1, 1, 0, 3),
        (vec![b'a'], 1, 0, 25, 3),
        (vec![b'a'], 1, i32::MAX, i32::MAX, 3),
    ] {
        body += &array("a", &bytes);
        body += "#let dest = #loop (dest : ArrayVL u8 = arrayvl_new u8 24i32) (i : i32 = 0i32) { #if i32_eq i 24i32 { #break dest; }; #continue (array_set dest i 88u8) (i32_add i 1i32); };\n";
        body += &format!(
            "#let (a,dest,r) = json_escape_utf8_into a {n}i32 dest {used}i32 {limit}i32; #let code <- #match r {{ Result::err _ _ e => error_code e, Result::ok _ _ end => {{ #let _ <- require (i32_eq end {}i32); 0i32 }}, }}; #let _ <- require (i32_eq code {code}i32);\n",
            if bytes == b"abc" { 4 } else { 18 }
        );
        body += &check_bytes("a", &bytes);
        if code != 0 {
            body += &check_bytes("dest", &[b'X'; 24]);
        } else {
            let escaped = if bytes == b"abc" {
                b"abc".to_vec()
            } else {
                br#"\"\\\u0000\u001f/"#.to_vec()
            };
            let mut expected = vec![b'X'];
            expected.extend(escaped);
            expected.resize(24, b'X');
            body += &check_bytes("dest", &expected);
        }
        body += "array_free a; array_free dest;\n";
    }
    for mode in ["kernel-start", "libc-start"] {
        let dir = runtime_temp_dir("text-codecs");
        symlink(repo_root().join("std"), dir.join("std")).unwrap();
        fs::write(dir.join("neco-package.json"),format!(r#"{{"name":"text-codecs","felis-bin-entrypoints":["main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
        fs::write(dir.join("main.fe"),format!(r#"
#use std_core::io::IO;
#use std_core::primitive::array::ArrayVL;
#use std_core::primitive::array::arrayvl_new;
#use std_core::primitive::array::array_get;
#use std_core::primitive::array::array_set;
#use std_core::primitive::array::array_free;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::i32::i32_sub;
#use std_core::primitive::i32::i32_from_u8;
#use std_core::primitive::bool::bool_not;
#use std_core::result::Result;
#use std_core::utf8::utf8_replace;
#use std_core::utf8::utf8_replacement_capacity;
#use std_core::utf8::Utf8Error;
#use std_json::json_cursor_bytes_with_limits;
#use std_json::json_cursor_bytes;
#use std_json::json_cursor_bytes_into;
#use std_json::json_escape_utf8_into;
#use std_json::JsonStringError;
#fn require : (ok : bool) -> () #with IO {{ #if bool_not ok {{ #let _ <- IO::panic "codec mismatch"; }}; () }}
#fn error_code : (e : JsonStringError) -> i32 {{ #match e {{ JsonStringError::malformed => 1i32, JsonStringError::limit => 2i32, JsonStringError::invalid_argument => 3i32, }} }}
#fn replacement : (r : Result (ArrayVL u8,i32) Utf8Error) -> (ArrayVL u8,i32) #with IO {{ #match r {{ Result::ok _ _ pair => pair, Result::err _ _ e => {{ #let _ <- IO::panic "replacement"; }}, }} }}
#entrypoint main;
#fn main : () #with IO {{ {body} () }}
"#)).unwrap();
        let binary = compile_fixture(&dir, "text-codecs");
        let out = Command::new(&binary).output().unwrap();
        assert!(out.status.success(), "{mode}: {out:?}");
        let trace = Command::new("python3")
            .arg(repo_root().join("tests/testcases/owned-memory/trace.py"))
            .arg(&binary)
            .args(["0", "0", "--program-only"])
            .output()
            .unwrap();
        assert!(trace.status.success(), "{trace:?}");
        let record = String::from_utf8(trace.stdout).unwrap();
        assert!(
            record.contains("\"exit\": 0") && record.contains("\"live\": 0"),
            "{mode}: {record}"
        );
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(dir).unwrap();
    }
}
