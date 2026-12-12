use super::support::*;
use std::{fs, process::Command};

#[test]
fn std_inference_control_cpu_both_startups() {
    let mut body = String::new();
    for (prompt, requested, capacity, allow_zero, expected) in [
        (1, 0, 1, true, true),
        (1, 0, 1, false, false),
        (1, 1, 1, true, false),
        (0, 0, 1, true, false),
        (1, 0, 0, true, false),
        (1, 0, -1, true, false),
        (1, -1, 32, true, false),
        (-1, 1, 32, false, false),
        (0, 1, 32, false, false),
        (31, 1, 32, false, true),
        (32, 0, 32, true, true),
        (32, 1, 32, false, false),
        (33, 0, 32, true, false),
        (30, 2, 32, false, true),
        (31, 2, 32, false, false),
        (1, i32::MAX, 32, false, false),
        (1, i32::MIN, 32, true, false),
        (i32::MAX, 0, i32::MAX, true, true),
        (i32::MAX, 1, i32::MAX, false, false),
        (1, i32::MAX - 1, i32::MAX, false, true),
        (1, i32::MAX, i32::MAX, false, false),
        (1, 0, i32::MIN, true, false),
    ] {
        body += &format!(
            "#if budget_fits {prompt}i32 {requested}i32 {capacity}i32 {allow_zero} {{ #if {} {{ #let _ <- IO::panic \"budget\"; }}; }} #else {{ #if {expected} {{ #let _ <- IO::panic \"budget\"; }}; }};\n",
            !expected
        );
    }
    // Expected codes are independent of the library's ADT representation.
    for (tokens, generated, requested, capacity, eos, expected) in [
        (1, 0, 1, 32, false, 0),
        (1, 0, 1, 32, true, 0),
        (1, 0, 0, 32, true, 1),
        (0, 0, 0, 1, false, 1),
        (2, 1, 3, 32, true, 2),
        (2, 1, 1, 32, true, 2),
        (32, 1, 1, 32, true, 2),
        (32, 1, 9, 32, true, 2),
        (32, 1, 1, 32, false, 1),
        (32, 1, 9, 32, false, 3),
        (33, 1, 9, 32, false, 3),
        (31, 1, 9, 32, false, 0),
        (3, 3, 2, 32, false, 1),
        (i32::MAX, i32::MAX, 1, i32::MAX, false, 1),
        (-1, 0, 1, 32, true, -1),
        (1, -1, 1, 32, true, -1),
        (1, 0, -1, 32, true, -1),
        (1, 0, 1, 0, true, -1),
        (1, 0, 1, -1, true, -1),
        (1, 2, 1, 32, true, -1),
        (i32::MIN, 0, 1, 32, false, -1),
    ] {
        body += &format!(
            "#let code = #match stop_reason {tokens}i32 {generated}i32 {requested}i32 {capacity}i32 {eos} {{ Result::err _ _ e => #match e {{ ControlError::invalid_arguments => -1i32, }}, Result::ok _ _ r => #match r {{ StopReason::continue => 0i32, StopReason::requested => 1i32, StopReason::eos => 2i32, StopReason::capacity => 3i32, }}, }}; #if bool_not (i32_eq code {expected}i32) {{ #let _ <- IO::panic \"stop\"; }};\n"
        );
    }
    for mode in ["kernel-start", "libc-start"] {
        let dir = runtime_temp_dir("std-inference-control");
        std::os::unix::fs::symlink(repo_root().join("std"), dir.join("std")).unwrap();
        fs::write(dir.join("neco-package.json"), format!(r#"{{"name":"inference-control","native-link-mode":"{mode}","felis-bin-entrypoints":["main.fe"]}}"#)).unwrap();
        fs::write(dir.join("main.fe"), format!("#use std_inference::control::budget_fits;\n#use std_inference::control::stop_reason;\n#use std_inference::control::StopReason;\n#use std_inference::control::ControlError;\n#use std_core::result::Result;\n#use std_core::primitive::bool::bool_not;\n#use std_core::primitive::i32::i32_eq;\n#use std_core::io::IO;\n#entrypoint main;\n#fn main : () #with IO {{ {body} () }}\n")).unwrap();
        let output = run_fixture_output(&dir, "std-inference-control");
        assert!(output.status.success(), "{mode}: {output:?}");
        assert!(output.stdout.is_empty());
        assert!(output.stderr.is_empty());
        fs::remove_dir_all(dir).unwrap();
    }
}

#[test]
fn std_inference_http_openai_public_boundaries_and_cleanup() {
    fn array(bytes: &[u8]) -> String {
        let mut s = format!("#let a = arrayvl_new u8 {}i32;\n", bytes.len());
        for (i, b) in bytes.iter().enumerate() {
            s += &format!("#let a = array_set a {i}i32 {b}u8;\n");
        }
        s
    }
    let mut body = String::from("#let fd <- IO::stdout;\n");
    let cases = [
        vec![],
        b"quote\"\\\n".to_vec(),
        vec![0xe2, 0x82],
        vec![0xff, b'x'],
    ];
    for bytes in &cases {
        body += &array(bytes);
        body += &format!(
            r#"
#let (a,model,r) = response a {}i32 StopReason::eos (string_from_static "m\"\\\n");
array_free a; string_free model;
#let _ <- #match r {{ Result::err _ _ e => IO::panic "response", Result::ok _ _ pair => {{
 #let (out,n) = pair; #let (out,_) <- IO::sys_write fd out n; array_free out; #let _ <- IO::sys_write fd "\n" 1i32; ()
}}, }};
"#,
            bytes.len()
        );
    }
    for (n, reason, expected) in [
        (-1, "requested", 2),
        (2, "requested", 2),
        (0, "continue", 1),
        (0, "capacity", 1),
        (i32::MAX, "eos", 2),
    ] {
        body += &format!(
            r#"
#let (a,model,r) = response (arrayvl_new u8 1i32) {n}i32 StopReason::{reason} (string_from_static "m");
array_free a; string_free model;
#let code = #match r {{ Result::err _ _ e => #match e {{ ResponseError::invalid_reason => 1i32, ResponseError::invalid_length => 2i32, ResponseError::overflow => 3i32, }}, Result::ok _ _ pair => {{ #let (out,n) = pair; array_free out; 0i32 }}, }};
#let _ <- require (i32_eq code {expected}i32);
"#
        );
    }
    // Conservative UTF-8 limit, expansion after replacement, and combined
    // model/content escaping overflow must return inputs and no partial output.
    for (n, byte, model_len) in [(43601, 97, 1), (14534, 255, 1), (43600, 0, 43600)] {
        body += &format!(
            r#"
#let a = #loop (a : ArrayVL u8 = arrayvl_new u8 {n}i32) (j : i32 = 0i32) {{ #if i32_eq j {n}i32 {{ #break a; }}; #continue (array_set a j {byte}u8) (i32_add j 1i32); }};
#let model = string_from_static "{}";
#let (a,model,r) = response a {n}i32 StopReason::requested model; array_free a; string_free model;
#let ok = #match r {{ Result::err _ _ e => #match e {{ ResponseError::overflow => true, ResponseError::invalid_reason => false, ResponseError::invalid_length => false, }}, Result::ok _ _ pair => {{ #let (out,n) = pair; array_free out; false }}, }}; #let _ <- require ok;
"#,
            "x".repeat(model_len)
        );
    }
    for valid in [true, false] {
        let input = if valid {
            br#"{"model":"m","messages":[{"role":"user","content":"x"}]}"#.as_slice()
        } else {
            b"{}"
        };
        body += &array(input);
        body += &format!(
            r#"
#let (a,model,r) = parse_request a (string_from_static "m"); array_free a; string_free model;
#let ok = #match r {{ Result::err _ _ e => false, Result::ok _ _ request => {{ free request; true }}, }}; #let _ <- require (#if {valid} {{ ok }} #else {{ bool_not ok }});
"#
        );
    }
    // Explicit limits do not couple byte length to the token reservation.
    // Legacy wrappers retain their original 32-token contract.
    for (requested, tokens, bytes, expected) in [
        ("31", 32, 4, true),
        ("32", 32, 4, true),
        ("33", 32, 4, false),
        ("33", 8192, 4, true),
        ("8191", 8192, 4, true),
        ("8192", 8192, 4, true),
        ("8193", 8192, 4, false),
        ("0", 8192, 4, false),
        ("-1", 8192, 4, false),
        ("2147483648", 8192, 4, false),
        ("2147483647", i32::MAX, 4, true),
        ("1", 1, 4, true),
        ("9", 1, 4, false),
        ("1", 0, 4, false),
        ("1", -1, 4, false),
        ("1", 8192, 3, false),
        ("1", 8192, -1, false),
        ("1", 8192, i32::MAX, false),
    ] {
        let input = format!(
            r#"{{"model":"m","messages":[{{"role":"user","content":"xxxx"}}],"max_tokens":{requested}}}"#
        );
        body += &array(input.as_bytes());
        body += &format!(
            r#"
#let (a,model,r) = std_inference::http::parse_request_with_limits a (string_from_static "m") {tokens}i32 {bytes}i32;
array_free a; string_free model;
#let ok = #match r {{ Result::err _ _ e => false, Result::ok _ _ request => {{ free request; true }}, }};
#let _ <- require (#if {expected} {{ ok }} #else {{ bool_not ok }});
"#
        );
    }
    for (n, byte, text_limit, output_limit, expected) in [
        (1, 97, 1, 512, true),
        (2, 97, 1, 512, false),
        (1, 255, 2, 512, false),
        (1, 255, 3, 512, true),
        (70, 0, 70, 256, false),
        (1, 97, -1, 512, false),
        (1, 97, i32::MAX, 512, false),
        (1, 97, 1, -1, false),
        (1, 97, 1, 143, false),
        (1, 97, 1, i32::MAX, false),
    ] {
        body += &format!(
            r#"
#let a = #loop (a : ArrayVL u8 = arrayvl_new u8 {n}i32) (i : i32 = 0i32) {{ #if i32_eq i {n}i32 {{ #break a; }}; #continue (array_set a i {byte}u8) (i32_add i 1i32); }};
#let (a,model,r) = std_inference::http::response_with_limits a {n}i32 StopReason::requested (string_from_static "m") {text_limit}i32 {output_limit}i32;
array_free a; string_free model;
#let ok = #match r {{ Result::err _ _ e => false, Result::ok _ _ pair => {{ #let (out,n) = pair; array_free out; true }}, }};
#let _ <- require (#if {expected} {{ ok }} #else {{ bool_not ok }});
"#
        );
    }
    for mode in ["kernel-start", "libc-start"] {
        let dir = runtime_temp_dir("inference-http");
        std::os::unix::fs::symlink(repo_root().join("std"), dir.join("std")).unwrap();
        fs::write(dir.join("neco-package.json"), format!(r#"{{"name":"inference-http","native-link-mode":"{mode}","felis-bin-entrypoints":["main.fe"]}}"#)).unwrap();
        fs::write(dir.join("main.fe"), format!(r#"
#use std_inference::http::response;
#use std_inference::http::ResponseError;
#use std_inference::http::parse_request;
#use std_inference::http::free;
#use std_inference::control::StopReason;
#use std_core::primitive::array::ArrayVL;
#use std_core::primitive::array::arrayvl_new;
#use std_core::primitive::array::array_set;
#use std_core::primitive::array::array_free;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::bool::bool_not;
#use std_core::string::string_from_static;
#use std_core::string::string_free;
#use std_core::result::Result;
#use std_core::io::IO;
#fn require : (ok : bool) -> () #with IO {{ #if bool_not ok {{ #let _ <- IO::panic "boundary"; }}; () }}
#entrypoint main;
#fn main : () #with IO {{ {body} () }}
"#)).unwrap();
        let binary = compile_fixture(&dir, "inference-http");
        let output = Command::new(&binary).output().unwrap();
        assert!(output.status.success(), "{mode}: {output:?}");
        let lines: Vec<_> = std::str::from_utf8(&output.stdout)
            .unwrap()
            .lines()
            .collect();
        assert_eq!(lines.len(), cases.len());
        for (line, raw) in lines.iter().zip(&cases) {
            // Independent full expected JSON bytes, including model escaping.
            let escaped = String::from_utf8_lossy(raw)
                .replace('\\', "\\\\")
                .replace('"', "\\\"")
                .replace('\n', "\\u000a");
            assert_eq!(
                *line,
                format!(
                    "{{\"object\":\"chat.completion\",\"model\":\"m\\\"\\\\\\u000a\",\"choices\":[{{\"index\":0,\"message\":{{\"role\":\"assistant\",\"content\":\"{escaped}\"}},\"finish_reason\":\"stop\"}}]}}"
                )
            );
        }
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
