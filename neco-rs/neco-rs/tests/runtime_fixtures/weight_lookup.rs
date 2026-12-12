//! Capacity must not replace logical Vec bounds when searching immutable bytes.
use super::support::*;
use std::{
    fs,
    os::unix::{fs::symlink, process::ExitStatusExt},
    process::Command,
};

#[test]
fn weight_lookup_preserves_logical_bounds_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("weight-lookup-bounds");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        fs::write(
            temp.join("neco-package.json"),
            r#"{"workspace":{"members":["probe"]}}"#,
        )
        .unwrap();
        let package = temp.join("probe");
        fs::create_dir_all(package.join("src")).unwrap();
        fs::write(package.join("neco-package.json"), format!(r#"{{"name":"probe","felis-bin-entrypoints":["src/main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
        let model = temp.join("input.safetensors");
        let header = br#"{"model":{"dtype":"F32","shape":[1],"data_offsets":[0,4]}}"#;
        let mut bytes = (header.len() as u64).to_le_bytes().to_vec();
        bytes.extend_from_slice(header);
        bytes.extend_from_slice(&1.0f32.to_le_bytes());
        fs::write(&model, bytes).unwrap();
        let source = r#"
#use std_core::io::IO;
#use std_core::primitive::vec::vec_new;
#use std_core::primitive::vec::vec_push;
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_gte;
#use std_core::primitive::static_bytes::StaticBytes;
#use std_core::primitive::static_bytes::static_bytes_get;
#use std_core::result::Result;
#use std_core::path::pathbuf_new;
#use std_core::path::pathbuf_push;
#use std_core::string::string_from_static;
#use std_core::string::string_free;
#use std_safetensors::SafetensorsSelection;
#use std_safetensors::safetensors_read_f32_batch;
#use std_safetensors::safetensors_f32_batch_free;
#fn batch_probe : (bad : bool) -> () #with IO {
    #let path = pathbuf_new 128i32;
    #let text = string_from_static "MODEL_PATH";
    #let (path, text) = pathbuf_push path text;
    string_free text;
    #let name : StaticBytes = "model";
    #let limit = #if bad { 2i32 } #else { 5i32 };
    #let names = #loop (names : std_core::primitive::vec::Vec u8 = vec_new u8 128i32) (i : i32 = 0i32) {
        #if i32_gte i limit { #break names; };
        #continue (vec_push u8 names (static_bytes_get name i)) (i32_add i 1i32);
    };
    #let selection = SafetensorsSelection::selection names (vec_push i32 (vec_new i32 1i32) 5i32);
    #let result <- safetensors_read_f32_batch path selection 1i32;
    #let code = #match result { Result::ok _ _ batch => { safetensors_f32_batch_free batch; 0i32 }, Result::err _ _ _ => 1i32, };
    #let _ <- IO::sys_exit code;
    ()
}
#entrypoint main;
#fn main : () #with IO {
    #let argc <- IO::argc ();
    #let _ <- batch_probe (i32_eq argc 2i32);
    ()
}
"#.replace("MODEL_PATH", model.to_str().unwrap());
        fs::write(package.join("src/main.fe"), source).unwrap();
        let binary = compile_fixture(&package, "bounds");
        let cli = temp.join("cli");
        assert_eq!(
            neco_rs::run_cli(vec![
                "neco-rs".into(),
                "build".into(),
                package.display().to_string(),
                "--output".into(),
                cli.display().to_string()
            ])
            .unwrap(),
            0
        );
        assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
        for exe in [&binary, &cli] {
            for (args, trap) in [
                (vec![], false),
                (vec!["short"], true),
            ] {
                let output = Command::new(exe).args(args).output().unwrap();
                if trap {
                    assert_eq!(output.status.signal(), Some(4), "{output:?}");
                } else {
                    assert_eq!(output.status.code(), Some(0), "{output:?}");
                }
                assert!(output.stdout.is_empty() && output.stderr.is_empty());
            }
        }
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn json_source_preserves_logical_length_bytes_and_capacity_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("json-source-view");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        let package = temp.join("probe");
        fs::create_dir_all(package.join("src")).unwrap();
        fs::write(package.join("neco-package.json"), format!(r#"{{"name":"json-view-probe","felis-bin-entrypoints":["src/main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
        fs::write(package.join("src/main.fe"), r#"
#use std_core::io::IO;
#use std_core::string::String;
#use std_core::string::string_from_arrayvl;
#use std_core::string::string_as_arrayvl;
#use std_core::string::string_len;
#use std_core::string::string_capacity;
#use std_core::string::string_get_u8;
#use std_core::string::string_free;
#use std_core::primitive::array::arrayvl_new;
#use std_core::primitive::array::array_set;
#use std_core::primitive::array::array_get;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_gte;
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::i32::i32_gt;
#use std_core::primitive::i32::i32_from_u8;
#use std_core::primitive::bool::bool_and;
#use std_core::primitive::bool::bool_not;
#use std_core::primitive::leak_box::LeakBox;
#use std_core::result::Result;
#use std_json::Json;
#use std_json::JsonParseError;
#use std_json::json_parse;
#use std_json::json_parse_header;
#use std_json::json_parse_header_with_string_limit;
#fn check_source : (source : String) -> (length : i32) -> (first : i32) -> String #with IO {
    #let (source, actual_len) = string_len source;
    #let (source, capacity) = string_capacity source;
    #let okay = bool_and (i32_eq actual_len length) (i32_eq capacity 128i32);
    #if bool_not okay { #let _ <- IO::sys_exit 19i32; };
    #let (source, okay) = #loop (source : String = source) (i : i32 = 0i32) {
        #if i32_gte i length { #break (source, true); };
        #let expected = #if i32_eq i 0i32 { first } #else #if i32_eq length 2i32 { 125i32 }
            #else #if i32_eq i 1i32 { 117i32 } #else { 108i32 };
        #let (source, byte) = string_get_u8 source i;
        #if bool_not (i32_eq (i32_from_u8 byte) expected) { #break (source, false); };
        #continue source (i32_add i 1i32);
    };
    #let bytes = string_as_arrayvl source;
    #let (bytes, marker) = array_get bytes length;
    #let okay = bool_and okay (i32_eq (i32_from_u8 marker) 120i32);
    #if bool_not okay { #let _ <- IO::sys_exit 19i32; };
    string_from_arrayvl bytes length
}
#fn check_result : (result : Result (LeakBox Json) JsonParseError) -> (expected : bool) -> () #with IO {
    #let actual = #match result { Result::ok _ _ _ => true, Result::err _ _ _ => false, };
    #let okay = #if actual { expected } #else { bool_not expected };
    #if bool_not okay { #let _ <- IO::sys_exit 20i32; };
    ()
}
#entrypoint main;
#fn main : () #with IO {
    #let argc <- IO::argc ();
    #let bytes = arrayvl_new u8 128i32;
    #let (bytes, length, first, valid) = #if i32_eq argc 1i32 {
        (array_set (array_set bytes 0i32 123u8) 1i32 125u8, 2i32, 123i32, true)
    } #else #if i32_eq argc 2i32 {
        (array_set bytes 0i32 255u8, 1i32, 255i32, false)
    } #else #if i32_eq argc 3i32 {
        (array_set bytes 0i32 91u8, 1i32, 91i32, false)
    } #else #if i32_eq argc 4i32 {
        (array_set (array_set (array_set (array_set bytes 0i32 110u8) 1i32 117u8) 2i32 108u8) 3i32 108u8, 4i32, 110i32, true)
    } #else { (bytes, 0i32, 0i32, false) };
    // This byte is deliberately present in spare capacity, outside String.len.
    #let bytes = array_set bytes length 120u8;
    #let source = string_from_arrayvl bytes length;
    #let (source, result) = json_parse source;
    #let _ <- check_result result valid;
    #let source <- check_source source length first;
    #let (source, result) = json_parse_header source;
    #let _ <- check_result result valid;
    #let source <- check_source source length first;
    #let (source, result) = json_parse_header_with_string_limit source 32768i32;
    #let _ <- check_result result valid;
    #let source <- check_source source length first;
    string_free source;
    ()
}
"#).unwrap();
        let binary = compile_fixture(&package, "json-view");
        let cli = temp.join("cli");
        assert_eq!(
            neco_rs::run_cli(vec![
                "neco-rs".into(),
                "build".into(),
                package.display().to_string(),
                "--output".into(),
                cli.display().to_string()
            ])
            .unwrap(),
            0
        );
        assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
        for exe in [&binary, &cli] {
            for count in 0..5 {
                let output = Command::new(exe)
                    .args(vec!["case"; count])
                    .output()
                    .unwrap();
                assert_eq!(
                    output.status.code(),
                    Some(0),
                    "{mode} / {count}: {output:?}"
                );
                assert!(output.stdout.is_empty() && output.stderr.is_empty());
            }
        }
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn safetensors_validation_buffers_preserve_boundaries_and_error_order_both_startups() {
    let tensor = r#"{"dtype":"F32","shape":[0],"data_offsets":[0,0]}"#;
    let object = |keys: &[&str]| {
        format!(
            "{{{}}}",
            keys.iter()
                .map(|key| format!("{key}:{tensor}"))
                .collect::<Vec<_>>()
                .join(",")
        )
    };
    let mut cases = vec![
        ("empty object", "{}".to_string(), 42),
        ("prefixes and decoded zero", object(&[r#""a""#, r#""aa""#, r#""a\u0000""#, r#""\u0000""#]), 42),
        ("UTF-8 is byte equality, not normalization", object(&[r#""é""#, r#""e\u0301""#]), 42),
        ("escaped duplicate", object(&[r#""a""#, r#""\u0061""#]), 43),
        ("UTF-8 duplicate", object(&[r#""é""#, r#""\u00e9""#]), 43),
        ("embedded zero duplicate", object(&[r#""a\u0000""#, r#""a\u0000""#]), 43),
        ("empty name", object(&[r#""""#]), 43),
        ("duplicate metadata", r#"{"__metadata__":{},"__metadata__":{}}"#.into(), 43),
        ("metadata and tensor", format!(r#"{{"__metadata__":{{"format":"pt"}},"a":{tensor}}}"#), 42),
        // JsonObject traversal preserves source order. At each visited entry,
        // duplicate detection still precedes dtype/schema validation.
        ("duplicate before invalid dtype", r#"{"a":{"dtype":"U16","shape":[0],"data_offsets":[0,0]},"a":{"dtype":"U16","shape":[0],"data_offsets":[0,0]}}"#.into(), 43),
        ("earlier dtype wins before later duplicate", format!(r#"{{"z":{{"dtype":"U16","shape":[0],"data_offsets":[0,0]}},"a":{tensor},"a":{tensor}}}"#), 44),
        ("zero-length inside occupied range", r#"{"a":{"dtype":"F32","shape":[2],"data_offsets":[0,8]},"b":{"dtype":"F32","shape":[0],"data_offsets":[4,4]}}"#.into(), 43),
        ("zero-length at occupied boundary", r#"{"a":{"dtype":"F32","shape":[2],"data_offsets":[0,8]},"b":{"dtype":"F32","shape":[0],"data_offsets":[8,8]}}"#.into(), 42),
        ("overlap", r#"{"a":{"dtype":"F32","shape":[2],"data_offsets":[0,8]},"b":{"dtype":"F32","shape":[1],"data_offsets":[4,8]}}"#.into(), 43),
        ("gap", r#"{"a":{"dtype":"F32","shape":[1],"data_offsets":[4,8]}}"#.into(), 43),
    ];
    let names: Vec<_> = (0..129)
        .map(|i| format!("\"{}{:03}\"", "same-prefix-".repeat(8), i))
        .collect();
    let refs: Vec<_> = names.iter().map(String::as_str).collect();
    cases.push(("growth and long prefixes", object(&refs), 42));
    for index in [0, 63, 128] {
        let mut duplicate = refs.clone();
        duplicate.push(refs[index]);
        cases.push(("duplicate across growth", object(&duplicate), 43));
    }
    for mode in ["kernel-start", "libc-start"] {
        let temp = runtime_temp_dir("safetensors-validation-buffers");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        let package = temp.join("probe");
        fs::create_dir_all(package.join("src")).unwrap();
        fs::write(package.join("neco-package.json"), format!(r#"{{"name":"validation-buffers-probe","felis-bin-entrypoints":["src/main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
        fs::write(
            package.join("src/main.fe"),
            r#"
#use std_core::io::IO;
#use std_core::path::pathbuf_new;
#use std_core::path::pathbuf_push;
#use std_core::string::string_from_static;
#use std_core::string::string_free;
#use std_core::primitive::array::array_free;
#use std_core::primitive::i32::i32_sub;
#use std_core::primitive::i64::i64_from_i32;
#use std_core::result::Result;
#use std_safetensors::SafetensorsHeader;
#use std_safetensors::SafetensorsIndexError;
#use std_safetensors::safetensors_read_header;
#use std_safetensors::safetensors_typed_index;
#use std_safetensors::safetensors_typed_index_free;
#entrypoint main;
#fn main : () #with IO {
    #let argc <- IO::argc ();
    #let path = pathbuf_new 32i32;
    #let name = string_from_static "input.safetensors";
    #let (path, name) = pathbuf_push path name;
    string_free name;
    #let header <- safetensors_read_header path;
    #let code = #match header {
        Result::err _ _ _ => 47i32,
        Result::ok _ _ header => #match header { SafetensorsHeader::header bytes end => {
            #let (bytes, result) = safetensors_typed_index bytes (i32_sub end 8i32) (i64_from_i32 (i32_sub argc 1i32));
            array_free bytes;
            #match result {
                Result::ok _ _ index => { safetensors_typed_index_free index; 42i32 },
                Result::err _ _ error => #match error {
                    SafetensorsIndexError::invalid_schema => 43i32,
                    SafetensorsIndexError::unsupported_dtype => 44i32,
                    SafetensorsIndexError::invalid_json => 45i32,
                    SafetensorsIndexError::resource_limit_exceeded => 46i32,
                },
            }
        }, },
    };
    #let _ <- IO::sys_exit code;
    ()
}
"#,
        )
        .unwrap();
        let binary = compile_fixture(&package, "validation-buffers");
        let cli = temp.join("cli");
        assert_eq!(
            neco_rs::run_cli(vec![
                "neco-rs".into(),
                "build".into(),
                package.display().to_string(),
                "--output".into(),
                cli.display().to_string()
            ])
            .unwrap(),
            0
        );
        assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
        for (name, header, expected) in &cases {
            let payload_len = match *name {
                "zero-length inside occupied range"
                | "zero-length at occupied boundary"
                | "overlap"
                | "gap" => 8,
                _ => 0,
            };
            let mut input = (header.len() as u64).to_le_bytes().to_vec();
            input.extend_from_slice(header.as_bytes());
            input.resize(input.len() + payload_len, 0);
            fs::write(temp.join("input.safetensors"), input).unwrap();
            for exe in [&binary, &cli] {
                let output = Command::new(exe)
                    .args(vec!["byte"; payload_len])
                    .current_dir(&temp)
                    .output()
                    .unwrap();
                assert_eq!(
                    output.status.code(),
                    Some(*expected),
                    "{mode}: {name}: {output:?}"
                );
                assert!(output.stdout.is_empty() && output.stderr.is_empty());
            }
        }
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn json_header_decoder_buffers_release_on_errors_and_all_allocation_faults() {
    let temp = runtime_temp_dir("json-header-decoder-buffers");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("probe");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"json-header-buffer-probe","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    fs::write(package.join("src/main.fe"), r#"#use std_core::io::IO;
#use std_core::string::string_from_static;
#use std_core::string::string_free;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::i32::i32_gte;
#use std_core::primitive::i32::i32_from_u8;
#use std_core::primitive::bool::bool_not;
#use std_core::primitive::leak_box::leak_box_read;
#use std_json::JsonString;
#use std_core::primitive::bool::bool_and;
#use std_core::primitive::leak_box::LeakBox;
#use std_core::result::Result;
#use std_json::Json;
#use std_json::JsonParseError;
#use std_json::json_parse_header;
#use std_json::json_parse_header_with_string_limit;
#fn text_matches : (text : LeakBox JsonString) -> bool {
    #loop (text : LeakBox JsonString = text) (index : i32 = 0i32) {
        #let fields = leak_box_read JsonString text;
        #match fields {
            JsonString::string_empty => { #break (i32_eq index 5i32); },
            JsonString::string_cons byte tail => {
                #if i32_gte index 5i32 { #break false; };
                #let expected = #if i32_eq index 0i32 { 97i32 } #else #if i32_eq index 1i32 { 240i32 }
                    #else #if i32_eq index 2i32 { 159i32 } #else #if i32_eq index 3i32 { 152i32 } #else { 128i32 };
                #if bool_not (i32_eq (i32_from_u8 byte) expected) { #break false; };
                #continue tail (i32_add index 1i32);
            },
        };
    }
}
#fn status : (result : Result (LeakBox Json) JsonParseError) -> i32 {
    #match result {
        Result::ok _ _ value => #match leak_box_read Json value {
            Json::string text => #if text_matches text { 0i32 } #else { 77i32 },
            Json::null => 78i32,
            Json::json_true => 78i32,
            Json::json_false => 78i32,
            Json::number_i32 _ => 78i32,
            Json::number_i64 _ => 78i32,
            Json::array _ => 78i32,
            Json::object _ => 78i32,
        },
        Result::err _ _ error => #match error {
            JsonParseError::invalid_json => 1i32,
            JsonParseError::resource_limit_exceeded => 2i32,
            JsonParseError::unknown_error => 3i32,
        },
    }
}
#entrypoint main;
#fn main : () #with IO {
    #let argc <- IO::argc ();
    #let invalid = i32_eq argc 2i32;
    #let source = #if invalid { string_from_static "\"\\uD800\"" }
        #else { string_from_static "\"\\u0061\\uD83D\\uDE00\"" };
    #let (source, result) = json_parse_header source;
    #let first = status result;
    #let first_expected = #if invalid { 1i32 } #else { 0i32 };
    #let limit = #if i32_eq argc 3i32 { 0i32 } #else #if i32_eq argc 4i32 { 3i32 } #else #if i32_eq argc 5i32 { 5i32 } #else { 32768i32 };
    #let (source, result) = json_parse_header_with_string_limit source limit;
    #let second = status result;
    #let second_expected = #if invalid { 1i32 } #else #if i32_eq argc 3i32 { 2i32 } #else #if i32_eq argc 4i32 { 2i32 } #else { 0i32 };
    string_free source;
    #let okay = bool_and (i32_eq first first_expected) (i32_eq second second_expected);
    #let _ <- IO::sys_exit (#if okay { 0i32 } #else { 77i32 });
    ()
}
"#).unwrap();
    let binary = compile_fixture(&package, "json-header-buffers");
    let cli = temp.join("cli");
    assert_eq!(
        neco_rs::run_cli(vec![
            "neco-rs".into(),
            "build".into(),
            package.display().to_string(),
            "--output".into(),
            cli.display().to_string()
        ])
        .unwrap(),
        0
    );
    assert_eq!(fs::read(&binary).unwrap(), fs::read(&cli).unwrap());
    for exe in [&binary, &cli] {
        for case in 0..5 {
            for fail_at in 0..3 {
                let output = Command::new("python3")
                    .arg("-B")
                    .arg(repo_root().join("tests/trace_json_header_buffer.py"))
                    .arg(exe)
                    .arg(case.to_string())
                    .arg(fail_at.to_string())
                    .output()
                    .unwrap();
                assert!(
                    output.status.success(),
                    "case {case}, fault {fail_at}: {output:?}"
                );
                println!("{}", String::from_utf8_lossy(&output.stdout));
            }
        }
    }
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn owned_json_cursor_string_boundaries() {
    let dir = runtime_temp_dir("owned-json-cursor");
    std::os::unix::fs::symlink(repo_root().join("std"), dir.join("std")).unwrap();
    let mut body = String::new();
    for (input, expected, status) in [
        (r#""plain""#.to_string(), "plain", 0),
        (r#""é👋""#.to_string(), "é👋", 0),
        (r#""\u00e9\uD83D\uDC4B""#.to_string(), "é👋", 0),
        (
            r#""\"\\\/\n\r\t\b\f\u0000""#.to_string(),
            "\"\\/\n\r\t\u{8}\u{c}\0",
            0,
        ),
        (r#""\uD800""#.to_string(), "", 1),
        (r#""\uDC00""#.to_string(), "", 1),
        (r#""\uD800\u0041""#.to_string(), "", 1),
        (r#""\uXXXX""#.to_string(), "", 1),
        (r#""\x20""#.to_string(), "", 1),
        ("\"raw\ncontrol\"".to_string(), "", 1),
        ("\"unterminated".to_string(), "", 1),
        ("null".to_string(), "", 1),
        (format!("\"{}\"", "a".repeat(512)), &"a".repeat(512), 0),
        (format!("\"{}\"", "a".repeat(513)), "", 2),
    ] {
        // Preserve UTF-8 and use only Felis-supported source escapes.
        let literal = |s: &str| {
            let mut out = String::from("\"");
            for ch in s.chars() {
                match ch {
                    '"' => out.push_str("\\\""),
                    '\\' => out.push_str("\\\\"),
                    '\n' => out.push_str("\\n"),
                    '\r' => out.push_str("\\r"),
                    '\t' => out.push_str("\\t"),
                    _ => out.push(ch),
                }
            }
            out.push('"');
            out
        };
        // Construct uncommon control bytes explicitly; JSON input remains escaped.
        let expect = if status == 0 { expected } else { "" };
        if expect
            .bytes()
            .any(|b| b < 32 && !matches!(b, b'\n' | b'\r' | b'\t'))
        {
            body += &format!(
                "#let expected = std_core::string::string_new {}i32;\n",
                expect.len()
            );
            for b in expect.bytes() {
                body +=
                    &format!("#let expected = std_core::string::string_push_u8 expected {b}u8;\n");
            }
        } else {
            body += &format!("#let expected = string_from_static {};\n", literal(expect));
        }
        body += &format!(
            "#let _ <- check_cursor {} expected {status}i32;\n",
            literal(&input)
        );
    }
    body += r#"
#let invalid = array_set (arrayvl_new u8 1i32) 0i32 255u8;
#let (invalid,valid) = std_json::json_cursor_source invalid; array_free invalid;
#if valid { #let _ <- IO::panic "invalid UTF8 accepted"; };
#let (source,next,text,status) = std_json::json_cursor_string (arrayvl_new u8 0i32) -1i32;
array_free source; string_free text;
#if bool_not (i32_eq status 1i32) { #let _ <- IO::panic "cursor index"; };
"#;
    let source = format!(
        r#"
#use std_core::io::IO;
#use std_core::primitive::array::ArrayVL;
#use std_core::primitive::array::arrayvl_new;
#use std_core::primitive::array::array_set;
#use std_core::primitive::array::array_free;
#use std_core::primitive::static_bytes::static_bytes_get;
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::bool::bool_not;
#use std_core::string::string_from_static;
#use std_core::string::string_free;
#use std_core::string::mark_string_eq;
#fn check_cursor : (raw : StaticBytes) -> (expected : std_core::string::String) -> (wanted : i32) -> () #with IO {{
 #let n = static_bytes_len raw;
 #let source = #loop (out : ArrayVL u8 = arrayvl_new u8 n) (i : i32 = 0i32) {{
  #if i32_eq i n {{ #break out; }}; #continue (array_set out i (static_bytes_get raw i)) (i32_add i 1i32);
 }};
 #let (source,valid) = std_json::json_cursor_source source;
 #if bool_not valid {{ #let _ <- IO::panic "UTF8"; }};
 #let (source,next,text,status) = std_json::json_cursor_string source 0i32;
 array_free source;
 #if bool_not (i32_eq status wanted) {{ #let _ <- IO::panic "cursor status"; }};
 #if i32_eq status 0i32 {{
  #if bool_not (i32_eq next n) {{ #let _ <- IO::panic "cursor end"; }};
  #let (text,expected,same) = mark_string_eq text expected;
  string_free text; string_free expected;
  #if bool_not (i32_eq same 1i32) {{ #let _ <- IO::panic "cursor bytes"; }};
 }} #else {{ string_free text; string_free expected; }}; ()
}}
#entrypoint main;
#fn main : () #with IO {{ {body} () }}
"#
    );
    fs::write(dir.join("main.fe"), source).unwrap();
    for mode in ["kernel-start", "libc-start"] {
        fs::write(
            dir.join("neco-package.json"),
            format!(r#"{{"name":"owned-json-cursor","felis-bin-entrypoints":["main.fe"],"native-link-mode":"{mode}"}}"#),
        ).unwrap();
        let output = run_fixture_output(&dir, "owned-json-cursor");
        assert!(output.status.success(), "{mode}: {output:?}");
        assert!(output.stdout.is_empty() && output.stderr.is_empty());
    }
    fs::remove_dir_all(dir).unwrap();
}
