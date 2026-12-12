use super::*;

fn input(header: &str, payload: &[u8]) -> Vec<u8> {
    let mut data = (header.len() as u64).to_le_bytes().to_vec();
    data.extend_from_slice(header.as_bytes());
    data.extend_from_slice(payload);
    data
}

fn fixture(source: &str, label: &str) -> (std::path::PathBuf, std::path::PathBuf) {
    let dir = runtime_temp_dir(label);
    fs::write(
        dir.join("neco-package.json"),
        r#"{"name":"checked-reader","felis-bin-entrypoints":["main.fe"]}"#,
    )
    .unwrap();
    fs::write(dir.join("main.fe"), source).unwrap();
    std::os::unix::fs::symlink(repo_root().join("std"), dir.join("std")).unwrap();
    let binary = compile_fixture(&dir, label);
    (dir, binary)
}

#[test]
fn std_safetensors_checked_all_finite_bf16_patterns_and_f32_bits() {
    let source = fs::read_to_string(repo_root().join("tests/testcases/std-safetensors-bf16-bits/src/main.fe")).unwrap()
        .replace("safetensors_read_bf16_f32_batch path names 65537i32", "safetensors_read_bf16_f32_batch_checked path names 65281i32 32768i32 std_safetensors::SafetensorsValuePolicy::finite_only")
        .replace("65536i32", "65280i32")
        .replace("(i32_shl i 16i32)", "(i32_shl (#if std_core::primitive::i32::i32_lt i 32640i32 { i } #else { i32_add i 128i32 }) 16i32)");
    let edges = [
        0u32, 0x80000000, 1, 0x80000001, 0x007fffff, 0x807fffff, 0x00800000, 0x80800000,
        0x7f7fffff, 0xff7fffff, 0x3f800001,
    ];
    let expected = edges
        .iter()
        .enumerate()
        .map(|(i, b)| format!("#if i32_eq i {i}i32 {{ {}i32 }} #else ", *b as i32))
        .collect::<String>()
        + "{ 0i32 }";
    let source = source.replace("#entrypoint main;", &format!("#fn expected_f32 : (i : i32) -> i32 {{ {expected} }}\n#entrypoint main;"))
        .replace("path names 65281i32", "path names 65291i32")
        .replace("#let (values, value) = array_get values 0i32;\n                    array_free name; array_free shape; array_free values;\n                    i32_eq (i32_bits_from_f32 value) 1065353217i32", r#"#let (values, okay) = #loop (values : std_core::primitive::array::ArrayVL std_core::primitive::f32::f32 = values) (i : i32 = 0i32) {
                        #if i32_gte i 11i32 { #break (values, true); };
                        #let (values, value) = array_get values i;
                        #if std_core::primitive::bool::bool_not (i32_eq (i32_bits_from_f32 value) (expected_f32 i)) { #break (values, false); };
                        #continue values (i32_add i 1i32);
                    };
                    array_free name; array_free shape; array_free values;
                    okay"#);
    let (dir, binary) = fixture(&source, "checked-bf16-bits");
    let mut payload: Vec<u8> = edges.iter().flat_map(|bits| bits.to_le_bytes()).collect();
    for bits in 0..=u16::MAX {
        if bits & 0x7f80 != 0x7f80 {
            payload.extend_from_slice(&bits.to_le_bytes());
        }
    }
    let header = r#"{"bits":{"dtype":"BF16","shape":[65280],"data_offsets":[44,130604]},"f32":{"dtype":"F32","shape":[11],"data_offsets":[0,44]}}"#;
    fs::write(dir.join("fixture.safetensors"), input(header, &payload)).unwrap();
    assert_eq!(
        Command::new(&binary)
            .current_dir(&dir)
            .status()
            .unwrap()
            .code(),
        Some(42)
    );
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(dir).unwrap();
}

fn checked_source() -> String {
    fs::read_to_string(repo_root().join("tests/testcases/std-safetensors-bf16-trace/src/main.fe")).unwrap()
        .replace("#use std_safetensors::safetensors_read_bf16_f32_batch;", "#use std_safetensors::safetensors_read_bf16_f32_batch_checked;")
        .replace("safetensors_read_bf16_f32_batch path names 3i32", "safetensors_read_bf16_f32_batch_checked path names 3i32 32768i32 std_safetensors::SafetensorsValuePolicy::finite_only")
        .replace("Result::err _ _ error => #match error {\n            SafetensorsPayloadError", "Result::err _ _ error => #match error {\n            std_safetensors::SafetensorsCheckedError::nonfinite => 71i32,\n            std_safetensors::SafetensorsCheckedError::payload error => #match error {\n            SafetensorsPayloadError")
        .replace("_ => 67i32,\n        },", "_ => 67i32,\n            },\n        },")
}

#[test]
fn std_safetensors_checked_nonfinite_priority_and_cleanup() {
    let (dir, binary) = fixture(&checked_source(), "checked-reader-faults");
    let header = r#"{"b":{"dtype":"F32","shape":[1],"data_offsets":[4,8]},"empty":{"dtype":"BF16","shape":[0],"data_offsets":[8,8]},"a":{"dtype":"BF16","shape":[1,2],"data_offsets":[0,4]}}"#;
    let payload = [0x80, 0x3f, 0x20, 0xc0, 0, 0, 0x40, 0x40];
    let data = input(header, &payload);
    let mut cases = vec![(data.clone(), 42)];
    for bits in [0x7f800000u32, 0xff800000, 0x7fc00001, 0x7f800001] {
        let mut p = payload;
        p[4..].copy_from_slice(&bits.to_le_bytes());
        cases.push((input(header, &p), 71));
    }
    for bits in [0x7f80u16, 0xff80, 0x7fc1, 0x7f81] {
        let mut p = payload;
        p[..2].copy_from_slice(&bits.to_le_bytes());
        let mut bytes = input(header, &p);
        // Nonfinite in the first physical tensor wins over trailing data,
        // even though the request lists the F32 tensor first.
        bytes.push(1);
        cases.push((bytes, 71));
        cases.push((input(header, &p[..6]), 71));
    }
    cases.push((input(&header.replace("[0,4]", "[0,3]"), &payload), 70));
    cases.push((data[..data.len() - 1].to_vec(), 61));
    cases.push(([data.as_slice(), &[0]].concat(), 62));
    for (bytes, code) in &cases {
        fs::write(dir.join("fixture.safetensors"), bytes).unwrap();
        assert_eq!(
            Command::new(&binary)
                .current_dir(&dir)
                .status()
                .unwrap()
                .code(),
            Some(*code)
        );
    }
    // Unselected nonfinite values are consumed without applying value policy.
    let skip_header = header
        .replace("[4,8]", "[8,12]")
        .replace("[8,8]", "[12,12]")
        .replace("[0,4]", "[4,8]")
        .replace(
            "}}",
            "},\"skip\":{\"dtype\":\"F32\",\"shape\":[1],\"data_offsets\":[0,4]}}",
        );
    fs::write(
        dir.join("fixture.safetensors"),
        input(
            &skip_header,
            &[0x7fc00001u32.to_le_bytes().as_slice(), &payload].concat(),
        ),
    )
    .unwrap();
    assert_eq!(
        Command::new(&binary)
            .current_dir(&dir)
            .status()
            .unwrap()
            .code(),
        Some(42)
    );

    #[cfg(all(target_os = "linux", target_arch = "x86_64"))]
    {
        let tracer = repo_root().join("tests/testcases/std-safetensors-batch/trace.py");
        let mut baseline = None;
        let mut nonfinite = payload;
        nonfinite[4..].copy_from_slice(&0x7f800001u32.to_le_bytes());
        for (bytes, limit, fail_after, expected) in [
            (data.clone(), 1, -1, 42),
            (data.clone(), 3, -1, 42),
            (data.clone(), 3, 6, 63),
            (data.clone(), 1, 8, 63),
            (input(header, &nonfinite), 1, -1, 71),
            (input(header, &nonfinite), 3, -1, 71),
            (data[..data.len() - 1].to_vec(), 1, -1, 61),
            ([data.as_slice(), &[0]].concat(), 1, -1, 62),
        ] {
            fs::write(dir.join("fixture.safetensors"), bytes).unwrap();
            let output = Command::new("python3")
                .arg(&tracer)
                .arg(&binary)
                .arg((8 + header.len()).to_string())
                .arg(limit.to_string())
                .arg(fail_after.to_string())
                .arg(expected.to_string())
                .current_dir(&dir)
                .output()
                .unwrap();
            assert!(
                output.status.success(),
                "{}",
                String::from_utf8_lossy(&output.stderr)
            );
            let record = String::from_utf8(output.stdout).unwrap();
            println!("checked batch: {record}");
            let histogram = record.lines().nth(1).unwrap().to_string();
            if let Some(ref baseline) = baseline {
                assert_eq!(&histogram, baseline);
            } else {
                baseline = Some(histogram);
            }
        }
    }
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(dir).unwrap();
}
