use super::*;

fn file(header: &str, payload: &[u8]) -> Vec<u8> {
    let mut bytes = (header.len() as u64).to_le_bytes().to_vec();
    bytes.extend_from_slice(header.as_bytes());
    bytes.extend_from_slice(payload);
    bytes
}

const MIXED: &str = r#"{"b":{"dtype":"F32","shape":[1],"data_offsets":[4,8]},"empty":{"dtype":"BF16","shape":[0],"data_offsets":[8,8]},"a":{"dtype":"BF16","shape":[1,2],"data_offsets":[0,4]}}"#;
const PAYLOAD: &[u8] = &[0x80, 0x3f, 0x20, 0xc0, 0, 0, 0x40, 0x40];

#[test]
fn std_safetensors_bf16_index_contracts() {
    let root = repo_root().join("tests/testcases/std-safetensors-bf16-index");
    assert_eq!(run_fixture_status(&root, "bf16-index").code(), Some(42));
}

#[test]
fn std_safetensors_bf16_all_bit_patterns() {
    let root = repo_root().join("tests/testcases/std-safetensors-bf16-bits");
    let binary = compile_fixture(&root, "bf16-bits");
    let dir = runtime_temp_dir("bf16-bits");
    // F32's nonzero low half precedes BF16, catching a stale word buffer.
    let mut payload = 0x3f800001u32.to_le_bytes().to_vec();
    for bits in 0..=u16::MAX {
        payload.extend_from_slice(&bits.to_le_bytes());
    }
    let header = r#"{"bits":{"dtype":"BF16","shape":[65536],"data_offsets":[4,131076]},"f32":{"dtype":"F32","shape":[1],"data_offsets":[0,4]}}"#;
    fs::write(dir.join("fixture.safetensors"), file(header, &payload)).unwrap();
    assert_eq!(
        Command::new(&binary)
            .current_dir(&dir)
            .status()
            .unwrap()
            .code(),
        Some(42)
    );
    fs::remove_dir_all(dir).unwrap();
    cleanup_fixture_binary(&binary);
}

#[test]
fn std_safetensors_bf16_selection_and_file_errors() {
    let root = repo_root().join("tests/testcases/std-safetensors-bf16-batch");
    let binary = compile_fixture(&root, "bf16-batch");
    let legacy_root = repo_root().join("tests/testcases/std-safetensors-batch-trace");
    let legacy = compile_fixture(&legacy_root, "bf16-legacy-reject");
    let dir = runtime_temp_dir("bf16-batch");
    let bytes = file(MIXED, PAYLOAD);
    for (input, expected) in [
        (bytes.clone(), 42),
        (bytes[..bytes.len() - 1].to_vec(), 61),
        (
            {
                let mut b = bytes.clone();
                b.push(0);
                b
            },
            62,
        ),
        (file(&MIXED.replace("BF16", "F16"), PAYLOAD), 69),
        (file(&MIXED.replace("[0,4]", "[0,3]"), PAYLOAD), 70),
        (file(&MIXED.replace("[4,8]", "[2,6]"), PAYLOAD), 70),
    ] {
        fs::write(dir.join("fixture.safetensors"), input).unwrap();
        assert_eq!(
            Command::new(&binary)
                .current_dir(&dir)
                .status()
                .unwrap()
                .code(),
            Some(expected)
        );
    }
    // Expanded F32 storage exceeds the hard array limit although BF16 bytes fit.
    // No payload allocation/read is allowed before this capacity rejection.
    let oversized = r#"{"b":{"dtype":"F32","shape":[1],"data_offsets":[1073741820,1073741824]},"empty":{"dtype":"BF16","shape":[0],"data_offsets":[1073741824,1073741824]},"a":{"dtype":"BF16","shape":[536870910],"data_offsets":[0,1073741820]}}"#;
    fs::write(dir.join("fixture.safetensors"), file(oversized, &[])).unwrap();
    assert_eq!(
        Command::new(&binary)
            .current_dir(&dir)
            .status()
            .unwrap()
            .code(),
        Some(66)
    );
    fs::write(dir.join("fixture.safetensors"), &bytes).unwrap();
    assert_eq!(
        Command::new(&legacy)
            .current_dir(&dir)
            .status()
            .unwrap()
            .code(),
        Some(67),
        "legacy F32 entry must reject BF16"
    );
    // An unselected BF16 region spans scratch. Selection order differs from file order.
    let header = r#"{"b":{"dtype":"F32","shape":[1],"data_offsets":[4104,4108]},"empty":{"dtype":"BF16","shape":[0],"data_offsets":[4108,4108]},"a":{"dtype":"BF16","shape":[1,2],"data_offsets":[4100,4104]},"skip":{"dtype":"BF16","shape":[2050],"data_offsets":[0,4100]}}"#;
    let mut payload = vec![0; 4100];
    payload.extend_from_slice(PAYLOAD);
    fs::write(dir.join("fixture.safetensors"), file(header, &payload)).unwrap();
    assert_eq!(
        Command::new(&binary)
            .current_dir(&dir)
            .status()
            .unwrap()
            .code(),
        Some(42)
    );
    // Unsupported dtype is rejected even when the tensor was not selected.
    fs::write(
        dir.join("fixture.safetensors"),
        file(
            &header.replace(
                "\"skip\":{\"dtype\":\"BF16\"",
                "\"skip\":{\"dtype\":\"U16\"",
            ),
            &payload,
        ),
    )
    .unwrap();
    assert_eq!(
        Command::new(&binary)
            .current_dir(&dir)
            .status()
            .unwrap()
            .code(),
        Some(69)
    );
    fs::remove_dir_all(dir).unwrap();
    cleanup_fixture_binary(&binary);
    cleanup_fixture_binary(&legacy);
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn std_safetensors_bf16_short_reads_and_eio_release_resources() {
    let root = repo_root().join("tests/testcases/std-safetensors-bf16-trace");
    let binary = compile_fixture(&root, "bf16-trace");
    let tracer = repo_root().join("tests/testcases/std-safetensors-batch/trace.py");
    let dir = runtime_temp_dir("bf16-trace");
    let bytes = file(MIXED, PAYLOAD);
    let mut baseline = None;
    for (input, limit, fail_after, expected) in [
        (bytes.clone(), 1, -1, 42),
        (bytes.clone(), 3, -1, 42),
        (bytes.clone(), 3, 6, 63),
        (bytes.clone(), 1, 8, 63),
        (bytes[..bytes.len() - 1].to_vec(), 1, -1, 61),
        (
            {
                let mut b = bytes.clone();
                b.push(0);
                b
            },
            1,
            -1,
            62,
        ),
    ] {
        fs::write(dir.join("fixture.safetensors"), input).unwrap();
        let output = Command::new("python3")
            .arg(&tracer)
            .arg(&binary)
            .arg((8 + MIXED.len()).to_string())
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
        println!("BF16 batch trace: {record}");
        let sizes = record
            .lines()
            .nth(1)
            .expect("live allocation histogram")
            .to_string();
        if let Some(ref baseline) = baseline {
            assert_eq!(
                &sizes, baseline,
                "new resources remain after payload failure"
            );
        } else {
            baseline = Some(sizes);
        }
    }
    fs::remove_dir_all(dir).unwrap();
    cleanup_fixture_binary(&binary);
}
