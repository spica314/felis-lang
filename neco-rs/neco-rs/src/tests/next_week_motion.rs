use std::fs;
use std::path::PathBuf;
use std::process::Command;
use std::time::{SystemTime, UNIX_EPOCH};

use neco_rs_parser::{ParsedRoot, parse_root};

use crate::codegen::EntryAbi;
use crate::compiler_pipeline::lower_package_to_ssa;
use crate::native_linker::emit_linux_x86_64_libc_start_executable;

fn project() -> crate::lowering::source_ssa::SourceModule {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../projects/ray-tracing-the-next-week-using-ptx");
    let ParsedRoot::Workspace(mut workspace) = parse_root(root).expect("parse Next Week") else {
        panic!("expected workspace");
    };
    assert_eq!(workspace.packages.len(), 1);
    lower_package_to_ssa(&workspace.packages.remove(0)).expect("lower Next Week")
}

#[test]
fn next_week_project_generates_render_and_motion_probe_ptx() {
    let program = project();
    assert_eq!(program.kernels.len(), 9);
    for name in [
        "render_kernel",
        "motion_probe_kernel",
        "bvh_probe_kernel",
        "texture_probe_kernel",
        "image_probe_kernel",
        "perlin_probe_kernel",
        "quad_probe_kernel",
        "instance_probe_kernel",
        "medium_probe_kernel",
    ] {
        let artifact = program
            .kernels
            .iter()
            .find(|artifact| artifact.function_name() == name)
            .expect("missing PTX artifact");
        let ptx = String::from_utf8_lossy(&artifact.bytes);
        assert!(ptx.contains(&format!(".entry {name}")));
    }
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
fn next_week_medium_on_cuda() {
    let program = project();
    let artifact = program
        .kernels
        .iter()
        .find(|artifact| artifact.function_name() == "medium_probe_kernel")
        .unwrap();
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let path = std::env::temp_dir().join(format!("next-week-medium-{stamp}.ptx"));
    fs::write(&path, &artifact.bytes).unwrap();
    let script =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/next_week_medium_check.py");
    let output = Command::new("python3")
        .arg(&script)
        .arg(&path)
        .output()
        .unwrap();
    fs::remove_file(path).unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
fn next_week_perlin_on_cuda() {
    let program = project();
    let artifact = program
        .kernels
        .iter()
        .find(|artifact| artifact.function_name() == "perlin_probe_kernel")
        .unwrap();
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let base = std::env::temp_dir().join(format!("next-week-perlin-{stamp}"));
    let ptx_path = base.with_extension("ptx");
    let input_path = base.with_extension("input");
    fs::write(&ptx_path, &artifact.bytes).unwrap();
    let mut data = vec![0.0_f32; 126_970 + 1536];
    for i in 0..256 {
        data[126_970 + 3 * i] = 1.0;
        for axis in 0..3 {
            data[126_970 + 768 + axis * 256 + i] = i as f32;
        }
    }
    fs::write(
        &input_path,
        data.iter()
            .flat_map(|value| value.to_le_bytes())
            .collect::<Vec<_>>(),
    )
    .unwrap();
    let script = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/ptx_driver_check.py");
    let run = || {
        Command::new("python3")
            .args([
                script.to_str().unwrap(),
                ptx_path.to_str().unwrap(),
                &format!("@{}", input_path.display()),
                "-",
                "1",
                "perlin_probe_kernel",
            ])
            .output()
            .unwrap()
    };
    let first = run();
    let second = run();
    fs::remove_file(ptx_path).unwrap();
    fs::remove_file(input_path).unwrap();
    assert!(
        first.status.success(),
        "{}",
        String::from_utf8_lossy(&first.stderr)
    );
    assert!(
        second.status.success(),
        "{}",
        String::from_utf8_lossy(&second.stderr)
    );
    assert_eq!(first.stdout, second.stdout);
    let hex = std::str::from_utf8(&first.stdout).unwrap().trim();
    let output = (0..7)
        .map(|i| {
            let start = i * 8;
            let bytes: [u8; 4] = std::array::from_fn(|j| {
                u8::from_str_radix(&hex[start + 2 * j..start + 2 * j + 2], 16).unwrap()
            });
            f32::from_le_bytes(bytes)
        })
        .collect::<Vec<_>>();
    assert_eq!(&output[..2], &[0.0, 0.0]);
    // Unit x gradients make noise at (x,y,z) equal x - smoothstep(x).
    assert!((output[2] - 0.09375).abs() < 0.00001, "{output:?}");
    assert!((output[3] - output[2]).abs() < 0.001, "{output:?}");
    assert!((output[4] - 0.09375).abs() < 0.00001, "{output:?}");
    // marble samples turbulence at 4*p, which is an integer lattice point here.
    let marble = 0.5 * (1.0 + (-3.0_f32).sin());
    assert!((output[5] - marble).abs() < 0.0001, "{output:?}");
    assert!((output[6] + 0.09375).abs() < 0.00001, "{output:?}");
}

#[test]
fn next_week_ppm_loader_validates_host_input() {
    let program = project();
    let image = super::codegen_cli::source_image(&program, EntryAbi::LibcMain);
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let dir = std::env::temp_dir().join(format!("next-week-ppm-{stamp}"));
    let assets = dir.join("projects/ray-tracing-the-next-week-using-ptx/assets");
    fs::create_dir_all(&assets).unwrap();
    let executable = dir.join("render");
    fs::write(
        &executable,
        emit_linux_x86_64_libc_start_executable(&image, &["libcuda.so.1".into()]).unwrap(),
    )
    .unwrap();
    crate::cli::set_output_executable(&executable).unwrap();
    let ppm = assets.join("earth.ppm");
    let run = || {
        Command::new(&executable)
            .arg("earth")
            .current_dir(&dir)
            .output()
            .unwrap()
    };
    let missing = run();
    assert!(String::from_utf8_lossy(&missing.stderr).contains("Earth P6 asset missing or invalid"));
    fs::write(&ppm, b"P6\n0 2\n255\n012345678901").unwrap();
    let bad_size = run();
    assert!(
        String::from_utf8_lossy(&bad_size.stderr).contains("Earth P6 asset missing or invalid")
    );
    fs::write(&ppm, b"P6\n2 2\n255\n012345678901X").unwrap();
    let trailing = run();
    assert!(
        String::from_utf8_lossy(&trailing.stderr).contains("Earth P6 asset missing or invalid")
    );
    fs::write(&ppm, b"P6\n2 2\n255\n01234567890").unwrap();
    let short = run();
    assert!(String::from_utf8_lossy(&short.stderr).contains("Earth P6 asset missing or invalid"));
    fs::write(&ppm, b"P6\n2049 1\n255\n").unwrap();
    let too_wide = run();
    assert!(
        String::from_utf8_lossy(&too_wide.stderr).contains("Earth P6 asset missing or invalid")
    );
    fs::write(&ppm, b"P6\r\n# comment\r\n2 2\r\n255\r\n012345678901").unwrap();
    let valid = run();
    assert!(!String::from_utf8_lossy(&valid.stderr).contains("Earth P6 asset missing or invalid"));
    fs::remove_dir_all(dir).unwrap();
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
fn next_week_constant_and_checker_on_cuda() {
    let program = project();
    let artifact = program
        .kernels
        .iter()
        .find(|artifact| artifact.function_name() == "texture_probe_kernel")
        .unwrap();
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let path = std::env::temp_dir().join(format!("next-week-texture-{stamp}.ptx"));
    fs::write(&path, &artifact.bytes).unwrap();
    let expected = [400.0_f32, 200.0, 900.0, 200.0, 900.0]
        .iter()
        .flat_map(|value| value.to_le_bytes())
        .map(|byte| format!("{byte:02x}"))
        .collect::<String>();
    let script = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/ptx_driver_check.py");
    let output = Command::new("python3")
        .args([
            script.to_str().unwrap(),
            path.to_str().unwrap(),
            &"00".repeat(20),
            &expected,
            "1",
            "texture_probe_kernel",
        ])
        .output()
        .unwrap();
    fs::remove_file(path).unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
fn next_week_image_uv_on_cuda() {
    let program = project();
    let artifact = program
        .kernels
        .iter()
        .find(|artifact| artifact.function_name() == "image_probe_kernel")
        .unwrap();
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let base = std::env::temp_dir().join(format!("next-week-image-{stamp}"));
    let ptx_path = base.with_extension("ptx");
    let input_path = base.with_extension("input");
    let expected_path = base.with_extension("expected");
    fs::write(&ptx_path, &artifact.bytes).unwrap();
    let mut data = vec![0.0_f32; 126_982];
    data[126_968] = 2.0;
    data[126_969] = 2.0;
    data[126_970..126_982].copy_from_slice(&[
        255.0, 0.0, 0.0, 0.0, 255.0, 0.0, 0.0, 0.0, 255.0, 255.0, 255.0, 255.0,
    ]);
    let mut expected = data.clone();
    expected[..10].copy_from_slice(&[0.5, 0.5, 0.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0]);
    let bytes = |values: &[f32]| {
        values
            .iter()
            .flat_map(|value| value.to_le_bytes())
            .collect::<Vec<_>>()
    };
    fs::write(&input_path, bytes(&data)).unwrap();
    fs::write(&expected_path, bytes(&expected)).unwrap();
    let script = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/ptx_driver_check.py");
    let output = Command::new("python3")
        .args([
            script.to_str().unwrap(),
            ptx_path.to_str().unwrap(),
            &format!("@{}", input_path.display()),
            &format!("@{}", expected_path.display()),
            "1",
            "image_probe_kernel",
        ])
        .output()
        .unwrap();
    fs::remove_file(ptx_path).unwrap();
    fs::remove_file(input_path).unwrap();
    fs::remove_file(expected_path).unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
fn next_week_motion_probe_on_cuda() {
    let program = project();
    let artifact = program
        .kernels
        .iter()
        .find(|artifact| artifact.function_name() == "motion_probe_kernel")
        .unwrap();
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let path = std::env::temp_dir().join(format!("next-week-motion-{stamp}.ptx"));
    fs::write(&path, &artifact.bytes).unwrap();
    let expected = [1500_i32, 1500, 1500, 0, 1500, 1000]
        .iter()
        .flat_map(|value| value.to_le_bytes())
        .map(|byte| format!("{byte:02x}"))
        .collect::<String>();
    let initial = "00".repeat(24);
    let script = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/ptx_driver_check.py");
    let output = Command::new("python3")
        .args([
            script.to_str().unwrap(),
            path.to_str().unwrap(),
            &initial,
            &expected,
            "1",
            "motion_probe_kernel",
        ])
        .output()
        .unwrap();
    fs::remove_file(path).unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
fn next_week_fixed_seed_image_on_cuda() {
    let program = project();
    let image = super::codegen_cli::source_image(&program, EntryAbi::LibcMain);
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let dir = std::env::temp_dir().join(format!("next-week-image-{stamp}"));
    fs::create_dir_all(&dir).unwrap();
    let executable = dir.join("render");
    fs::write(
        &executable,
        emit_linux_x86_64_libc_start_executable(&image, &["libcuda.so.1".into()]).unwrap(),
    )
    .unwrap();
    crate::cli::set_output_executable(&executable).unwrap();
    let first = Command::new(&executable).output().unwrap();
    assert!(
        first.status.success(),
        "{}",
        String::from_utf8_lossy(&first.stderr)
    );
    let second = Command::new(&executable).output().unwrap();
    assert!(
        second.status.success(),
        "{}",
        String::from_utf8_lossy(&second.stderr)
    );
    assert!(first.stdout.starts_with(b"P3\n256 144\n255\n"));
    assert_eq!(
        first.stdout, second.stdout,
        "fixed seeds must reproduce image bytes"
    );
    let image = String::from_utf8(first.stdout).unwrap();
    let values = image
        .split_whitespace()
        .skip(4)
        .map(|value| value.parse::<i32>().unwrap())
        .collect::<Vec<_>>();
    assert_eq!(values.len(), 256 * 144 * 3);
    let colorful_pixels = values
        .as_chunks::<3>()
        .0
        .iter()
        .filter(|rgb| rgb.iter().max().unwrap() - rgb.iter().min().unwrap() > 40)
        .count();
    assert!(colorful_pixels > 5000, "scene colors are too uniform");
    fs::remove_dir_all(dir).unwrap();
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
fn next_week_bvh_matches_linear_on_cuda() {
    let program = project();
    let artifact = program
        .kernels
        .iter()
        .find(|artifact| artifact.function_name() == "bvh_probe_kernel")
        .unwrap();
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let path = std::env::temp_dir().join(format!("next-week-bvh-{stamp}.ptx"));
    fs::write(&path, &artifact.bytes).unwrap();
    let script =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/next_week_bvh_check.py");
    let output = Command::new("python3")
        .arg(&script)
        .arg(&path)
        .output()
        .unwrap();
    fs::remove_file(path).unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
fn next_week_quad_on_cuda() {
    let program = project();
    let artifact = program
        .kernels
        .iter()
        .find(|artifact| artifact.function_name() == "quad_probe_kernel")
        .unwrap();
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let ptx_path = std::env::temp_dir().join(format!("next-week-quad-{stamp}.ptx"));
    fs::write(&ptx_path, &artifact.bytes).unwrap();
    let script = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/ptx_driver_check.py");
    let result = Command::new("python3")
        .args([
            script.to_str().unwrap(),
            ptx_path.to_str().unwrap(),
            "0000000000000000000000000000000000000000000000000000000000000000",
            "-",
            "1",
            "quad_probe_kernel",
        ])
        .output()
        .unwrap();
    fs::remove_file(ptx_path).unwrap();
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let hex = std::str::from_utf8(&result.stdout).unwrap().trim();
    let values = (0..8)
        .map(|i| {
            let start = i * 8;
            let bytes: [u8; 4] = std::array::from_fn(|j| {
                u8::from_str_radix(&hex[start + j * 2..start + j * 2 + 2], 16).unwrap()
            });
            f32::from_le_bytes(bytes)
        })
        .collect::<Vec<_>>();
    assert_eq!(values, [2.0, 0.5, 0.5, 1.0, 0.0, 1.0, 0.0, 4.0]);
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
fn next_week_instances_on_cuda() {
    let program = project();
    let artifact = program
        .kernels
        .iter()
        .find(|artifact| artifact.function_name() == "instance_probe_kernel")
        .unwrap();
    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_nanos();
    let path = std::env::temp_dir().join(format!("next-week-instance-{stamp}.ptx"));
    fs::write(&path, &artifact.bytes).unwrap();
    let script =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/next_week_instance_check.py");
    let output = Command::new("python3")
        .arg(&script)
        .arg(&path)
        .output()
        .unwrap();
    fs::remove_file(path).unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}
