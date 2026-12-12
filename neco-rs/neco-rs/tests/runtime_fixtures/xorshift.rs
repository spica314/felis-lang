#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{
    fs,
    io::Write,
    os::unix::fs::symlink,
    process::{Command, Stdio},
};

// Marsaglia, Xorshift RNGs (2003), sections 3, 3.1 and 4:
// 32:13/17/5, 64:13/7/17, 96:13/19/3, 128:11/8/19.
// Each row stores old states (32, lo/hi, x/y/z, x/y/z/w), followed
// by all next-state words. The output is the final word for 96/128.
// This oracle uses unsigned integers, including a single u64 for xor64;
// it does not use the Felis functions or their two-word helpers.
fn next(s: [u32; 10]) -> [u32; 10] {
    let mut a = s[0];
    a ^= a << 13;
    a ^= a >> 17;
    a ^= a << 5;
    let mut b = u64::from(s[1]) | (u64::from(s[2]) << 32);
    b ^= b << 13;
    b ^= b >> 7;
    b ^= b << 17;
    let t = s[3] ^ (s[3] << 13);
    let c = (s[5] ^ (s[5] >> 3)) ^ (t ^ (t >> 19));
    let t = s[6] ^ (s[6] << 11);
    let d = (s[9] ^ (s[9] >> 19)) ^ (t ^ (t >> 8));
    [
        a,
        b as u32,
        (b >> 32) as u32,
        s[4],
        s[5],
        c,
        s[7],
        s[8],
        s[9],
        d,
    ]
}
fn vectors() -> Vec<[u32; 20]> {
    let mut seeds = vec![
        [0; 10],
        [1; 10],
        [0x80000000; 10],
        [u32::MAX; 10],
        [
            0x12345678, 0x89abcdef, 0x76543210, 0xffffffff, 42, 0xdeadbeef, 1, 0x80000000, 777,
            0xffffffff,
        ],
    ];
    // Nonzero bits in each individual word, including lo->hi and hi->lo.
    for word in 0..4 {
        let mut s = [0; 10];
        s[0] = 1;
        if word < 2 {
            s[1 + word] = 0x80000001;
        }
        if word < 3 {
            s[3 + word] = 0x80000001;
        }
        s[6 + word] = 0x80000001;
        seeds.push(s);
    }
    seeds.extend([[42; 10], [0xdeadbeef; 10], [0x01010101; 10]]);
    assert_eq!(seeds.len(), 12);
    seeds
        .into_iter()
        .flat_map(|mut s| {
            (0..4).map(move |_| {
                let n = next(s);
                let mut row = [0; 20];
                row[..10].copy_from_slice(&s);
                row[10..].copy_from_slice(&n);
                s = n;
                row
            })
        })
        .collect()
}
fn check(gpu: bool, mode: &str, execute: bool) {
    let temp = runtime_temp_dir("std-xorshift");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir_all(package.join("src")).unwrap();
    let fixture = repo_root().join("tests/testcases").join(if gpu {
        "std-xorshift-cuda"
    } else {
        "std-xorshift"
    });
    let libs = if gpu {
        ",\"native-libraries\":[\"cuda\"]"
    } else {
        ""
    };
    fs::write(package.join("neco-package.json"),format!("{{\"name\":\"std-xorshift-test\",\"felis-bin-entrypoints\":[\"src/main.fe\"],\"native-link-mode\":\"{mode}\"{libs}}}")).unwrap();
    fs::copy(fixture.join("src/main.fe"), package.join("src/main.fe")).unwrap();
    let binary = compile_fixture(&package, "main");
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
    if gpu {
        let ptx = fs::read_to_string(package.join(".neco/kernel.ptx")).unwrap();
        for op in ["xor.b32", "shl.b32", "shr.u32"] {
            assert!(ptx.contains(op), "{op}");
        }
    }
    if execute {
        let input: Vec<_> = vectors()
            .into_iter()
            .flatten()
            .flat_map(u32::to_be_bytes)
            .collect();
        assert_eq!(input.len(), 3840);
        for path in [&binary, &cli] {
            let mut child = Command::new(path)
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()
                .unwrap();
            child.stdin.take().unwrap().write_all(&input).unwrap();
            let output = child.wait_with_output().unwrap();
            assert_eq!(
                output.status.code(),
                Some(0),
                "GPU={gpu} mode={mode}: {output:?}"
            );
            assert!(output.stdout.is_empty() && output.stderr.is_empty());
        }
    }
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}
#[test]
fn std_xorshift_vectors_cpu_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        check(false, mode, true);
    }
}
#[test]
fn std_xorshift_public_ptx_generation() {
    check(true, "libc-start", false);
}
#[test]
#[ignore = "requires CUDA device and libcuda.so.1"]
fn std_xorshift_vectors_cpu_cuda_agree() {
    assert!(std::env::var_os("NECO_RS_TEST_CUDA").is_some());
    check(true, "libc-start", true);
}

#[test]
fn std_xorshift_preserves_ray_tracer_ptx() {
    // Reconstruct the former local functions in the actual project source.
    // Compare every generated kernel, including rejection sampling and scene
    // seed consumers; no hand-edited PTX or alternate sampling model is used.
    let old = "#fn xorshift32 : (state : i32) -> i32 #with PTX {\n    #let x1 : i32 = i32_xor state (i32_shl state 13i32);\n    #let x2 : i32 = i32_xor x1 (i32_shr x1 17i32);\n    i32_xor x2 (i32_shl x2 5i32)\n}\n";
    for project in [
        "ray-tracing-in-one-weekend-using-ptx",
        "ray-tracing-the-next-week-using-ptx",
    ] {
        let root = repo_root().join("projects").join(project);
        let neco_rs_parser::ParsedRoot::Workspace(workspace) =
            neco_rs_parser::parse_root(&root).unwrap()
        else {
            panic!("workspace");
        };
        let package = &workspace.packages[0];
        let file = package
            .source_files
            .iter()
            .find(|f| f.path.ends_with("src/main.fe"))
            .unwrap();
        let current = fs::read_to_string(&file.path).unwrap();
        let baseline = current.replace("#use std_core::random::ptx::xorshift32;\n", old);
        let temp = runtime_temp_dir("xorshift-ray-baseline");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        let mut kernels = Vec::new();
        for (name, source) in [("baseline", baseline), ("current", current)] {
            let dest = temp.join(name);
            fs::create_dir_all(dest.join("src")).unwrap();
            fs::copy(&package.manifest_path, dest.join("neco-package.json")).unwrap();
            fs::write(dest.join("src/main.fe"), source).unwrap();
            let binary = compile_fixture(&dest, "main");
            let mut artifacts: Vec<_> = fs::read_dir(dest.join(".neco"))
                .unwrap()
                .map(|e| e.unwrap().path())
                .filter(|p| p.extension().is_some_and(|e| e == "ptx"))
                .map(|p| (p.file_name().unwrap().to_owned(), fs::read(&p).unwrap()))
                .collect();
            artifacts.sort();
            assert!(!artifacts.is_empty());
            kernels.push(artifacts);
            cleanup_fixture_binary(&binary);
        }
        assert_eq!(kernels[0], kernels[1], "{project}: PTX changed");
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn std_xorshift_checks_effects_and_state_types() {
    let temp = runtime_temp_dir("xorshift-invalid");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        "{\"name\":\"xorshift-invalid\",\"felis-bin-entrypoints\":[\"src/main.fe\"]}",
    )
    .unwrap();
    for (expr, expected) in [
        (
            "std_core::random::ptx::xorshift32 1i32",
            "PTX helper cannot be called on host",
        ),
        (
            "std_core::random::xorshift64 (Xorshift96State { x = 1i32, y = 2i32, z = 3i32 })",
            "expected Xorshift64State",
        ),
    ] {
        fs::write(package.join("src/main.fe"),format!("#use std_core::random::Xorshift96State;\n#use std_core::io::IO;\n#entrypoint main;\n#fn main : () #with IO {{ #let value = {expr}; () }}")).unwrap();
        let error = compile_fixture_error(&package, "main");
        assert!(error.contains(expected), "{error}");
    }
    fs::write(package.join("src/main.fe"),"#use std_core::random::xorshift32;\n#use std_core::io::IO;\n#fn pure : (state : i32) -> i32 { xorshift32 state }\n#entrypoint main;\n#fn main : () #with IO { #let state = pure 1i32; () }").unwrap();
    let binary = compile_fixture(&package, "main");
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}
