use neco_rs::compile_path_to_elf;
use std::{fs, path::PathBuf, process::Command};

const SOURCE: &str = r#"
#use std_core::ptx::PTX;
#use std_core::ptx::DeviceView;
#use std_core::io::IO;
#fn scores : (a : DeviceView i32) -> (n : i32) -> DeviceView i32 #with PTX { a }
#fn softmax : (a : DeviceView i32) -> (n : i32) -> DeviceView i32 #with PTX { a }
#fn context : (a : DeviceView i32) -> (n : i32) -> DeviceView i32 #with PTX { a }
#compile_ptx scores #to scores_ptx;
#compile_ptx softmax #to softmax_ptx;
#compile_ptx context #to context_ptx;
#entrypoint main;
#fn main : () #with IO {
 #let (_,buffer) <- IO::arrayvlptx_new i32 1i32;
 #let ((buffer,n),status) <- IO::cu_launch_loaded_sequence3 scores softmax context
    11i64 22i64 33i64 (buffer,37i32) 4i32 5i32 6i32 128i32 1i32 1i32;
 #let _ <- IO::device_free buffer;
 #let _ <- IO::sys_exit status; ()
}
"#;

const DRIVER: &str = r#"
#include <stdint.h>
#include <stdlib.h>
#include <unistd.h>
static unsigned phase;
int cuMemAlloc_v2(uint64_t *out, size_t bytes) {
    if(bytes != 4) _exit(91);
    *out = 0x1234; return 0;
}
int cuLaunchKernel(void *fn, unsigned gx, unsigned gy, unsigned gz,
                   unsigned bx, unsigned by, unsigned bz, unsigned shared,
                   void *stream, void **params, void **extra) {
    if (phase >= (unsigned)atoi(getenv("PHASES")) || (uintptr_t)fn != 11 * (phase + 1) ||
        gx != phase + 4 || gy != 1 || gz != 1 || bx != 128 || by != 1 ||
        bz != 1 || shared || stream || extra || *(uint64_t *)params[0] != 0x1234 ||
        *(int *)params[1] != 37) _exit(92);
    const char event = 'A' + phase++;
    write(1, &event, 1);
    return phase == (unsigned)atoi(getenv("FAIL_AT")) ? 17 : 0;
}
int cuCtxSynchronize(void) { write(1, "S", 1); return 0; }
int cuMemFree_v2(uint64_t ptr) {
    if(ptr != 0x1234) _exit(93);
    write(1, "F", 1); return 0;
}
"#;

#[test]
fn cuda_loaded_sequence_keeps_owners_until_one_final_wait() {
    let temp = std::env::temp_dir().join(format!("felis-loaded-sequence-{}", std::process::id()));
    let package = temp.join("package");
    fs::create_dir_all(&package).unwrap();
    let std = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../std");
    std::os::unix::fs::symlink(std, temp.join("std")).unwrap();
    fs::write(temp.join("driver.c"), DRIVER).unwrap();
    let output = Command::new("cc")
        .current_dir(&temp)
        .args([
            "-shared",
            "-fPIC",
            "-Wl,-soname,libsequencecuda.so",
            "driver.c",
            "-o",
            "libsequencecuda.so",
        ])
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"loaded-sequence","felis-bin-entrypoints":["main.fe"],"native-link-mode":"libc-start","native-libraries":["cuda"],"native-library-sonames":{"cuda":"libsequencecuda.so"}}"#,
    )
    .unwrap();
    let main = package.join("main.fe");
    let elf = temp.join("sequence");
    let source_for = |count: u8| {
        let kernels = ["scores", "softmax", "context"]
            .into_iter()
            .cycle()
            .take(usize::from(count))
            .collect::<Vec<_>>()
            .join(" ");
        let handles = (1..=count)
            .map(|i| format!("{}i64", 11 * i))
            .collect::<Vec<_>>()
            .join(" ");
        let grid = (4..4 + count)
            .map(|i| format!("{i}i32"))
            .collect::<Vec<_>>()
            .join(" ");
        SOURCE
            .replace(
                "cu_launch_loaded_sequence3 scores softmax context",
                &format!("cu_launch_loaded_sequence{count} {kernels}"),
            )
            .replace("11i64 22i64 33i64", &handles)
            .replace("4i32 5i32 6i32", &grid)
    };
    for count in [3, 7, 9, 10, 17] {
        let source = source_for(count);
        fs::write(&main, source).unwrap();
        compile_path_to_elf(&package, &elf).unwrap();
        for fail in 0..=count {
            let run = Command::new(&elf)
                .env("LD_LIBRARY_PATH", &temp)
                .env("PHASES", count.to_string())
                .env("FAIL_AT", fail.to_string())
                .output()
                .unwrap();
            let stopped = if fail == 0 { count } else { fail };
            let trace = (b'A'..b'A' + stopped).chain(*b"SF").collect::<Vec<_>>();
            assert_eq!(
                run.status.code(),
                Some(if fail == 0 { 0 } else { 17 }),
                "{run:?}"
            );
            assert_eq!(run.stdout, trace);
        }
    }

    for count in [9, 17] {
        for wait in [false, true] {
            let source = source_for(count)
                .replace(
                    &format!("cu_launch_loaded_sequence{count}"),
                    &format!("cu_launch_loaded_sequence{count}_wait"),
                )
                .replace("128i32 1i32 1i32;", &format!("128i32 1i32 1i32 {wait};"));
            fs::write(&main, source).unwrap();
            compile_path_to_elf(&package, &elf).unwrap();
            for fail in 0..=count {
                let run = Command::new(&elf)
                    .env("LD_LIBRARY_PATH", &temp)
                    .env("PHASES", count.to_string())
                    .env("FAIL_AT", fail.to_string())
                    .output()
                    .unwrap();
                let stopped = if fail == 0 { count } else { fail };
                let mut trace: Vec<u8> = (b'A'..b'A' + stopped).collect();
                if fail != 0 || wait {
                    trace.push(b'S');
                }
                trace.push(b'F');
                assert_eq!(run.status.code(), Some(if fail == 0 { 0 } else { 17 }), "{run:?}");
                assert_eq!(run.stdout, trace);
            }
        }
    }

    fs::write(&main, source_for(9).replace("12i32 128i32", "128i32")).unwrap();
    let error = compile_path_to_elf(&package, &elf).unwrap_err().to_string();
    assert!(error.contains("launch dimensions"), "{error}");

    for (from, to, expected) in [
        (
            "#fn softmax : (a : DeviceView i32) -> (n : i32)",
            "#fn softmax : (a : DeviceView i32) -> (n : u32)",
            "same parameter types",
        ),
        (
            "IO::sys_exit status;",
            "IO::device_free buffer; #let _ <- IO::sys_exit status;",
            "reused",
        ),
    ] {
        fs::write(&main, SOURCE.replace(from, to)).unwrap();
        let error = compile_path_to_elf(&package, &elf).unwrap_err().to_string();
        assert!(error.contains(expected), "{error}");
    }
    fs::remove_dir_all(temp).unwrap();
}
