const SOURCE: &str = r#"
#use std_core::cuda::Bf16Mode;
#use std_core::cuda::Bf16Fallback;
#use std_core::cuda::Bf16LoadError;
#use std_core::cuda::Bf16Module;
#use std_core::cuda::load_bf16_module;
#use std_core::result::Result;
#use std_core::io::IO;
#use std_core::ptx::PTX;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_add;
#fn kernel : (n : i32) -> (m : i32) -> () #with PTX { () }
#compile_ptx kernel #to scalar;
#compile_ptx kernel #to candidate #with sm_80;
#entrypoint main;
#fn main : () #with IO {
 #let init <- IO::cu_init 0i32;
 #let (status,device) <- IO::cu_device_get 3i32;
 #let (status,ctx) <- IO::cu_ctx_create_v2 0i32 device;
 #let argc <- IO::argc ();
 #let mode = #if i32_eq argc 1i32 { Bf16Mode::automatic } #else { #if i32_eq argc 2i32 { Bf16Mode::tensor_core } #else { Bf16Mode::scalar } };
 #let result <- load_bf16_module scalar candidate mode;
 #let code <- #match result {
  Result::ok _ _ selection => {
   #let Bf16Module { module = module, tensor_core = tc, fallback = reason } = selection;
   #let (status,function) <- IO::cu_module_get_function module "kernel";
   #let (args,launch_status) <- IO::cu_launch_loaded kernel function (37i32,9i32) 1i32 1i32 1i32 32i32 1i32 1i32;
   #let _ <- IO::cu_module_unload module;
   #if i32_eq launch_status 0i32 {
    #match reason {
     Bf16Fallback::none => 41i32,
     Bf16Fallback::scalar_requested => 42i32,
     Bf16Fallback::query_failed stage status => i32_add 50i32 stage,
     Bf16Fallback::unsupported major minor => 60i32,
     Bf16Fallback::incompatible_ptx status => #if i32_eq status 222i32 { 61i32 } #else { #if i32_eq status 218i32 { 62i32 } #else { 63i32 } },
    }
   } #else { 84i32 }
  },
  Result::err _ _ error => #match error {
   Bf16LoadError::invalid_artifact tc => 83i32,
   Bf16LoadError::query_failed stage status => i32_add 70i32 stage,
   Bf16LoadError::unsupported major minor => 80i32,
   Bf16LoadError::load_failed tc status => #if tc { 81i32 } #else { 82i32 },
  },
 };
 #let _ <- IO::cu_ctx_destroy_v2 ctx;
 #let _ <- IO::sys_exit code; ()
}
"#;

use neco_rs::{compile_path_to_elf, run_cli};
use std::{fs, path::PathBuf, process::Command};
fn root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..")
}
#[test]
fn cuda_capability_selection_api_cli_and_mock_driver() {
    let temp = std::env::temp_dir().join(format!(
        "felis-capability-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    fs::create_dir_all(&temp).unwrap();
    std::os::unix::fs::symlink(root().join("std"), temp.join("std")).unwrap();
    fs::write(temp.join("driver.c"),r#"
#include <stdlib.h>
#include <stdint.h>
#include <string.h>
#include <unistd.h>
static int contexts, modules;
static int scenario(void) { return atoi(getenv("CASE")); }
int cuInit(unsigned flags) { return flags ? 1 : 0; }
int cuDeviceGet(int *out,int ordinal) { *out=ordinal; return ordinal==3 ? 0 : 99; }
int cuCtxCreate_v2(void **out,unsigned flags,int dev) { if(flags || dev!=3) return 98; contexts++; *out=(void*)0x1234; return 0; }
int cuCtxGetDevice(int *out) { *out=3; write(1,"C",1); return scenario()==1 ? 9 : 0; }
int cuDeviceGetAttribute(int *out,int attr,int dev) {
 if(dev!=3 || (attr!=75 && attr!=76)) _exit(91);
 write(1,attr==75 ? "M" : "m",1); *out=attr==75 ? 8 : 0;
 if(attr==75 && scenario()==2) { *out=999; return 17; }
 if(attr==76 && scenario()==3) { *out=999; return 18; }
 if(attr==75 && scenario()==4) *out=7;
 if(attr==76 && scenario()==5) *out=-1;
 if(attr==75 && scenario()==6) *out=9;
 if(attr==76 && scenario()==7) *out=10;
 return 0;
}
int cuModuleLoadData(void **out,const char *data) {
 int tc=strstr(data,".target sm_80\n")!=0;
 if(!tc && !strstr(data,".target sm_52\n")) _exit(92);
 write(1,tc ? "T" : "S",1); *out=(void*)0xdead;
 if(tc && scenario()==8) return 222;
 if(tc && scenario()==9) return 218;
 if(tc && scenario()==10) return 209;
 if(tc && scenario()==11) return 2;
 if(!tc && scenario()==12) return 222;
 if(!tc && scenario()==13) return 2;
 *out=(void*)(intptr_t)(tc ? 0x8080 : 0x5252); modules++; return 0;
}
int cuModuleGetFunction(void **out,void *module,const char *name) {
 if((module!=(void*)0x8080 && module!=(void*)0x5252) || strcmp(name,"kernel")) _exit(93);
 *out=module; return 0;
}
int cuLaunchKernel(void *fn,unsigned gx,unsigned gy,unsigned gz,unsigned bx,unsigned by,unsigned bz,unsigned shared,void *stream,void **params,void **extra) {
 if((fn!=(void*)0x8080 && fn!=(void*)0x5252) || gx!=1 || gy!=1 || gz!=1 || bx!=32 || by!=1 || bz!=1 || shared || stream || extra || *(int*)params[0]!=37 || *(int*)params[1]!=9) _exit(94);
 write(1,"L",1); return scenario()==14 ? 719 : 0;
}
int cuCtxSynchronize(void) { return 0; }
int cuModuleUnload(void *module) { if(module!=(void*)0x8080 && module!=(void*)0x5252) _exit(95); modules--; write(1,"U",1); return 0; }
int cuCtxDestroy_v2(void *ctx) { if(ctx!=(void*)0x1234) _exit(96); if(contexts!=1 || modules) _exit(97); contexts--; write(1,"D",1); return 0; }
__attribute__((destructor)) static void finish(void) { if(contexts || modules) _exit(97); }
"#).unwrap();
    let output = Command::new("cc")
        .args(["-shared", "-fPIC", "-Wl,-soname,libcapabilitycuda.so"])
        .arg(temp.join("driver.c"))
        .arg("-o")
        .arg(temp.join("libcapabilitycuda.so"))
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    let source = SOURCE;
    let package = temp.join("package");
    fs::create_dir(&package).unwrap();
    fs::write(package.join("neco-package.json"),r#"{"name":"capability","felis-bin-entrypoints":["main.fe"],"native-link-mode":"libc-start","native-libraries":["cuda"],"native-library-sonames":{"cuda":"libcapabilitycuda.so"}}"#).unwrap();
    fs::write(package.join("main.fe"), source).unwrap();
    let api = temp.join("api");
    let cli = temp.join("cli");
    compile_path_to_elf(&package, &api).unwrap();
    assert_eq!(
        run_cli(
            [
                "neco-rs",
                "build",
                package.to_str().unwrap(),
                "--output",
                cli.to_str().unwrap()
            ]
            .map(str::to_owned)
        )
        .unwrap(),
        0
    );
    assert_eq!(fs::read(&api).unwrap(), fs::read(&cli).unwrap());
    for binary in [&api, &cli] {
        for (case, auto, forced, ta, tf) in [
            (0, 41, 41, "CMmTLUD", "CMmTLUD"),
            (1, 50, 70, "CSLUD", "CD"),
            (2, 51, 71, "CMSLUD", "CMD"),
            (3, 52, 72, "CMmSLUD", "CMmD"),
            (4, 60, 80, "CMmSLUD", "CMmD"),
            (5, 60, 80, "CMmSLUD", "CMmD"),
            (6, 41, 41, "CMmTLUD", "CMmTLUD"),
            (7, 60, 80, "CMmSLUD", "CMmD"),
            (8, 61, 81, "CMmTSLUD", "CMmTD"),
            (9, 62, 81, "CMmTSLUD", "CMmTD"),
            (10, 63, 81, "CMmTSLUD", "CMmTD"),
            (11, 81, 81, "CMmTD", "CMmTD"),
            (12, 41, 41, "CMmTLUD", "CMmTLUD"),
            (13, 41, 41, "CMmTLUD", "CMmTLUD"),
            (14, 84, 84, "CMmTLUD", "CMmTLUD"),
        ] {
            for repeat in 0..2 {
                for (args, exit, trace) in [
                    (0, auto, ta),
                    (1, forced, tf),
                    (
                        2,
                        if case == 12 || case == 13 {
                            82
                        } else if case == 14 {
                            84
                        } else {
                            42
                        },
                        if case == 12 || case == 13 {
                            "SD"
                        } else {
                            "SLUD"
                        },
                    ),
                ] {
                    let output = Command::new(binary)
                        .args(vec!["force"; args])
                        .env("CASE", case.to_string())
                        .env("LD_LIBRARY_PATH", &temp)
                        .output()
                        .unwrap();
                    assert_eq!(
                        output.status.code(),
                        Some(exit),
                        "case {case} args {args} repeat {repeat}: {output:?}"
                    );
                    assert_eq!(output.stdout, trace.as_bytes(), "case {case} args {args}");
                    assert!(output.stderr.is_empty());
                }
            }
        }
    }

    // Reject malformed candidate bytes before asking the driver to load them.
    for (from, to, args, trace) in [
        (
            "load_bf16_module scalar candidate mode",
            "load_bf16_module scalar \"\" mode",
            0,
            "CMmD",
        ),
        (
            "load_bf16_module scalar candidate mode",
            "load_bf16_module \"\" candidate mode",
            2,
            "D",
        ),
    ] {
        fs::write(package.join("main.fe"), source.replace(from, to)).unwrap();
        compile_path_to_elf(&package, &api).unwrap();
        let output = Command::new(&api)
            .args(vec!["mode"; args])
            .env("CASE", "0")
            .env("LD_LIBRARY_PATH", &temp)
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(83), "{output:?}");
        assert_eq!(output.stdout, trace.as_bytes());
    }
    // A misbehaving driver's writes on error must never become source values.
    fs::write(
        package.join("main.fe"),
        r#"
 #use std_core::io::IO;
 #entrypoint main; #fn main : () #with IO {
   #let (s,v) <- IO::cu_device_get_attribute 3i32 75i32;
   #let ok = bool_and (i32_eq s 17i32) (i32_eq v -1i32);
   #let _ <- IO::sys_exit (#if ok { 37i32 } #else { 1i32 }); ()
 }
 "#,
    )
    .unwrap();
    compile_path_to_elf(&package, &api).unwrap();
    let output = Command::new(&api)
        .env("CASE", "2")
        .env("LD_LIBRARY_PATH", &temp)
        .output()
        .unwrap();
    assert_eq!(output.status.code(), Some(37), "{output:?}");
    assert_eq!(output.stdout, b"M");
    for (from, to, expected) in [
        ("(37i32,9i32)", "(37u32,9i32)", "expected"),
        ("#with sm_80;", "#with sm_90;", "PTX target"),
        ("#fn main : () #with IO", "#fn main : () #with PTX", "IO"),
    ] {
        fs::write(package.join("main.fe"), source.replace(from, to)).unwrap();
        let error = compile_path_to_elf(&package, &api).unwrap_err().to_string();
        assert!(error.contains(expected), "{error}");
    }
    fs::remove_dir_all(temp).unwrap();
}

#[test]
#[ignore = "requires CUDA driver and GPU with sm_80 or newer"]
fn cuda_capability_real_context_selection_and_launch() {
    assert_eq!(std::env::var("NECO_RS_TEST_CUDA").as_deref(), Ok("1"));
    let temp = std::env::temp_dir().join(format!("felis-real-capability-{}", std::process::id()));
    fs::create_dir_all(&temp).unwrap();
    std::os::unix::fs::symlink(root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir(&package).unwrap();
    fs::write(package.join("neco-package.json"),r#"{"name":"capability","felis-bin-entrypoints":["main.fe"],"native-link-mode":"libc-start","native-libraries":["cuda"]}"#).unwrap();
    // Record the actual current device's capability in the program's checks.
    let source = SOURCE
        .replace("cu_device_get 3i32", "cu_device_get 0i32")
        .replace(
            "#let argc <- IO::argc ();",
            r#"
        #let (q,current) <- IO::cu_ctx_get_device;
        #let (s,major) <- IO::cu_device_get_attribute current 75i32;
        #let (t,minor) <- IO::cu_device_get_attribute current 76i32;
        #if i32_eq q 0i32 {} #else { #let _ <- IO::sys_exit 90i32; };
        #if i32_eq s 0i32 {} #else { #let _ <- IO::sys_exit 91i32; };
        #if i32_eq t 0i32 {} #else { #let _ <- IO::sys_exit 92i32; };
        #if std_core::primitive::i32::i32_gte major 8i32 {} #else { #let _ <- IO::sys_exit 93i32; };
        #if std_core::primitive::i32::i32_gte minor 0i32 {} #else { #let _ <- IO::sys_exit 94i32; };
        #let argc <- IO::argc ();
        "#,
        );
    fs::write(package.join("main.fe"), source).unwrap();
    let api = temp.join("api");
    let cli = temp.join("cli");
    compile_path_to_elf(&package, &api).unwrap();
    assert_eq!(
        run_cli(
            [
                "neco-rs",
                "build",
                package.to_str().unwrap(),
                "--output",
                cli.to_str().unwrap()
            ]
            .map(str::to_owned)
        )
        .unwrap(),
        0
    );
    assert_eq!(fs::read(&api).unwrap(), fs::read(&cli).unwrap());
    for binary in [&api, &cli] {
        for _ in 0..2 {
            for (args, code) in [(0, 41), (1, 41), (2, 42)] {
                let output = Command::new(binary)
                    .args(vec!["mode"; args])
                    .output()
                    .unwrap();
                assert_eq!(output.status.code(), Some(code), "{output:?}");
                assert!(output.stdout.is_empty());
                assert!(output.stderr.is_empty());
            }
        }
    }
    fs::remove_dir_all(temp).unwrap();
}

#[test]
fn cuda_loaded_launch_retains_linear_pack_contract() {
    let temp = std::env::temp_dir().join(format!("felis-loaded-owners-{}", std::process::id()));
    fs::create_dir_all(&temp).unwrap();
    std::os::unix::fs::symlink(root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("package");
    fs::create_dir(&package).unwrap();
    fs::write(package.join("neco-package.json"), r#"{"name":"loaded-owners","felis-bin-entrypoints":["main.fe"],"native-link-mode":"libc-start","native-libraries":["cuda"]}"#).unwrap();
    let source = r#"
#use std_core::ptx::PTX;
#use std_core::ptx::DeviceView;
#use std_core::io::IO;
#fn kernel : (a : DeviceView i32) -> (b : DeviceView i32) -> (DeviceView i32, DeviceView i32) #with PTX { (a,b) }
#compile_ptx kernel #to blob #with sm_80;
#entrypoint main;
#fn main : () #with IO {
 #let (_,a) <- IO::arrayvlptx_new i32 1i32;
 #let (_,b) <- IO::arrayvlptx_new i32 1i32;
 #let ((a,b),status) <- IO::cu_launch_loaded kernel 0i64 (a,b) 1i32 1i32 1i32 32i32 1i32 1i32;
 #let _ <- IO::device_free a;
 #let _ <- IO::device_free b; ()
}
"#;
    let api = temp.join("api");
    let cli = temp.join("cli");
    fs::write(package.join("main.fe"), source).unwrap();
    compile_path_to_elf(&package, &api).unwrap();
    assert_eq!(
        run_cli(
            [
                "neco-rs",
                "build",
                package.to_str().unwrap(),
                "--output",
                cli.to_str().unwrap()
            ]
            .map(str::to_owned)
        )
        .unwrap(),
        0
    );
    assert_eq!(fs::read(&api).unwrap(), fs::read(&cli).unwrap());
    for (from, to, expected) in [
        ("kernel 0i64 (a,b)", "kernel 0i64 (a,a)", "reused"),
        ("kernel 0i64 (a,b)", "kernel 0i32 (a,b)", "expected"),
        ("32i32 1i32 1i32;", "32u32 1i32 1i32;", "expected"),
        ("#let _ <- IO::device_free b;", "", "unconsumed"),
    ] {
        fs::write(package.join("main.fe"), source.replace(from, to)).unwrap();
        let error = compile_path_to_elf(&package, &api).unwrap_err().to_string();
        assert!(error.contains(expected), "{error}");
    }
    fs::remove_dir_all(temp).unwrap();
}
