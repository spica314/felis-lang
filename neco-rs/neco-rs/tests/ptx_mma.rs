use neco_rs::{compile_path_to_elf, run_cli};
use std::{
    fs,
    path::PathBuf,
    sync::atomic::{AtomicUsize, Ordering},
};
struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let p = std::env::temp_dir().join(format!(
            "felis-mma-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&p).unwrap();
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
        std::os::unix::fs::symlink(root.join("std"), p.join("std")).unwrap();
        fs::write(
            p.join("neco-package.json"),
            r#"{"name":"mma","felis-bin-entrypoints":["main.fe"]}"#,
        )
        .unwrap();
        Self(p)
    }
    fn compile(&self, body: &str, target: &str) -> Result<String, String> {
        let source = format!(
            r#"
#use std_core::ptx::PTX;
#use std_core::ptx::DeviceView;
#use std_core::ptx::device_set;
#use std_core::ptx::lane_id;
#use std_core::ptx::mma_bf16;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_add;
#fn kernel : (v : DeviceView f32) -> DeviceView f32 #with PTX {{ {body} }}
#compile_ptx kernel #to code #with {target};
#entrypoint main; #fn main : () {{ () }}
"#
        );
        self.compile_source(&source)
    }
    fn compile_source(&self, source: &str) -> Result<String, String> {
        fs::write(self.0.join("main.fe"), source).unwrap();
        for name in ["api", "cli"] {
            let _ = fs::remove_file(self.0.join(name));
        }
        if let Err(error) = compile_path_to_elf(&self.0, &self.0.join("api")) {
            let cli_error = run_cli([
                "neco-rs".into(),
                "build".into(),
                self.0.to_str().unwrap().into(),
                "--output".into(),
                self.0.join("cli").to_str().unwrap().into(),
            ])
            .unwrap_err();
            assert_eq!(error.to_string(), cli_error.to_string());
            assert!(!self.0.join("api").exists() && !self.0.join("cli").exists());
            return Err(error.to_string());
        }
        compile_path_to_elf(&self.0, &self.0.join("api")).map_err(|e| e.to_string())?;
        let ptx = fs::read_to_string(self.0.join(".neco/kernel.ptx")).unwrap();
        assert_eq!(
            run_cli([
                "neco-rs".into(),
                "build".into(),
                self.0.to_str().unwrap().into(),
                "--output".into(),
                self.0.join("cli").to_str().unwrap().into()
            ])
            .unwrap(),
            0
        );
        assert_eq!(
            fs::read(self.0.join("api")).unwrap(),
            fs::read(self.0.join("cli")).unwrap()
        );
        assert_eq!(
            ptx,
            fs::read_to_string(self.0.join(".neco/kernel.ptx")).unwrap()
        );
        Ok(ptx)
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
const BODY: &str = r#"
#let a = (1065369472u32, 1065369472u32, 1065369472u32, 1065369472u32);
#let b = (1065369472u32, 1065369472u32);
#let (d0,d1,d2,d3) <- mma_bf16 a b (0.0f32,0.0f32,0.0f32,0.0f32);
#let v <- device_set v lane_id d0;
v
"#;
#[test]
fn ptx_warp_shuffle_requires_full_warp_and_uniform_control() {
    let t = Temp::new();
    let source = r#"
#use std_core::ptx::PTX;
#use std_core::ptx::DeviceView;
#use std_core::ptx::device_set;
#use std_core::ptx::lane_id;
#use std_core::ptx::warp_shuffle_xor_f32;
#use std_core::primitive::i32::i32_eq;
#fn kernel : (v : DeviceView f32) -> DeviceView f32 #with PTX {
 #let value <- warp_shuffle_xor_f32 1.0f32 16i32;
 device_set v lane_id value
}
#compile_ptx kernel #to code #with sm_52 #block_x 128;
#entrypoint main; #fn main : () { () }
"#;
    let ptx = t.compile_source(source).unwrap();
    assert!(ptx.contains("shfl.sync.bfly.b32"));
    assert!(ptx.contains(".maxntid 128, 1, 1"));
    assert!(
        t.compile_source(&source.replace("#block_x 128", "#block_x 31"))
            .is_err()
    );
    let nonuniform = source.replace(
        "warp_shuffle_xor_f32 1.0f32 16i32",
        "#if i32_eq lane_id 0i32 { warp_shuffle_xor_f32 1.0f32 16i32 } #else { 0.0f32 }",
    );
    assert!(
        t.compile_source(&nonuniform)
            .unwrap_err()
            .contains("uniform control")
    );
}

#[test]
fn ptx_collectives_respect_warp_and_block_scope() {
    let t = Temp::new();
    let source = r#"
#use std_core::ptx::PTX;
#use std_core::ptx::DeviceView;
#use std_core::ptx::device_set;
#use std_core::ptx::warp_index;
#use std_core::ptx::lane_id;
#use std_core::ptx::warp_shuffle_xor_f32;
#use std_core::ptx::block_barrier;
#use std_core::primitive::i32::i32_eq;
#fn write : (v : DeviceView f32) -> DeviceView f32 #with PTX {
 #let value <- warp_shuffle_xor_f32 1.0f32 16i32;
 device_set v lane_id value
}
#fn kernel : (v : DeviceView f32) -> DeviceView f32 #with PTX {
 #let v <- #if i32_eq warp_index 0i32 { write v } #else { v };
 #let _ <- block_barrier ();
 v
}
#compile_ptx kernel #to code #with sm_80 #block_x 128;
#entrypoint main; #fn main : () { () }
"#;
    let ptx = t.compile_source(source).unwrap();
    assert!(ptx.contains("shfl.sync.bfly.b32"));
    assert!(ptx.contains("bar.sync 0"));
    assert!(ptx.contains("shr.u32"));
    assert!(!ptx.contains("%warpid"));

    let lane_branch = source.replace("i32_eq warp_index", "i32_eq lane_id");
    assert!(
        t.compile_source(&lane_branch)
            .unwrap_err()
            .contains("uniform control")
    );

    let conditional_barrier =
        source.replace("{ write v }", "{ #let _ <- block_barrier (); write v }");
    assert!(
        t.compile_source(&conditional_barrier)
            .unwrap_err()
            .contains("uniform control")
    );
}

#[test]
fn ptx_async_shared_copy_uses_ampere_and_a_block_uniform_wait() {
    let t = Temp::new();
    let source = r#"
#use std_core::ptx::PTX;
#use std_core::ptx::DeviceView;
#use std_core::ptx::tid_x;
#use std_core::ptx::warp_index;
#use std_core::ptx::shared_i32;
#use std_core::ptx::shared_end;
#use std_core::ptx::copy_to_shared_v4_async;
#use std_core::ptx::block_barrier_wait_async;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_mul;
#fn kernel : (v : DeviceView f32) -> DeviceView f32 #with PTX {
 #let tile <- shared_i32 512i32;
 #let at = i32_mul tid_x 4i32;
 #let (v,tile) <- copy_to_shared_v4_async v at tile at;
 #let _ <- block_barrier_wait_async ();
 #let _ <- shared_end tile;
 v
}
#compile_ptx kernel #to code #with sm_80;
#entrypoint main; #fn main : () { () }
"#;
    let ptx = t.compile_source(source).unwrap();
    let copy = ptx.find("cp.async.cg.shared.global").unwrap();
    let wait = ptx.find("cp.async.wait_all").unwrap();
    let barrier = ptx.find("bar.sync 0").unwrap();
    assert!(copy < wait && wait < barrier);
    assert!(
        t.compile_source(&source.replace("sm_80;", "sm_52;"))
            .unwrap_err()
            .contains("requires sm_80")
    );
    let cached = source.replace("copy_to_shared_v4_async", "copy_to_shared_v4_async_ca");
    let ca = t.compile_source(&cached).unwrap();
    let copy = ca
        .find("cp.async.ca.shared.global [a], [src], 16;")
        .unwrap();
    let wait = ca.find("cp.async.wait_all").unwrap();
    let barrier = ca.find("bar.sync 0").unwrap();
    assert!(copy < wait && wait < barrier);
    assert!(!ca.contains("cp.async.cg"));
    assert!(
        t.compile_source(&cached.replace("sm_80;", "sm_52;"))
            .unwrap_err()
            .contains("requires sm_80")
    );
    let one_warp = source.replace(
        "block_barrier_wait_async ();",
        "#if i32_eq warp_index 0i32 { block_barrier_wait_async () } #else { () };",
    );
    assert!(
        t.compile_source(&one_warp)
            .unwrap_err()
            .contains("uniform control")
    );
}

#[test]
fn ptx_mma_fragments_target_and_uniformity() {
    let t = Temp::new();
    let ptx = t.compile(BODY, "sm_80").unwrap();
    assert!(ptx.contains("mma.sync.aligned.m16n8k16.row.col.f32.bf16.bf16.f32"));
    assert!(ptx.contains(".maxntid 32, 1, 1"));
    assert!(ptx.contains("mov.u32") && ptx.contains("%laneid"));
    assert_eq!(ptx, t.compile(BODY, "sm_80 #block_x 32").unwrap());
    for width in [128, 1024] {
        let explicit = t.compile(BODY, &format!("sm_80 #block_x {width}")).unwrap();
        assert!(explicit.contains(&format!(".maxntid {width}, 1, 1")));
        for (axis, expected) in [("x", width), ("y", 1), ("z", 1)] {
            let mut lines = explicit
                .lines()
                .skip_while(|line| !line.ends_with(&format!("%ntid.{axis};")));
            assert!(lines.next().is_some());
            let compare = lines.next().unwrap().trim();
            assert!(
                compare.starts_with("setp.ne.u32") && compare.ends_with(&format!(", {expected};"))
            );
            assert!(lines.next().unwrap().ends_with(" trap;"));
        }
    }
    for invalid in ["-32", "0", "31", "33", "1025", "1056"] {
        assert!(
            t.compile(BODY, &format!("sm_80 #block_x {invalid}"))
                .unwrap_err()
                .contains("multiple of 32")
        );
    }
    assert!(t.compile(BODY, "sm_80 #block_x 128i32").is_err());
    assert!(
        t.compile("v", "sm_80 #block_x 128")
            .unwrap_err()
            .contains("requires an MMA kernel")
    );
    assert!(
        t.compile(BODY, "sm_52")
            .unwrap_err()
            .contains("requires sm_80")
    );
    for body in [
        BODY.replace("1065369472u32", "1i32"),
        BODY.replace("(1065369472u32, 1065369472u32);", "(1065369472u32,);"),
        BODY.replace("(0.0f32,0.0f32,0.0f32,0.0f32)", "v"),
    ] {
        assert!(t.compile(&body, "sm_80").unwrap_err().contains("expected"));
    }
    let divergent = format!("#if i32_eq lane_id 0i32 {{ {BODY} }} #else {{ v }}");
    for target in ["sm_80", "sm_80 #block_x 128"] {
        assert!(
            t.compile(&divergent, target)
                .unwrap_err()
                .contains("uniform control")
        );
    }
    let looped = format!(
        "#loop (v : DeviceView f32 = v) (i : i32 = 0i32) {{ #if i32_eq lane_id i {{ #break v; }}; #let v <- {{ {BODY} }}; #continue v (i32_add i 1i32); }}"
    );
    let error = t.compile(&looped, "sm_80").unwrap_err();
    assert!(error.contains("uniform control"), "{error}");
}

#[test]
fn ptx_mma_public_fixture_and_cpu_rejection() {
    let t = Temp::new();
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let source = fs::read_to_string(root.join("tests/testcases/ptx-bf16-mma/main.fe")).unwrap();
    let ptx = t.compile_source(&source).unwrap();
    assert_eq!(ptx.matches("mma.sync.aligned").count(), 2);
    let conflicting = format!("{source}\n#compile_ptx kernel #to wider #with sm_80 #block_x 128;");
    assert!(
        t.compile_source(&conflicting)
            .unwrap_err()
            .contains("conflicting MMA block widths")
    );
    let same_width = format!("{source}\n#compile_ptx kernel #to alias #with sm_80 #block_x 32;");
    assert_eq!(t.compile_source(&same_width).unwrap(), ptx);
    let helper = source.replace("#fn kernel :", "#fn helper :").replace(
        "#compile_ptx kernel",
        "#fn kernel : (v : DeviceView u32) -> DeviceView u32 #with PTX { helper v }\n#compile_ptx kernel");
    assert_eq!(
        t.compile_source(&helper)
            .unwrap()
            .matches("mma.sync.aligned")
            .count(),
        2
    );
    let helper = format!("#use std_core::primitive::i32::i32_eq;\n{helper}");
    let divergent_helper = helper.replace(
        "{ helper v }",
        "{ #if i32_eq lane_id 0i32 { helper v } #else { v } }",
    );
    let error = t.compile_source(&divergent_helper).unwrap_err();
    assert!(
        error.contains("uniform control") && error.contains("main.fe:"),
        "{error}"
    );

    let cpu = source
        .replace(" #with PTX", "")
        .replace("#compile_ptx kernel #to code #with sm_80;", "");
    assert!(t.compile_source(&cpu).is_err());
    let cpu_mma = format!(
        "{source}\n#fn bad : (x : ()) -> (f32,f32,f32,f32) {{ mma_bf16 (0u32,0u32,0u32,0u32) (0u32,0u32) (0.0f32,0.0f32,0.0f32,0.0f32) }}\n"
    );
    assert!(
        t.compile_source(&cpu_mma)
            .unwrap_err()
            .contains("requires PTX")
    );
    // Invalid unused declarations must still be checked.
    let unused =
        source + "\n#fn bad : (x : ()) -> (f32,f32,f32,f32) #with PTX { mma_bf16 x x x }\n";
    assert!(t.compile_source(&unused).unwrap_err().contains("expected"));
}
#[test]
#[ignore = "requires CUDA sm_80+, Python 3 and cuobjdump"]
fn ptx_mma_cuda_reference_and_jit() {
    assert_eq!(std::env::var("NECO_RS_TEST_CUDA").as_deref(), Ok("1"));
    let t = Temp::new();
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let source = fs::read_to_string(root.join("tests/testcases/ptx-bf16-mma/main.fe")).unwrap();
    let multiwarp = source
        .replace("std_core::ptx::lane_id", "std_core::ptx::tid_x")
        .replace("i32_mul lane_id ", "i32_mul tid_x ")
        .replace("#with sm_80;", "#with sm_80 #block_x 128;");
    for (source, width) in [(source, "32"), (multiwarp, "128")] {
        t.compile_source(&source).unwrap();
        let output = std::process::Command::new("python3")
            .arg("-B")
            .arg(root.join("tests/ptx_mma_check.py"))
            .arg(t.0.join(".neco/kernel.ptx"))
            .arg(width)
            .output()
            .unwrap();
        assert!(output.status.success(), "{output:?}");
        println!("{}", String::from_utf8(output.stdout).unwrap());
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn ptx_mma_typed_launch_checks_dynamic_block_before_driver() {
    use std::{os::unix::process::ExitStatusExt, process::Command};
    let t = Temp::new();
    fs::write(t.0.join("driver.c"), r#"
#include <unistd.h>
int cuModuleLoadData(void **out, const void *p) { *out=(void*)1; write(1,"M",1); return 0; }
int cuModuleGetFunction(void **out, void *m, const char *n) { *out=(void*)2; write(1,"F",1); return 0; }
int cuModuleUnload(void *m) { write(1,"U",1); return 0; }
int cuLaunchKernel(void *f,unsigned gx,unsigned gy,unsigned gz,unsigned bx,unsigned by,unsigned bz,unsigned s,void *stream,void **args,void *extra) {
 if(bx!=*(unsigned *)args[0] || by!=1 || bz!=1) _exit(91); write(1,"L",1); return 0;
}
int cuCtxSynchronize(void) { write(1,"S",1); return 0; }
"#).unwrap();
    let output = Command::new("cc")
        .args(["-shared", "-fPIC"])
        .arg(t.0.join("driver.c"))
        .arg("-o")
        .arg(t.0.join("libmma.so"))
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    {
        let startup = "libc-start";
        fs::write(t.0.join("neco-package.json"), format!(r#"{{"name":"mma","felis-bin-entrypoints":["main.fe"],"native-link-mode":"{startup}","native-libraries":["cuda"],"native-library-sonames":{{"cuda":"libmma.so"}}}}"#)).unwrap();
        for (launch, trace) in [
            ("IO::cu_launch_loaded kernel 0i64", "LS"),
            ("IO::cu_launch_typed kernel", "MFLSU"),
        ] {
            for (declaration, block_x) in [("sm_80", 32), ("sm_80 #block_x 128", 128)] {
                let wrong_x = block_x + 1;
                let source = format!(
                    r#"
#use std_core::ptx::PTX;
#use std_core::ptx::mma_bf16;
#use std_core::io::IO;
#use std_core::primitive::i32::i32_eq;
#fn kernel : (n : i32) -> () #with PTX {{
 #let d <- mma_bf16 (0u32,0u32,0u32,0u32) (0u32,0u32) (0.0f32,0.0f32,0.0f32,0.0f32); ()
}}
#compile_ptx kernel #to code #with {declaration};
#entrypoint main; #fn main : () #with IO {{
 #let argc <- IO::argc ();
 #let bx = #if i32_eq argc 2i32 {{ {wrong_x}i32 }} #else {{ {block_x}i32 }};
 #let by = #if i32_eq argc 3i32 {{ 2i32 }} #else {{ 1i32 }};
 #let bz = #if i32_eq argc 4i32 {{ 2i32 }} #else {{ 1i32 }};
 #let (pack,status) <- {launch} ({block_x}i32,) 1i32 1i32 1i32 bx by bz;
 #let _ <- IO::sys_exit 37i32; ()
}}
"#
                );
                t.compile_source(&source).unwrap();
                for binary in ["api", "cli"] {
                    for args in 0..=3 {
                        let output = Command::new(t.0.join(binary))
                            .args(vec!["bad-block"; args])
                            .env("LD_LIBRARY_PATH", &t.0)
                            .output()
                            .unwrap();
                        if args == 0 {
                            assert_eq!(output.status.code(), Some(37), "{output:?}");
                            assert_eq!(output.stdout, trace.as_bytes());
                        } else {
                            assert_eq!(output.status.signal(), Some(4), "{output:?}");
                            assert!(
                                output.stdout.is_empty(),
                                "driver called before dimension check: {output:?}"
                            );
                        }
                    }
                }
            }
        }
    }
}

#[test]
fn ptx_mma_uniform_loops_reconvergence_and_contexts() {
    let t = Temp::new();
    let looped = format!(
        "#loop (v : DeviceView f32 = v) (i : i32 = 0i32) {{ #if i32_eq i 3i32 {{ #break v; }}; #let v <- {{ {BODY} }}; #continue v (i32_add i 1i32); }}"
    );
    let ptx = t.compile(&looped, "sm_80").unwrap();
    assert_eq!(ptx.matches("mma.sync.aligned").count(), 1);
    assert!(ptx.contains("bra"));
    // Divergent memory access ends before every lane reaches the collective.
    let boundary = format!(
        "#let v <- #if i32_eq lane_id 0i32 {{ device_set v 0i32 1.0f32 }} #else {{ v }}; {BODY}"
    );
    t.compile(&boundary, "sm_80").unwrap();
    // Varying phi selection cannot become a uniform loop bound.
    let varying_phi = format!(
        "#let n = #if i32_eq lane_id 0i32 {{ 2i32 }} #else {{ 3i32 }}; {}",
        looped.replace("i32_eq i 3i32", "i32_eq i n")
    );
    let error = t.compile(&varying_phi, "sm_80").unwrap_err();
    assert!(
        error.contains("uniform control") && error.contains("main.fe:"),
        "{error}"
    );
    // A collective in only one arm is rejected even when both arms rejoin.
    let one_arm = format!("#let v <- #if i32_eq lane_id 0i32 {{ {BODY} }} #else {{ v }}; v");
    assert!(
        t.compile(&one_arm, "sm_80")
            .unwrap_err()
            .contains("uniform control")
    );
    let source = format!(
        r#"
#use std_core::ptx::PTX; #use std_core::ptx::DeviceView;
#use std_core::ptx::device_set; #use std_core::ptx::lane_id;
#use std_core::ptx::ctaid_x; #use std_core::ptx::mma_bf16;
#use std_core::primitive::i32::i32_eq; #use std_core::primitive::i32::i32_add;
#fn next : (i : i32) -> i32 #with PTX {{ i32_add i 1i32 }}
#fn helper : (v : DeviceView f32) -> (n : i32) -> DeviceView f32 #with PTX {{
 #loop (v : DeviceView f32 = v) (i : i32 = 0i32) {{
 #if i32_eq i n {{ #break v; }};
 #let v <- {{ {BODY} }};
 #continue v (next i); }}
}}
#fn kernel : (v : DeviceView f32) -> (n : i32) -> DeviceView f32 #with PTX {{
 #let v <- helper v (i32_add n ctaid_x); helper v 2i32
}}
#compile_ptx kernel #to code #with sm_80;
#entrypoint main; #fn main : () {{ () }}
"#
    );
    t.compile_source(&source).unwrap();
    // The second caller cannot reuse a first caller's uniform proof.
    let bad = source.replace("helper v 2i32", "helper v lane_id");
    assert!(
        t.compile_source(&bad)
            .unwrap_err()
            .contains("uniform control")
    );
    let bad = source.replace("#continue v (next i);", "#continue v lane_id;");
    assert!(
        t.compile_source(&bad)
            .unwrap_err()
            .contains("uniform control")
    );
    // A helper's varying return must also poison a uniform loop bound.
    let bad = source.replace("(i32_add n ctaid_x)", "(next lane_id)");
    assert!(
        t.compile_source(&bad)
            .unwrap_err()
            .contains("uniform control")
    );
    let bad = source.replace(
        "#let v <- helper v (i32_add n ctaid_x);",
        "#let v <- #if i32_eq lane_id 0i32 { helper v 2i32 } #else { v };",
    );
    assert!(
        t.compile_source(&bad)
            .unwrap_err()
            .contains("uniform control")
    );
    // Thread IDs and unknown device results cannot prove a uniform trip count.
    let bad = source
        .replace("#use std_core::ptx::ctaid_x;", "#use std_core::ptx::tid_x;")
        .replace("ctaid_x", "tid_x");
    assert!(
        t.compile_source(&bad)
            .unwrap_err()
            .contains("uniform control")
    );
    // A used uniform division can lower to a trap despite uniform control.
    let bad = format!(
        "#use std_core::primitive::u32::u32_div;\n#use std_core::primitive::u32::u32_from_i32;\n#use std_core::primitive::i32::i32_from_u32;\n{}",
        source.replace(
            "#let v <- helper v (i32_add n ctaid_x);",
            "#let n = i32_from_u32 (u32_div 1u32 (u32_from_i32 n)); #let v <- helper v (i32_add n ctaid_x);"
        )
    );
    assert!(
        t.compile_source(&bad)
            .unwrap_err()
            .contains("uniform control")
    );
    // DeviceView ownership remains independently checked.
    assert!(
        t.compile(&format!("#let old = v; {boundary}"), "sm_80")
            .is_err()
    );
}

#[test]
fn ptx_mma_runtime_shape_fixture_compiles() {
    let t = Temp::new();
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let source = fs::read_to_string(root.join("tests/ptx-mma-uniform.fe")).unwrap();
    let ptx = t.compile_source(&source).unwrap();
    assert_eq!(ptx.matches("mma.sync.aligned").count(), 1);
    assert!(ptx.contains("ld.global") && ptx.contains("st.global") && ptx.contains("bra"));
    // A loaded value may never control collective trip counts.
    let source = source.replace(
        "#let bbase =",
        "#let (v,kword) <- device_get v 0i32; #let k = i32_from_u32 kword; #let bbase =",
    );
    let source = format!("#use std_core::primitive::i32::i32_from_u32;\n{source}");
    let error = t.compile_source(&source).unwrap_err();
    assert!(
        error.contains("uniform control") && error.contains("main.fe:"),
        "{error}"
    );
}

#[test]
#[ignore = "requires CUDA sm_80+, Python 3 and cuobjdump"]
fn ptx_mma_uniform_cuda_runtime_shapes_and_jit() {
    assert_eq!(std::env::var("NECO_RS_TEST_CUDA").as_deref(), Ok("1"));
    let t = Temp::new();
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let source = fs::read_to_string(root.join("tests/ptx-mma-uniform.fe")).unwrap();
    t.compile_source(&source).unwrap();
    let output = std::process::Command::new("python3")
        .arg("-B")
        .arg(root.join("tests/ptx_mma_uniform_check.py"))
        .arg(t.0.join(".neco/kernel.ptx"))
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    println!("{}", String::from_utf8(output.stdout).unwrap());
}
