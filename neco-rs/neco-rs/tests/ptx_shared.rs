//! CPU-only public API compilation tests for CTA static storage and barriers.
use neco_rs::compile_path_to_elf;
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
            "felis-shared-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&p).unwrap();
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
        std::os::unix::fs::symlink(root.join("std"), p.join("std")).unwrap();
        fs::write(
            p.join("neco-package.json"),
            r#"{"name":"shared","felis-bin-entrypoints":["main.fe"]}"#,
        )
        .unwrap();
        Self(p)
    }
    fn compile(&self, body: &str, extra: &str) -> Result<String, String> {
        self.source(&format!(
            r#"
#use std_core::ptx::PTX;
#use std_core::ptx::DeviceView;
#use std_core::ptx::SharedView;
#use std_core::ptx::device_get;
#use std_core::ptx::device_set;
#use std_core::ptx::shared_i32;
#use std_core::ptx::shared_f32;
#use std_core::ptx::shared_get;
#use std_core::ptx::shared_set;
#use std_core::ptx::shared_end;
#use std_core::ptx::block_barrier;
#use std_core::ptx::tid_x;
#use std_core::ptx::tid_y;
#use std_core::ptx::lane_id;
#use std_core::ptx::ctaid_x;
#use std_core::ptx::ntid_x;
#use std_core::primitive::i32::i32_eq;
#use std_core::primitive::i32::i32_add;
#use std_core::primitive::i32::i32_sub;
#use std_core::primitive::i32::i32_mul;
#use std_core::primitive::i32::i32_lt;
#use std_core::primitive::i32::i32_div;
{extra}
#fn kernel : (v : DeviceView i32) -> (n : i32) -> DeviceView i32 #with PTX {{ {body} }}
#compile_ptx kernel #to code;
#entrypoint main; #fn main : () {{ () }}
"#
        ))
    }
    fn source(&self, source: &str) -> Result<String, String> {
        fs::write(self.0.join("main.fe"), source).unwrap();
        let _ = fs::remove_file(self.0.join("app"));
        compile_path_to_elf(&self.0, &self.0.join("app")).map_err(|e| e.to_string())?;
        fs::read_to_string(self.0.join(".neco/kernel.ptx")).map_err(|e| e.to_string())
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
const EXCHANGE: &str = r#"
#let s <- shared_i32 64i32;
#let s <- shared_set s tid_x tid_x;
#let _ <- block_barrier ();
#let (s,x) <- shared_get s (i32_sub 63i32 tid_x);
#let v <- device_set v tid_x x;
#let _ <- block_barrier ();
#let _ <- shared_end s;
v
"#;
#[test]
fn forwarded_views_reuse_registers_across_branches() {
    let ptx = Temp::new()
        .compile(
            r#"
#let a = #if i32_lt tid_x n { n } #else { 1i32 };
#let b = #if i32_eq a 1i32 { tid_x } #else { a };
#let c = #if i32_lt b n { a } #else { b };
device_set v tid_x c
"#,
            "",
        )
        .unwrap();
    // Only the device_set result needs a pointer move. The unchanged
    // incoming view must not acquire temporary registers on every edge.
    assert!(ptx.matches("mov.b64 ").count() <= 1, "{ptx}");
    assert!(ptx.contains("st.global.u32"), "{ptx}");
}

#[test]
fn public_static_shared_exchange_ptx() {
    let ptx = Temp::new().compile(EXCHANGE, "").unwrap();
    assert!(ptx.contains(".shared .align 16 .b8 shared_0[256]"), "{ptx}");
    assert!(
        ptx.contains("st.shared.u32") && ptx.contains("ld.shared.u32"),
        "{ptx}"
    );
    assert!(ptx.contains("st.global.u32"));
    assert_eq!(ptx.matches("bar.sync 0;").count(), 2, "{ptx}");
    assert!(!ptx.contains("mma.sync") && !ptx.contains(".maxntid"));
}
#[test]
fn public_aligned_vector_copy_keeps_both_views() {
    let ptx = Temp::new()
        .compile(
            r#"
#let s <- shared_i32 128i32;
#let word = i32_mul tid_x 4i32;
#let (v,s) <- copy_to_shared_v4 v word s word;
#let _ <- block_barrier ();
#let (s,value) <- shared_get s word;
#let v <- device_set v word value;
#let _ <- shared_end s;
v
"#,
            "#use std_core::ptx::copy_to_shared_v4;",
        )
        .unwrap();
    assert!(ptx.contains(".shared .align 16 .b8 shared_0[512]"), "{ptx}");
    assert_eq!(ptx.matches("ld.global.v4.b32").count(), 1, "{ptx}");
    assert_eq!(ptx.matches("st.shared.v4.b32").count(), 1, "{ptx}");
    assert!(
        ptx.contains("bar.sync 0;") && ptx.contains("st.global.u32"),
        "{ptx}"
    );
}

#[test]
fn public_ldmatrix_emits_warp_operations_and_rejects_divergence() {
    let source = r#"
#use std_core::ptx::PTX; #use std_core::ptx::DeviceView;
#use std_core::ptx::shared_i32; #use std_core::ptx::shared_end;
#use std_core::ptx::shared_ldmatrix_x2; #use std_core::ptx::shared_ldmatrix_x4;
#use std_core::ptx::device_set; #use std_core::ptx::tid_x;
#use std_core::primitive::i32::i32_eq;
#fn kernel : (v : DeviceView u32) -> DeviceView u32 #with PTX {
 #let s <- shared_i32 128i32;
 #let (s,(a,_)) <- shared_ldmatrix_x2 s 0i32;
 #let (s,(_,b,_,_)) <- shared_ldmatrix_x4 s 0i32;
 #let _ <- shared_end s;
 #let v <- device_set v tid_x a;
 device_set v tid_x b
}
#compile_ptx kernel #to code #with sm_80 #block_x 128;
#entrypoint main; #fn main : () { () }
"#;
    let ptx = Temp::new().source(source).unwrap();
    assert!(
        ptx.contains("ldmatrix.sync.aligned.m8n8.x2.shared.b16"),
        "{ptx}"
    );
    assert!(
        ptx.contains("ldmatrix.sync.aligned.m8n8.x4.shared.b16"),
        "{ptx}"
    );
    assert!(ptx.contains(".maxntid 128, 1, 1"), "{ptx}");
    let divergent = source.replace(
        "shared_ldmatrix_x2 s 0i32;",
        "#if i32_eq tid_x 0i32 { shared_ldmatrix_x2 s 0i32 } #else { (s,(0u32,0u32)) };",
    );
    let error = Temp::new().source(&divergent).unwrap_err();
    assert!(error.contains("uniform"), "{error}");
    let wrong_target = source.replace("sm_80", "sm_52");
    let error = Temp::new().source(&wrong_target).unwrap_err();
    assert!(error.contains("requires sm_80"), "{error}");
}

#[test]
fn rejects_divergent_barriers() {
    for condition in [
        "i32_eq tid_x 0i32",
        "i32_eq lane_id 0i32",
        "i32_eq (i32_div tid_x 32i32) 0i32",
    ] {
        let err = Temp::new()
            .compile(
                &format!("#if {condition} {{ #let _ <- block_barrier (); () }}; v"),
                "",
            )
            .unwrap_err();
        assert!(err.contains("uniform"), "{condition}: {err}");
    }
}
#[test]
fn rejects_static_shared_invalid_sizes_and_sites() {
    for body in [
        "#let s <- shared_i32 0i32; #let _ <- shared_end s; v",
        "#let s <- shared_i32 -1i32; #let _ <- shared_end s; v",
        "#let s <- shared_i32 1073741824i32; #let _ <- shared_end s; v",
        "#let s <- shared_i32 n; #let _ <- shared_end s; v",
        "#if i32_eq ctaid_x 0i32 { #let s <- shared_i32 4i32; #let _ <- shared_end s; () }; v",
    ] {
        let err = Temp::new().compile(body, "").unwrap_err();
        assert!(err.contains("static shared"), "{body}: {err}");
    }
}

#[test]
fn shared_f32_and_distinct_declaration_identity() {
    let ptx = Temp::new()
        .compile(
            r#"
#let a <- shared_f32 64i32;
#let b <- shared_i32 32i32;
#let a <- shared_set a tid_x 1.5f32;
#let b = #if i32_lt tid_x 32i32 { shared_set b tid_x tid_x } #else { b };
#let _ <- block_barrier ();
#let (a,x) <- shared_get a tid_x;
#let _ <- shared_end a;
#let _ <- shared_end b;
v
"#,
            "",
        )
        .unwrap();
    assert!(
        ptx.contains("shared_0[256]") && ptx.contains("shared_1[128]"),
        "{ptx}"
    );
    assert!(
        ptx.contains("st.shared.f32") && ptx.contains("ld.shared.f32"),
        "{ptx}"
    );
}
#[test]
fn block_uniform_branch_loop_and_finite_reconvergence() {
    for cond in [
        "i32_eq ctaid_x 0i32",
        "i32_eq ntid_x 64i32",
        "i32_eq n 3i32",
    ] {
        Temp::new()
            .compile(
                &format!("#if {cond} {{ #let _ <- block_barrier (); () }}; v"),
                "",
            )
            .unwrap();
    }
    Temp::new()
        .compile(
            r#"
#let v = #if i32_lt tid_x n { #let v <- device_set v tid_x 7i32; v } #else { v };
#let _ <- block_barrier ();
#loop (v : DeviceView i32 = v) (i : i32 = 0i32) {
    #if i32_eq i n { #break v; };
    #let _ <- block_barrier ();
    #continue v (i32_add i 1i32);
}
"#,
            "",
        )
        .unwrap();
}
#[test]
fn helper_access_and_collective_contexts() {
    let extra = r#"
#fn sync : (x : ()) -> () #with PTX { #let _ <- block_barrier (); () }
#fn store : (s : SharedView i32) -> (i : i32) -> SharedView i32 #with PTX { shared_set s i i }
"#;
    Temp::new()
        .compile(
            r#"
#let s <- shared_i32 64i32;
#let s <- store s tid_x;
#let _ <- sync ();
#let (s,x) <- shared_get s (i32_sub 63i32 tid_x);
#let _ <- shared_end s;
#let v <- device_set v tid_x x; v
"#,
            extra,
        )
        .unwrap();
    let err = Temp::new()
        .compile("#if i32_eq tid_x 0i32 { #let _ <- sync (); () }; v", extra)
        .unwrap_err();
    assert!(err.contains("uniform"), "{err}");
    let extra = "#fn alloc : (x : ()) -> SharedView i32 #with PTX { shared_i32 64i32 }";
    let err = Temp::new()
        .compile("#let s <- alloc (); #let _ <- shared_end s; v", extra)
        .unwrap_err();
    assert!(err.contains("static shared"), "{err}");
}
#[test]
fn rejects_divergent_loop_and_early_exit() {
    for condition in ["i32_eq i tid_x", "i32_eq i lane_id"] {
        let err = Temp::new()
            .compile(
                &format!(
                    r#"
#loop (v : DeviceView i32 = v) (i : i32 = 0i32) {{
    #if {condition} {{ #break v; }};
    #let _ <- block_barrier ();
    #continue v (i32_add i 1i32);
}}
"#
                ),
                "",
            )
            .unwrap_err();
        assert!(err.contains("uniform"), "{err}");
    }
    let err = Temp::new()
        .compile(
            "#if i32_eq tid_x 0i32 { #return v; }; #let _ <- block_barrier (); v",
            "",
        )
        .unwrap_err();
    assert!(err.contains("#return"), "{err}");
}
#[test]
fn rejects_memory_dependent_collective_and_helper_argument() {
    let err = Temp::new().compile("#let (v,x) <- device_get v tid_x; #if i32_eq x 0i32 { #let _ <- block_barrier (); () }; v", "").unwrap_err();
    assert!(err.contains("uniform"), "{err}");
    let extra = "#fn helper : (x : i32) -> () #with PTX { #if i32_eq x 0i32 { #let _ <- block_barrier (); () }; () }";
    let err = Temp::new()
        .compile("#let _ <- helper tid_x; v", extra)
        .unwrap_err();
    assert!(err.contains("uniform"), "{err}");
    Temp::new()
        .compile("#let _ <- helper ctaid_x; v", extra)
        .unwrap();
}
#[test]
fn rejects_capability_misuse_and_host_escape() {
    for (body, extra) in [
        (
            "#let s <- shared_i32 64i32; #let v <- device_set s tid_x 1i32; #let _ <- shared_end v; v",
            "",
        ),
        (
            "#let s <- shared_i32 64i32; #let _ <- shared_set s tid_x 1.0f32; v",
            "",
        ),
        (
            "#let s <- shared_i32 64i32; #let _ <- shared_end s; #let _ <- shared_end s; v",
            "",
        ),
        ("#let s <- shared_i32 64i32; v", ""),
        (
            "v",
            "#fn bad : (x : ()) -> SharedView i32 { shared_i32 64i32 }",
        ),
        ("v", "#struct Escaped { s : SharedView i32 }"),
    ] {
        assert!(Temp::new().compile(body, extra).is_err(), "{body}; {extra}");
    }
    let err = Temp::new().compile("#let a <- shared_i32 536870912i32; #let b <- shared_i32 536870912i32; #let _ <- shared_end a; #let _ <- shared_end b; v", "").unwrap_err();
    assert!(err.contains("static shared"), "{err}");
}

#[test]
fn public_multiphase_partial_tile_examples_compile() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    for name in [
        "ptx-shared-exchange",
        "ptx-shared-reduction",
        "ptx-global-reduction",
    ] {
        let t = Temp::new();
        let source =
            fs::read_to_string(root.join("tests/testcases").join(name).join("main.fe")).unwrap();
        let ptx = t.source(&source).unwrap_or_else(|e| panic!("{name}: {e}"));
        if name.contains("shared") {
            assert!(ptx.contains("bar.sync 0;") && ptx.contains("ld.shared"));
        } else {
            assert!(!ptx.contains("bar.sync") && ptx.contains("ld.global.f32"));
        }
    }
}

#[test]
#[ignore = "explicit CUDA GPU allocation and libcuda.so.1 required"]
fn shared_cuda_multiwarp_blocks_partial_tiles() {
    assert_eq!(std::env::var("NECO_RS_TEST_CUDA").as_deref(), Ok("1"));
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let cases: Vec<_> = [
        "ptx-shared-exchange",
        "ptx-shared-reduction",
        "ptx-global-reduction",
    ]
    .into_iter()
    .map(|name| {
        let t = Temp::new();
        t.source(
            &fs::read_to_string(root.join("tests/testcases").join(name).join("main.fe")).unwrap(),
        )
        .unwrap();
        t
    })
    .collect();
    // Four simultaneous rotations of three values move the reversed
    // element into a. Sequential copies would destroy the cycle.
    let rotation = Temp::new();
    rotation
        .compile(
            r#"
#let (v, x) <- device_get v (i32_sub 63i32 tid_x);
#let y <- #loop (a : i32 = tid_x) (b : i32 = x) (c : i32 = n) (i : i32 = 0i32) {
    #if i32_lt i 4i32 {
        #continue b c a (i32_add i 1i32);
    } #else { #break a; };
};
device_set v (i32_add n tid_x) y
"#,
            "",
        )
        .unwrap();
    let output = std::process::Command::new("timeout")
        .args(["60s", "python3", "-B"])
        .arg(root.join("tests/ptx_shared_check.py"))
        .arg("--rotation")
        .arg(rotation.0.join(".neco/kernel.ptx"))
        .args(cases.iter().map(|t| t.0.join(".neco/kernel.ptx")))
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    println!("{}", String::from_utf8_lossy(&output.stdout));
}

#[test]
fn varying_phi_and_continue_cannot_mask_barrier_divergence() {
    let err = Temp::new()
        .compile(
            r#"
#let choice = #if i32_eq tid_x 0i32 { 0i32 } #else { 1i32 };
#if i32_eq choice 0i32 { #let _ <- block_barrier (); () }; v
"#,
            "",
        )
        .unwrap_err();
    assert!(err.contains("uniform"), "{err}");
    let err = Temp::new()
        .compile(
            r#"
#loop (v : DeviceView i32 = v) (i : i32 = 0i32) {
 #if i32_eq i 2i32 { #break v; };
 #if i32_eq tid_x 0i32 { #continue v (i32_add i 1i32); };
 #let _ <- block_barrier ();
 #continue v (i32_add i 1i32);
}
"#,
            "",
        )
        .unwrap_err();
    assert!(err.contains("uniform"), "{err}");
    let err = Temp::new()
        .compile(
            r#"
#loop (v : DeviceView i32 = v) (i : i32 = 0i32) {
 #if i32_eq i 2i32 { #break v; };
 #let s <- shared_i32 64i32;
 #let _ <- shared_end s;
 #continue v (i32_add i 1i32);
}
"#,
            "",
        )
        .unwrap_err();
    assert!(err.contains("static shared"), "{err}");
}

#[test]
fn shared_capability_alias_and_kernel_boundary() {
    let extra = "#use std_core::primitive::i32::i32; #type_alias Scratch = SharedView i32; #fn store_alias : (s : Scratch) -> Scratch #with PTX { shared_set s tid_x 9i32 }";
    Temp::new().compile("#let s <- shared_i32 64i32; #let s <- store_alias s; #let _ <- block_barrier (); #let _ <- shared_end s; v",extra).unwrap();
    let err = Temp::new().compile("v", "#fn escaping : (x : i32) -> SharedView i32 #with PTX { shared_i32 64i32 } #compile_ptx escaping #to escaped;").unwrap_err();
    assert!(err.contains("return unit or its DeviceViews"), "{err}");
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn shared_typed_loaded_launch_keeps_static_bytes_and_multiwarp_abi() {
    use std::process::Command;
    let t = Temp::new();
    // This test loads only the mock library below, never libcuda or a GPU.
    fs::write(t.0.join("driver.c"), r#"
#include <string.h>
#include <unistd.h>
int cuModuleLoadData(void **out,const char *p) {
 if(!strstr(p,".shared .align 16") || !strstr(p,"bar.sync 0")) _exit(90);
 *out=(void*)1; write(1,"M",1); return 0;
}
int cuModuleGetFunction(void **out,void *m,const char *n) { *out=(void*)2; write(1,"F",1); return 0; }
int cuModuleUnload(void *m) { write(1,"U",1); return 0; }
int cuLaunchKernel(void *f,unsigned gx,unsigned gy,unsigned gz,unsigned bx,unsigned by,unsigned bz,unsigned shared,void *stream,void **args,void *extra) {
 if(gx!=2 || gy!=1 || gz!=1 || bx!=64 || by!=1 || bz!=1 || shared!=0 || stream || extra || *(int*)args[0]!=7) _exit(91);
 write(1,"L",1); return 0;
}
int cuCtxSynchronize(void) { write(1,"S",1); return 0; }
"#).unwrap();
    let output = Command::new("cc")
        .args(["-shared", "-fPIC"])
        .arg(t.0.join("driver.c"))
        .arg("-o")
        .arg(t.0.join("libshared.so"))
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    fs::write(t.0.join("neco-package.json"), r#"{"name":"shared","felis-bin-entrypoints":["main.fe"],"native-link-mode":"libc-start","native-libraries":["cuda"],"native-library-sonames":{"cuda":"libshared.so"}}"#).unwrap();
    for (launch, trace) in [
        ("IO::cu_launch_typed kernel", "MFLSU"),
        ("IO::cu_launch_loaded kernel 0i64", "LS"),
    ] {
        t.source(&format!(
            r#"
#use std_core::ptx::PTX; #use std_core::ptx::shared_i32;
#use std_core::ptx::shared_end; #use std_core::ptx::block_barrier;
#use std_core::io::IO; #use std_core::primitive::i32::i32_eq;
#fn kernel : (n : i32) -> () #with PTX {{
 #let s <- shared_i32 64i32; #let _ <- block_barrier (); #let _ <- shared_end s; ()
}}
#compile_ptx kernel #to code;
#entrypoint main; #fn main : () #with IO {{
 #let (pack,status) <- {launch} (7i32,) 2i32 1i32 1i32 64i32 1i32 1i32;
 #let _ <- IO::sys_exit (#if i32_eq status 0i32 {{ 42i32 }} #else {{ 1i32 }}); ()
}}
"#
        ))
        .unwrap();
        let output = Command::new(t.0.join("app"))
            .env("LD_LIBRARY_PATH", &t.0)
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(42), "{output:?}");
        assert_eq!(output.stdout, trace.as_bytes());
    }
}

#[test]
fn public_vector_device_access_and_approximate_math_ptx() {
    let source = r#"
#use std_core::ptx::PTX;
#use std_core::ptx::DeviceView;
#use std_core::ptx::device_get_v2;
#use std_core::ptx::device_set_v2;
#use std_core::ptx::device_get_v4;
#use std_core::ptx::device_set_v4;
#use std_core::ptx::exp2_approx_f32;
#use std_core::ptx::div_approx_f32;
#fn kernel : (v : DeviceView f32) -> DeviceView f32 #with PTX {
 #let (v,(a,b,c,d)) <- device_get_v4 v 0i32;
 #let v <- device_set_v2 v 2i32 (a,b);
 #let (v,(a,b)) <- device_get_v2 v 2i32;
 #let c <- exp2_approx_f32 c;
 #let c <- div_approx_f32 c d;
 device_set_v4 v 4i32 (a,b,c,d)
}
#compile_ptx kernel #to code;
#entrypoint main; #fn main : () { () }
"#;
    let ptx = Temp::new().source(source).unwrap();
    assert_eq!(ptx.matches("ld.global.v2.b32").count(), 1, "{ptx}");
    assert_eq!(ptx.matches("st.global.v2.b32").count(), 1, "{ptx}");
    let wrong_width = source.replace("device_set_v2 v", "device_set_v4 v");
    assert!(Temp::new().source(&wrong_width).is_err());
    assert_eq!(ptx.matches("ld.global.v4.b32").count(), 1, "{ptx}");
    assert_eq!(ptx.matches("st.global.v4.b32").count(), 1, "{ptx}");
    assert_eq!(ptx.matches("ex2.approx.f32").count(), 1, "{ptx}");
    assert_eq!(ptx.matches("div.approx.f32").count(), 1, "{ptx}");
    let wide_words = source.replace("DeviceView f32", "DeviceView i64");
    let error = Temp::new().source(&wide_words).unwrap_err();
    assert!(error.contains("32-bit elements"), "{error}");
}

#[test]
fn public_f32_max_requires_two_floats_in_ptx() {
    let source = r#"
#use std_core::ptx::PTX;
#use std_core::ptx::DeviceView;
#use std_core::ptx::device_get;
#use std_core::ptx::device_set;
#use std_core::ptx::max_f32;
#fn kernel : (v : DeviceView f32) -> DeviceView f32 #with PTX {
 #let (v, x) <- device_get v 0i32;
 #let y <- max_f32 x 1.0f32;
 device_set v 1i32 y
}
#compile_ptx kernel #to code;
#entrypoint main; #fn main : () { () }
"#;
    let ptx = Temp::new().source(source).unwrap();
    assert_eq!(ptx.matches("max.f32").count(), 1, "{ptx}");
    for bad in ["max_f32 x", "max_f32 x 1i32", "max_f32 x x x"] {
        let invalid = source.replace("max_f32 x 1.0f32", bad);
        assert!(Temp::new().source(&invalid).is_err(), "{bad}");
    }
    let host = source.replace(
        "#entrypoint main;",
        "#fn host : (x : f32) -> f32 { max_f32 x x }\n#entrypoint main;",
    );
    assert!(Temp::new().source(&host).is_err());
}

#[test]
fn streaming_device_load_keeps_the_view_and_scalar_contract() {
    let t = Temp::new();
    let import = "#use std_core::ptx::device_get_streaming;";
    let ptx = t
        .compile(
            "#let (v, x) <- device_get_streaming v tid_x; #let (v, y) <- device_get v n; device_set v tid_x (i32_add x y)",
            import,
        )
        .unwrap();
    assert!(ptx.contains("ld.global.cs.u32"));
    assert!(ptx.contains("ld.global.u32"));
    assert!(ptx.contains("st.global.u32"));
    let err = t
        .compile(
            "#let (v, x) <- device_get_streaming v tid_x; #if i32_eq x 0i32 { #let _ <- block_barrier (); () }; v",
            import,
        )
        .unwrap_err();
    assert!(err.contains("uniform"), "{err}");
    for body in [
        "#let (v, x) <- device_get_streaming v 0u32; device_set v tid_x x",
        "#let (v, x) <- device_get_streaming v tid_x n; device_set v tid_x x",
        "#let s <- shared_i32 32i32; #let (s, x) <- device_get_streaming s tid_x; #let _ <- shared_end s; device_set v tid_x x",
    ] {
        assert!(t.compile(body, import).is_err());
    }
}
