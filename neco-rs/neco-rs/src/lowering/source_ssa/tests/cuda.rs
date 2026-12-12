use super::*;

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_compiled_ptx_is_a_separate_artifact_and_never_a_host_function() {
    let source = r#"#fn kernel : (view : DeviceView i32) -> DeviceView i32 #with PTX { view }
        #compile_ptx kernel #to blob;
        #fn run : i32 { #if i32_gt (static_bytes_len blob) 0i32 { 37i32 } #else { 1i32 } }"#;
    let module = execute(source, 37);
    assert_eq!(module.kernels.len(), 1);
    let kernel = &module.kernels[0];
    assert_eq!(kernel.identity.qualified(), "source_ssa::kernel");
    assert_eq!(kernel.bytes.last(), Some(&0));
    assert!(String::from_utf8_lossy(&kernel.bytes).contains(".visible .entry kernel"));
    assert!(
        module
            .module
            .functions
            .iter()
            .all(|f| f.target == c::Target::Cpu && !f.name.contains("::kernel"))
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_cuda_shims_keep_output_cells_private_and_cleanup_mock_driver_owners() {
    use std::{os::unix::fs::PermissionsExt, process::Command};
    let dir = std::env::temp_dir().join(format!(
        "source-ssa-cuda-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir(&dir).unwrap();
    let stub = r#"
        #include <stdint.h>
        #include <stdlib.h>
        #include <string.h>
        #include <unistd.h>
        static int live;
        static const void *host_pointer;
        int init_impl(unsigned flags) { return flags ? 7 : 0; }
        __attribute__((naked)) int cuInit(unsigned flags) { __asm__("movaps %xmm0, -24(%rsp); jmp init_impl"); }
        int cuDeviceGet(int *out, int ordinal) { *out=ordinal; return ordinal < 0 ? 9 : 0; }
        int cuCtxCreate_v2(void **out, unsigned flags, int dev) { *out=(void*)0x1234; return flags || dev ? 9 : 0; }
        int cuModuleLoadData(void **out, const char *data) { *out=(void*)0x5678; return strncmp(data,".version",8) ? 9 : 0; }
        int cuModuleGetFunction(void **out, void *module, const char *name) { *out=(void*)0x9abc; return module!=(void*)0x5678 || strcmp(name,"kernel") ? 9 : 0; }
        int cuMemAlloc_v2(uint64_t *out, size_t size) { if(getenv("NECO_MOCK_CUDA_ALLOCATION_FAILURE")) { *out=0xdead; return 2; } *out=(uint64_t)malloc(size ? size : 1); if(!*out) return 2; live++; write(1,"A",1); return 0; }
        int cuMemFree_v2(uint64_t ptr) { if(ptr) { free((void*)ptr); live--; write(1,"F",1); } return 0; }
        int cuMemcpyHtoD_v2(uint64_t dst, const void *src, size_t n) { host_pointer=src; if(getenv("NECO_MOCK_CUDA_TRANSFER_FAILURE")) return 9; memcpy((void*)dst,src,n); return 0; }
        int cuMemcpyDtoH_v2(void *dst, uint64_t src, size_t n) { if(dst!=host_pointer) return 94; if(getenv("NECO_MOCK_CUDA_TRANSFER_FAILURE")) return 9; memcpy(dst,(void*)src,n); return 0; }
        int cuCtxSynchronize(void) { return 0; }
        int cuLaunchKernel(void *fn, unsigned gx, unsigned gy, unsigned gz, unsigned bx, unsigned by, unsigned bz, unsigned shared, void *stream, void **params, void **extra) {
            if(fn!=(void*)0x9abc || gx!=1 || gy!=2 || gz!=3 || bx!=4 || by!=5 || bz!=6 || shared || stream || extra) return 9;
            int *data=(int*)*(uint64_t*)params[0]; data[0]+=5; return 0;
        }
        int cuModuleUnload(void *mod) { return mod!=(void*)0x5678; }
        int cuCtxDestroy_v2(void *ctx) { return ctx!=(void*)0x1234; }
        __attribute__((destructor)) static void finish(void) { if(live) _exit(90); write(1,"D",1); }
    "#;
    let c_path = dir.join("driver.c");
    std::fs::write(&c_path, stub).unwrap();
    let library = dir.join("libsourcecuda.so");
    let output = command_output(
        Command::new("cc")
            .args(["-shared", "-fPIC", "-Wl,-soname,libsourcecuda.so"])
            .arg(&c_path)
            .arg("-o")
            .arg(&library),
    );
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let source = r#"#fn kernel : (view : DeviceView i32) -> DeviceView i32 #with PTX { view }
        #compile_ptx kernel #to blob;
        #fn run : i32 #with IO {
            #let init : i32 <- IO::cu_init 0i32;
            #let (status, dev) <- IO::cu_device_get 0i32;
            #let (status, ctx) <- IO::cu_ctx_create_v2 0i32 dev;
            #let (status, module) <- IO::cu_module_load_data blob;
            #let (status, function) <- IO::cu_module_get_function module "kernel";
            #let (status, device) <- IO::arrayvlptx_new i32 1i32;
            #let host = arrayvl_new i32 1i32; #let host = array_set host 0i32 32i32;
            #let (host, device, status) <- IO::arrayvl_to_ptx host device 1i32;
            #let (device, status) <- IO::cu_launch_kernel function device 1i32 2i32 3i32 4i32 5i32 6i32;
            #let (device, host, status) <- IO::arrayvl_from_ptx device host 1i32;
            #let _ : () <- IO::device_free device;
            #let (host, n) = array_get host 0i32; array_free host;
            #let status : i32 <- IO::cu_module_unload module;
            #let status : i32 <- IO::cu_ctx_destroy_v2 ctx;
            #if i32_eq init 0i32 { n } #else { 1i32 }
        }"#;
    let module = lower(source).unwrap();
    let token = c::verify(&module.module).unwrap();
    c::verify_owned(&module.module).unwrap();
    let image = crate::codegen::common_ir::image(
        &token,
        module.entry,
        &module.data,
        crate::codegen::EntryAbi::LibcMain,
    )
    .unwrap();
    assert!(
        image
            .external_calls
            .iter()
            .any(|c| c.symbol == "cuLaunchKernel")
    );
    let bytes = crate::native_linker::emit_linux_x86_64_libc_start_executable(
        &image,
        &["libsourcecuda.so".into()],
    )
    .unwrap();
    let path = dir.join("run");
    std::fs::write(&path, bytes).unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    let output = command_output(Command::new(&path).env("LD_LIBRARY_PATH", &dir));
    assert_eq!(output.status.code(), Some(37), "{output:?}");
    assert_eq!(output.stdout, b"AFD");
    assert!(output.stderr.is_empty());
    let failure_source = r#"#entrypoint main; #fn main : () #with IO {
        #let (bad,dev) <- IO::cu_device_get -1i32;
        #let device_ok = bool_and (i32_eq bad 9i32) (i32_eq dev -1i32);
        #let (bad,ctx) <- IO::cu_ctx_create_v2 1i32 0i32;
        #let context_ok = bool_and (i32_eq bad 9i32) (i64_eq ctx 0i64);
        #let (bad,module) <- IO::cu_module_load_data "invalid";
        #let module_ok = bool_and (i32_eq bad 9i32) (i64_eq module 0i64);
        #let (bad,function) <- IO::cu_module_get_function 0i64 "kernel";
        #let function_ok = bool_and (i32_eq bad 9i32) (i64_eq function 0i64);
        #let (bad,empty) <- IO::arrayvlptx_new i32 1i32;
        #let _ <- IO::device_free empty;
        #let valid = bool_and device_ok (bool_and context_ok (bool_and module_ok function_ok));
        #let valid = bool_and valid (i32_eq bad 2i32);
        #let _ <- IO::sys_exit (#if valid { 37i32 } #else { 1i32 }); ()
    }"#;
    let mut failure_package = package(failure_source);
    failure_package.manifest.native_link_mode = NativeLinkMode::LibcStart;
    failure_package.manifest.native_libraries = vec!["cuda".into()];
    failure_package
        .manifest
        .native_library_sonames
        .insert("cuda".into(), "libsourcecuda.so".into());
    let path = dir.join("driver-failures");
    crate::emit_package(&failure_package, &path).unwrap();
    let result = command_output(
        Command::new(&path)
            .env("LD_LIBRARY_PATH", &dir)
            .env("NECO_MOCK_CUDA_ALLOCATION_FAILURE", "1"),
    );
    assert_eq!(result.status.code(), Some(37), "{result:?}");
    assert_eq!(result.stdout, b"D");
    assert!(result.stderr.is_empty());
    for (ty, first, second, zero, equal_first, equal_second) in [
        (
            "i32",
            "0x12345625i32",
            "0x76543210i32",
            "0i32",
            "i32_eq x 0x12345625i32",
            "i32_eq y 0x76543210i32",
        ),
        (
            "i64",
            "0x1234567812345625i64",
            "0x2345678912345610i64",
            "0i64",
            "i64_eq x 0x1234567812345625i64",
            "i64_eq y 0x2345678912345610i64",
        ),
        (
            "f32",
            "f32_from_bits_i32 0x12345625i32",
            "f32_from_bits_i32 0x23456710i32",
            "0.0f32",
            "i32_eq (i32_bits_from_f32 x) 0x12345625i32",
            "i32_eq (i32_bits_from_f32 y) 0x23456710i32",
        ),
        (
            "u8",
            "37u8",
            "123u8",
            "0u8",
            "u8_eq x 37u8",
            "u8_eq y 123u8",
        ),
    ] {
        let source = format!("#fn run : i32 #with IO {{
            #let (status, device) <- IO::arrayvlptx_new {ty} 2i32;
            #let host = arrayvl_new {ty} 2i32; #let host = array_set host 0i32 ({first}); #let host = array_set host 1i32 ({second});
            #let (host, device, status) <- IO::arrayvl_to_ptx host device 2i32;
            #let host = array_set host 0i32 {zero}; #let host = array_set host 1i32 {zero};
            #let (device, host, status) <- IO::arrayvl_from_ptx device host 2i32; #let _ : () <- IO::device_free device;
            #let (host, x) = array_get host 0i32; #let (host, y) = array_get host 1i32; array_free host;
            #if bool_and ({equal_first}) ({equal_second}) {{ 37i32 }} #else {{ 1i32 }}
        }}");
        for global in [false, true] {
            let module = if global {
                let source = source.replace(
                    &format!("#let host = arrayvl_new {ty} 2i32;"),
                    "#let host = seed;",
                );
                let source = format!(
                    "#use source_ssa::seed; #fn seed : ArrayVL {ty} {{ arrayvl_new {ty} 2i32 }} {source}"
                );
                let packages = [package(&source)];
                let symbols = crate::lowering::symbol::SymbolTable::build(&packages);
                let mut declarations =
                    crate::lowering::source_context::SourceDeclarations::collect(
                        &packages, &symbols,
                    )
                    .unwrap();
                declarations
                    .prepare_package_initialization(&packages[0], &symbols)
                    .unwrap();
                declarations
                    .validate()
                    .map(ValidatedSource)
                    .unwrap()
                    .lower_to_ssa("run")
                    .unwrap()
            } else {
                lower(&source).unwrap()
            };
            c::verify_owned(&module.module).unwrap();
            if global {
                assert!(
                    module
                        .module
                        .functions
                        .iter()
                        .flat_map(|f| &f.blocks)
                        .flat_map(|b| &b.instructions)
                        .filter(|i| matches!(i.operation, c::Operation::ProcessCuda { .. }))
                        .count()
                        >= 2
                );
            }

            let token = c::verify(&module.module).unwrap();
            let image = crate::codegen::common_ir::image(
                &token,
                module.entry,
                &module.data,
                crate::codegen::EntryAbi::LibcMain,
            )
            .unwrap();
            let bytes = crate::native_linker::emit_linux_x86_64_libc_start_executable(
                &image,
                &["libsourcecuda.so".into()],
            )
            .unwrap();
            let path = dir.join(format!("transfer-{ty}-{global}"));
            std::fs::write(&path, bytes).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            let output = command_output(Command::new(&path).env("LD_LIBRARY_PATH", &dir));
            assert_eq!(output.status.code(), Some(37), "{ty}: {output:?}");
            assert_eq!(output.stdout, b"AFD");
        }
    }
    for (name, request, failed, exit) in [
        ("roundtrip", 2, false, Some(37)),
        ("short", 1, false, Some(37)),
        ("zero", 0, false, Some(37)),
        ("driver-error", 2, true, Some(37)),
        ("negative", -1, false, None),
        ("host-bounds", 3, false, None),
    ] {
        let expected_status = if failed { 9 } else { 0 };
        let expected_value = if request > 0 && !failed { 37 } else { 0 };
        let source = format!("#use source_ssa::seed; #fn seed : ArrayVL i32 {{ arrayvl_new i32 2i32 }}
            #entrypoint main; #fn main : () #with IO {{
                #let (status, device) <- IO::arrayvlptx_new i32 2i32;
                #let host = array_set seed 0i32 37i32;
                #let (host, device, send) <- IO::arrayvl_to_ptx host device {request}i32;
                #let host = array_set host 0i32 0i32;
                #let (device, host, receive) <- IO::arrayvl_from_ptx device host {request}i32;
                #let _ : () <- IO::device_free device;
                #let (host,n) = array_get host 0i32; array_free host;
                #let ok = bool_and (i32_eq send {expected_status}i32) (i32_eq receive {expected_status}i32);
                #let ok = bool_and ok (i32_eq n {expected_value}i32);
                #let _ : () <- IO::sys_exit (#if ok {{ 37i32 }} #else {{ 1i32 }}); ()
            }}");
        let mut p = package(&source);
        p.manifest.native_link_mode = NativeLinkMode::LibcStart;
        p.manifest.native_libraries = vec!["cuda".into()];
        p.manifest
            .native_library_sonames
            .insert("cuda".into(), "libsourcecuda.so".into());
        let output = dir.join(format!("global-{name}-driver"));
        crate::emit_package(&p, &output).unwrap_or_else(|e| panic!("driver {name}: {e}"));
        let new = std::fs::read(output).unwrap();
        let mut records = Vec::new();
        {
            let (backend, bytes) = ("checked", new);
            let path = dir.join(format!("global-{name}-{backend}"));
            std::fs::write(&path, bytes).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            let mut command = Command::new(&path);
            command.env("LD_LIBRARY_PATH", &dir);
            if failed {
                command.env("NECO_MOCK_CUDA_TRANSFER_FAILURE", "1");
            }
            let output = command_output(&mut command);
            assert_eq!(output.status.code(), exit, "{name} {backend}: {output:?}");
            if exit.is_none() {
                assert_eq!(output.status.signal(), Some(4));
                assert_eq!(output.stdout, b"A");
            } else {
                assert_eq!(output.stdout, b"AFD");
            }
            assert!(output.stderr.is_empty());
            records.push((output.status, output.stdout, output.stderr));
        }
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[ignore = "requires CUDA Driver and a working GPU"]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_ssa_cuda_typed_launch_runs_on_gpu() {
    use std::{os::unix::fs::PermissionsExt, process::Command};
    assert_eq!(std::env::var("NECO_RS_TEST_CUDA").as_deref(), Ok("1"));
    let source = r#"#fn kernel : (view : DeviceView i32) -> (increment : i32) -> DeviceView i32 #with PTX {
            #let (view, n) <- device_get view 0i32;
            #let view <- device_set view 0i32 (i32_add n increment);
            view
        }
        #compile_ptx kernel #to blob;
        #fn run : i32 #with IO {
            #let init : i32 <- IO::cu_init 0i32;
            #let (status, dev) <- IO::cu_device_get 0i32;
            #let (status, ctx) <- IO::cu_ctx_create_v2 0i32 dev;
            #let (status, device) <- IO::arrayvlptx_new i32 1i32;
            #let host = arrayvl_new i32 1i32; #let host = array_set host 0i32 32i32;
            #let (host, device, status) <- IO::arrayvl_to_ptx host device 1i32;
            #let ((device, increment), status) <- IO::cu_launch_typed kernel (device, 5i32) 1i32 1i32 1i32 1i32 1i32 1i32;
            #let (device, host, status) <- IO::arrayvl_from_ptx device host 1i32;
            #let _ : () <- IO::device_free device;
            #let (host, n) = array_get host 0i32; array_free host;
            #let status : i32 <- IO::cu_ctx_destroy_v2 ctx;
            #if bool_and (i32_eq init 0i32) (i32_eq increment 5i32) { n } #else { 1i32 }
        }"#;
    let wrapped = format!("#struct Transfer : Type[0] {{ host : ArrayVL i32, device : ArrayVLPTX i32, }}
        #fn relay : (p : Transfer) -> (n : i32) -> Transfer {{
            #if i32_eq n 0i32 {{ p }} #else {{ relay p (i32_sub n 1i32) }}
        }} {}", source.replace(
            "#let (host, device, status) <- IO::arrayvl_to_ptx host device 1i32;",
            "#let Transfer { host = host, device = device } = relay (Transfer { host = host, device = device }) 3i32; #let (host, device, status) <- IO::arrayvl_to_ptx host device 1i32;"
        ));
    for source in [source, wrapped.as_str()] {
        for global in [false, true] {
            let module = if global {
                let source =
                    source.replace("#let host = arrayvl_new i32 1i32;", "#let host = seed;");
                let source = format!(
                    "#use source_ssa::seed; #fn seed : ArrayVL i32 {{ arrayvl_new i32 1i32 }} {source}"
                );
                let packages = [package(&source)];
                let symbols = crate::lowering::symbol::SymbolTable::build(&packages);
                let mut declarations =
                    crate::lowering::source_context::SourceDeclarations::collect(
                        &packages, &symbols,
                    )
                    .unwrap();
                declarations
                    .prepare_package_initialization(&packages[0], &symbols)
                    .unwrap();
                declarations
                    .validate()
                    .map(ValidatedSource)
                    .unwrap()
                    .lower_to_ssa("run")
                    .unwrap()
            } else {
                lower(source).unwrap()
            };
            c::verify_owned(&module.module).unwrap();
            let token = c::verify(&module.module).unwrap();
            let image = crate::codegen::common_ir::image(
                &token,
                module.entry,
                &module.data,
                crate::codegen::EntryAbi::LibcMain,
            )
            .unwrap();
            let bytes = crate::native_linker::emit_linux_x86_64_libc_start_executable(
                &image,
                &["libcuda.so.1".into()],
            )
            .unwrap();
            let dir = std::env::temp_dir().join(format!(
                "source-ssa-real-cuda-{}-{}-{}",
                global,
                std::process::id(),
                std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .unwrap()
                    .as_nanos()
            ));
            std::fs::create_dir(&dir).unwrap();
            let path = dir.join("run");
            std::fs::write(&path, bytes).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            let output = command_output(&mut Command::new(&path));
            assert_eq!(output.status.code(), Some(37), "{output:?}");
            assert!(output.stdout.is_empty());
            assert!(output.stderr.is_empty());
            std::fs::remove_dir_all(dir).unwrap();
        }
    }
}

#[test]
fn concrete_io_cuda_and_nested_inspection_contracts_reject_tampering() {
    let mut module = c::Module::default();
    let byte = module.intern_type(c::Type::U8);
    let int = module.intern_type(c::Type::I32);
    let bytes = module.intern_type(c::Type::StaticBytes);
    let host = module.intern_type(c::Type::Resource {
        kind: c::ResourceKind::ArrayVl,
        arguments: vec![byte],
    });
    let device = module.intern_type(c::Type::Resource {
        kind: c::ResourceKind::ArrayVlPtx,
        arguments: vec![byte],
    });
    assert!(
        module
            .owned_io_intrinsic(c::IoIntrinsic::Read, Some(bytes))
            .is_none()
    );
    assert!(
        module
            .owned_cuda_intrinsic(c::CudaIntrinsic::ToDevice, Some(device), Some(int))
            .is_none()
    );
    let io = module
        .owned_io_intrinsic(c::IoIntrinsic::Read, Some(host))
        .unwrap();
    let cuda = module
        .owned_cuda_intrinsic(c::CudaIntrinsic::ToDevice, Some(device), Some(host))
        .unwrap();
    c::verify(&module).unwrap();
    c::verify_owned(&module).unwrap();
    for id in [io, cuda] {
        let mut changed = module.clone();
        changed.intrinsics[id.0].effects.may_trap = false;
        assert!(c::verify(&changed).is_err());
        assert!(c::verify_owned(&changed).is_err());
        let mut changed = module.clone();
        changed.intrinsics[id.0].targets = vec![c::Target::Ptx];
        assert!(c::verify(&changed).is_err());
        let mut changed = module.clone();
        changed.intrinsics[id.0].signature.result = int;
        assert!(c::verify(&changed).is_err());
    }
    let source = "#type Inner : Type[0] { inner : i32 -> Inner, other : Inner, } #type Outer : Type[0] { outer : Inner -> Outer, } #fn choose : (b : bool) -> Outer { #if b { Outer::outer (Inner::inner 37i32) } #else { Outer::outer Inner::other } } #fn run : i32 { #match choose true { Outer::outer Inner::inner n => n, _ => 0i32, } }";
    let mut prepared = lower(source).unwrap();
    let operation = prepared
        .module
        .functions
        .iter_mut()
        .flat_map(|f| &mut f.blocks)
        .flat_map(|b| &mut b.instructions)
        .find_map(|i| match &mut i.operation {
            c::Operation::VariantTagAt { path, .. } if !path.is_empty() => Some(path),
            _ => None,
        })
        .unwrap();
    operation[0].field = usize::MAX;
    assert!(c::verify(&prepared.module).is_err());
}
