use super::*;
use crate::codegen::{AddressTarget, CODE_VIRTUAL_ADDRESS, ExternalCall, emit_address};

fn image(code: Vec<u8>) -> ProgramImage {
    ProgramImage {
        code,
        data: Vec::new(),
        requires_argv: false,
        external_calls: Vec::new(),
        code_virtual_address: CODE_VIRTUAL_ADDRESS,
        relocations: Vec::new(),
    }
}

fn call(image: &mut ProgramImage, symbol: &'static str) {
    image.external_calls.push(ExternalCall {
        offset: image.code.len(),
        symbol,
    });
    image.code.extend_from_slice(&[0xe8, 0, 0, 0, 0]);
}

#[test]
fn final_emitters_reject_invalid_symbolic_address_patches() {
    for abi in [
        crate::codegen::EntryAbi::KernelStart,
        crate::codegen::EntryAbi::LibcMain,
    ] {
        let mut p = image(vec![0; 8]);
        p.relocations.push(crate::codegen::ImageRelocation {
            offset: 0,
            target: AddressTarget::Data(0),
        });
        let err = match abi {
            crate::codegen::EntryAbi::KernelStart => {
                crate::codegen::common_ir::kernel_executable(p).map(|_| ())
            }
            crate::codegen::EntryAbi::LibcMain => {
                emit_linux_x86_64_libc_start_executable(&p, &[]).map(|_| ())
            }
        }
        .unwrap_err();
        assert!(err.to_string().contains("outside available"));
    }
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
mod linux {
    use super::*;
    use crate::codegen::EntryAbi;
    use crate::compiler_pipeline::lower_package_to_ssa;
    use crate::tests::codegen_cli::source_image;
    use neco_rs_parser::{ParsedRoot, parse_root};
    use std::fs;
    use std::path::{Path, PathBuf};
    use std::process::{Command, Output};
    use std::sync::Mutex;
    use std::sync::atomic::{AtomicU64, Ordering};

    static SERIAL: Mutex<()> = Mutex::new(());
    static COUNTER: AtomicU64 = AtomicU64::new(0);
    struct Temp(PathBuf);
    impl Temp {
        fn new() -> Self {
            let path = std::env::temp_dir().join(format!(
                "neco-native-libc-{}-{}",
                std::process::id(),
                COUNTER.fetch_add(1, Ordering::Relaxed)
            ));
            fs::create_dir(&path).unwrap();
            Self(path)
        }
        fn write_image(&self, name: &str, image: &ProgramImage, sonames: &[String]) -> PathBuf {
            let path = self.0.join(name);
            let bytes = emit_linux_x86_64_libc_start_executable(image, sonames).unwrap();
            fs::write(&path, bytes).unwrap();
            crate::cli::set_output_executable(&path).unwrap();
            path
        }
    }
    impl Drop for Temp {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }
    fn run(path: &Path, args: &[&str]) -> Output {
        run_env(path, args, &[])
    }
    fn run_env(path: &Path, args: &[&str], environment: &[(&str, &str)]) -> Output {
        for _ in 0..20 {
            match Command::new(path)
                .args(args)
                .env("LD_LIBRARY_PATH", path.parent().unwrap())
                .envs(environment.iter().copied())
                .output()
            {
                Ok(output) => return output,
                Err(error) if error.raw_os_error() == Some(26) => {
                    std::thread::sleep(std::time::Duration::from_millis(10))
                }
                Err(error) => panic!("run generated image: {error}"),
            }
        }
        panic!("executable stayed busy");
    }
    fn fixture(name: &str) -> ProgramImage {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("../../tests/testcases")
            .join(name);
        let ParsedRoot::Package(package) = parse_root(root).unwrap() else {
            panic!("package");
        };
        source_image(&lower_package_to_ssa(&package).unwrap(), EntryAbi::LibcMain)
    }
    fn mov_rax(code: &mut Vec<u8>, value: u64) {
        code.extend_from_slice(&[0x48, 0xb8]);
        code.extend_from_slice(&value.to_le_bytes());
    }

    fn inline_image(source: &str) -> ProgramImage {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("../../tests/testcases/libc-start-hello");
        let ParsedRoot::Package(mut package) = parse_root(root).unwrap() else {
            panic!("package");
        };
        package.source_files[0].replace_source(source).unwrap();
        source_image(&lower_package_to_ssa(&package).unwrap(), EntryAbi::LibcMain)
    }

    // Parse/lower a small public-language program; enlarge artifacts and code at
    // the image boundary rather than feeding a giant source file to the parser.
    #[test]
    fn both_startups_execute_relocated_static_data_and_argv_beyond_old_boundaries() {
        use crate::core_ir as c;
        let _guard = SERIAL.lock().unwrap_or_else(|error| error.into_inner());
        let temp = Temp::new();
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("../../tests/testcases/libc-start-hello");
        let ParsedRoot::Package(mut package) = parse_root(root).unwrap() else {
            panic!("package");
        };
        package.source_files[0]
            .replace_source(
                r#"
            #fn kernel : (view : DeviceView i32) -> DeviceView i32 #with PTX { view }
            #compile_ptx kernel #to ptx;
            #entrypoint main;
            #fn main : () #with IO {
                #let stdout <- IO::stdout;
                #let _ <- IO::sys_write stdout "layout|" 7i32;
                #let argc <- IO::argc ();
                #if std_core::primitive::i32::i32_eq argc 3i32 {} #else {
                    #let _ <- IO::sys_exit 99i32;
                    ()
                };
                #let s <- IO::arg 1i32;
                #let (s, n) = std_core::string::string_len s;
                #let bytes = std_core::string::string_as_arrayvl s;
                #let (bytes, _) <- IO::sys_write stdout bytes n;
                std_core::primitive::array::array_free bytes;
                #let tail <- IO::arg 2i32;
                #let (tail, byte) = std_core::string::string_get_u8 tail 0i32;
                std_core::string::string_free tail;
                #if std_core::primitive::u8::u8_eq byte 116u8 {} #else {
                    #let _ <- IO::sys_exit 98i32;
                    ()
                };
                #let _ <- IO::sys_write stdout "|sentinel\n" 10i32;
                #let size = std_core::primitive::static_bytes::static_bytes_len ptx;
                #let _ <- IO::sys_write stdout ptx size;
                #let _ <- IO::sys_exit 42i32;
                ()
            }
        "#,
            )
            .unwrap();
        let mut program = lower_package_to_ssa(&package).unwrap();
        let physical_ptx = program.kernels[0].bytes.clone();
        let ptx = physical_ptx.strip_suffix(&[0]).unwrap().to_vec();
        assert!(!ptx.contains(&0));
        let mut data = c::StaticData::default();
        data.insert(vec![b'x'; 0x1000001]).unwrap();
        let ids = program
            .data
            .entries()
            .iter()
            .map(|bytes| data.insert(bytes.clone()).unwrap())
            .collect::<Vec<_>>();
        for instruction in program
            .module
            .functions
            .iter_mut()
            .flat_map(|f| &mut f.blocks)
            .flat_map(|b| &mut b.instructions)
        {
            if let c::Operation::StaticData(id) = &mut instruction.operation {
                *id = ids[id.0];
            }
        }
        program.data = data;
        let long = "a".repeat(8192);
        for abi in [EntryAbi::KernelStart, EntryAbi::LibcMain] {
            let mut image = source_image(&program, abi);
            // Cross the old data start even before libc startup/import stubs.
            image.code.resize(0xbff001, 0x90);
            let encode = |image: ProgramImage| match abi {
                EntryAbi::KernelStart => crate::codegen::common_ir::kernel_executable(image)
                    .unwrap()
                    .to_bytes()
                    .unwrap(),
                EntryAbi::LibcMain => emit_linux_x86_64_libc_start_executable(&image, &[]).unwrap(),
            };
            let bytes = encode(image);
            assert_eq!(
                bytes,
                encode({
                    let mut image = source_image(&program, abi);
                    image.code.resize(0xbff001, 0x90);
                    image
                })
            );
            // Independently read PT_LOADs: addresses, offsets, page congruence,
            // permissions and mapped page ranges, including dynamic metadata.
            let u64_at = |at: usize| u64::from_le_bytes(bytes[at..at + 8].try_into().unwrap());
            let phoff = u64_at(32) as usize;
            let count = u16::from_le_bytes(bytes[56..58].try_into().unwrap()) as usize;
            let mut ranges = Vec::new();
            let mut code_end = 0;
            let mut data_end = 0;
            for n in 0..count {
                let at = phoff + n * 56;
                if u32::from_le_bytes(bytes[at..at + 4].try_into().unwrap()) != 1 {
                    continue;
                }
                let flags = u32::from_le_bytes(bytes[at + 4..at + 8].try_into().unwrap());
                let offset = u64_at(at + 8);
                let address = u64_at(at + 16);
                let filesz = u64_at(at + 32);
                let memsz = u64_at(at + 40);
                assert_eq!(address % 4096, offset % 4096);
                assert!(filesz <= memsz && offset + filesz <= bytes.len() as u64);
                assert!(matches!(flags, 4..=6));
                ranges.push((address & !4095, (address + memsz + 4095) & !4095));
                if address == CODE_VIRTUAL_ADDRESS {
                    assert_eq!(flags, 5);
                    code_end = address + memsz;
                }
                if memsz
                    == program
                        .data
                        .entries()
                        .iter()
                        .map(|bytes| bytes.len() as u64 + 1)
                        .sum::<u64>()
                {
                    assert_eq!(flags, 4);
                    assert!(address >= code_end);
                    data_end = address + memsz;
                    assert!(
                        bytes[offset as usize..(offset + filesz) as usize]
                            .windows(7)
                            .any(|w| w == b"layout|")
                    );
                }
                if memsz == 24 {
                    assert_eq!(flags, 6);
                    assert!(address >= data_end);
                    assert!(address > 0x2000000);
                }
            }
            ranges.sort();
            assert!(ranges.windows(2).all(|r| r[0].1 <= r[1].0));
            assert!(code_end > 0x1000000 && data_end > 0x2000000);
            assert!(bytes.windows(ptx.len() + 1).any(|w| w == physical_ptx));
            let path = temp.0.join("size-layout");
            fs::write(&path, bytes).unwrap();
            crate::cli::set_output_executable(&path).unwrap();
            for arg in ["", "abc", long.as_str()] {
                let actual = run(&path, &[arg, "tail"]);
                assert_eq!(actual.status.code(), Some(42));
                assert_eq!(
                    actual.stdout,
                    [
                        b"layout|".as_slice(),
                        arg.as_bytes(),
                        b"|sentinel\n",
                        ptx.as_slice()
                    ]
                    .concat()
                );
                assert!(actual.stderr.is_empty());
            }
        }
    }

    #[test]
    fn generated_source_preserves_exit_resources_and_traps() {
        let _guard = SERIAL.lock().unwrap_or_else(|error| error.into_inner());
        let temp = Temp::new();
        for (name, status) in [
            ("exit-0", Some(0)),
            ("libc-start-hello", Some(0)),
            ("exit-42", Some(42)),
            ("owned-memory", Some(42)),
            ("panic-basic", Some(101)),
            ("vec-invalid-length", None),
        ] {
            let image = fixture(name);
            let native = temp.write_image("native", &image, &[]);
            let actual = run(&native, &[]);
            assert_eq!(actual.status.code(), status, "{name}");
            use std::os::unix::process::ExitStatusExt;
            if status.is_none() {
                assert_eq!(actual.status.signal(), Some(4), "UD2 must raise SIGILL");
            }
            if name == "libc-start-hello" {
                assert_eq!(actual.stdout, b"Hello from libc start\n");
            }
            if name == "panic-basic" {
                assert_eq!(actual.stderr, b"panic-basic\n");
            }
        }
    }

    #[test]
    fn libc_buffers_flush_and_imports_are_readable_without_link_tools() {
        let _guard = SERIAL.lock().unwrap_or_else(|error| error.into_inner());
        let temp = Temp::new();
        let mut image = image(vec![0x55]); // push rbp, align calls
        image.data = b"native libc hello\0".to_vec();
        image.code.extend_from_slice(&[0x48, 0xbf]);
        emit_address(
            &mut image.code,
            &mut image.relocations,
            AddressTarget::Data(0),
        );
        call(&mut image, "puts");
        image
            .code
            .extend_from_slice(&[0xb8, 42, 0, 0, 0, 0x5d, 0xc3]);
        let path = temp.write_image("hello", &image, &[]);
        let output = run(&path, &[]);
        assert_eq!(output.status.code(), Some(42));
        assert_eq!(output.stdout, b"native libc hello\n");
        assert!(output.stderr.is_empty());
        let read = Command::new("readelf")
            .args(["-W", "-h", "-l", "-d", "-r", "--dyn-syms"])
            .arg(path)
            .output()
            .unwrap();
        assert!(read.status.success());
        assert!(read.stderr.is_empty());
        let text = String::from_utf8(read.stdout).unwrap();
        assert!(text.contains("/lib64/ld-linux-x86-64.so.2"));
        assert!(text.contains("libc.so.6"));
        assert!(text.contains("__libc_start_main"));
        assert!(text.contains("puts"));
        assert_eq!(text.matches("R_X86_64_GLOB_DAT").count(), 2);
        assert!(!text.contains("TEXTREL"));
    }

    #[test]
    fn argv_and_large_data_use_final_addresses() {
        let _guard = SERIAL.lock().unwrap_or_else(|error| error.into_inner());
        let temp = Temp::new();
        let image = fixture("cli-args");
        assert!(image.requires_argv);
        let native = temp.write_image("native", &image, &[]);
        let long = "x".repeat(8192);
        for (args, status, signal) in [
            (vec![], Some(101), None),
            (vec![""], Some(101), None),
            // Failed open now has no descriptor to read; the fixture exits 101.
            (vec!["one", "two"], Some(101), None),
            (vec![long.as_str(), "tail"], Some(101), None),
        ] {
            let actual = run(&native, &args);
            use std::os::unix::process::ExitStatusExt;
            assert_eq!(actual.status.code(), status);
            assert_eq!(actual.status.signal(), signal);
            assert!(actual.stdout.is_empty());
            assert!(actual.stderr.is_empty());
        }
        let input_file = temp.0.join("input");
        fs::write(&input_file, b"argv file\n").unwrap();
        let args = [input_file.to_str().unwrap(), "12"];
        let actual = run(&native, &args);
        assert_eq!(actual.status.code(), Some(99));
        assert_eq!(actual.stdout, b"argv file\n");

        let arg_copy = inline_image(
            r#"
            #entrypoint main;
            #fn main : () #with IO {
                #let s <- IO::arg 1i32;
                #let (s, n) = std_core::string::string_len s;
                std_core::string::string_free s;
                #let _ <- IO::sys_exit n;
                ()
            }
        "#,
        );
        let copy_path = temp.write_image("arg-copy", &arg_copy, &[]);
        for arg in ["", "abc", long.as_str()] {
            assert_eq!(
                run(&copy_path, &[arg, "tail"]).status.code(),
                Some((arg.len() % 256) as i32)
            );
        }

        dso(&temp);
        let mut argv = super::image(vec![0x55]);
        call(&mut argv, "probe_args");
        argv.code.extend_from_slice(&[0x5d, 0xc3]);
        let argv_path = temp.write_image("argc", &argv, &["libnative-probe.so".into()]);
        for args in [
            vec![],
            vec![""],
            vec!["abc", "def"],
            vec![long.as_str(), "tail"],
        ] {
            let output = run(&argv_path, &args);
            assert_eq!(output.status.code(), Some((args.len() + 1) as i32));
            let mut expected = b"C".to_vec();
            for arg in args {
                expected.extend_from_slice(arg.as_bytes());
                expected.push(b'|');
            }
            expected.push(b'D');
            assert_eq!(output.stdout, expected);
        }
        let mut large = super::image(vec![0xb8, 42, 0, 0, 0, 0xc3]);
        large.data = vec![b'x'; 0x1001000]; // exceeds the old fixed data/argv capacity
        let path = temp.write_image("large", &large, &[]);
        assert_eq!(run(&path, &[]).status.code(), Some(42));
    }

    fn dso(temp: &Temp) {
        // The development C toolchain makes only the test DSO, never the Felis executable.
        let source = temp.0.join("probe.c");
        fs::write(&source, r#"
            #include <unistd.h>
            #include <stdlib.h>
            #include <stdint.h>
            #include <string.h>
            static void at_end(void) { write(1, "E", 1); }
            __attribute__((constructor)) static void init(void) { write(1, "C", 1); }
            __attribute__((destructor)) static void fini(void) { write(1, "D", 1); }
            int marker(void) { write(1, "A", 1); return atexit(at_end); }
            long probe_i_body(long a,long b,long c,long d,long e,long f,long g,long h) {
                return a+2*b+3*c+4*d+5*e+6*f+7*g+8*h;
            }
            __attribute__((naked)) long probe_i(long a,long b,long c,long d,long e,long f,long g,long h) {
                __asm__("mov %rsp,%rax; and $15,%eax; cmp $8,%eax; jne 1f; jmp probe_i_body; 1: mov $99,%eax; ret");
            }
            double probe_d(double a,double b,double c,double d,double e,double f,double g,double h,double i,double j) {
                return a+b+c+d+e+f+g+h+i+j;
            }
            float probe_f(float x) { return x + 1.25f; }
            int probe_args(int argc, char **argv, char **envp) {
                if (argc < 1 || argv[argc] || envp != argv + argc + 1) return 99;
                for (int i=1; i<argc; ++i) { write(1, argv[i], strlen(argv[i])); write(1, "|", 1); }
                return argc;
            }
            int cuMemAlloc_v2(uint64_t *out, size_t size) {
                *out = (uint64_t)malloc(size); write(1, "M", 1); return *out ? 0 : 2;
            }
            int cuMemFree_v2(uint64_t ptr) { free((void *)ptr); write(1, "F", 1); return 0; }
        "#).unwrap();
        let result = Command::new("cc")
            .args(["-shared", "-fPIC", "-O2", "-Wl,-soname,libnative-probe.so"])
            .arg(source)
            .arg("-o")
            .arg(temp.0.join("libnative-probe.so"))
            .output()
            .unwrap();
        assert!(
            result.status.success(),
            "{}",
            String::from_utf8_lossy(&result.stderr)
        );
    }

    #[test]
    fn trampoline_preserves_integer_float_stack_return_and_dso_lifecycle() {
        let _guard = SERIAL.lock().unwrap_or_else(|error| error.into_inner());
        let temp = Temp::new();
        dso(&temp);
        let mut image = image(vec![0x55, 0x48, 0x89, 0xe5, 0x53, 0x48, 0x83, 0xec, 8]);
        image.code.extend_from_slice(&[0xbb, 42, 0, 0, 0]); // callee-saved rbx sentinel
        call(&mut image, "marker");
        let mut failures = Vec::new();
        fn check(code: &mut Vec<u8>, failures: &mut Vec<usize>, expected: u32) {
            code.push(0x3d);
            code.extend_from_slice(&expected.to_le_bytes());
            code.extend_from_slice(&[0x0f, 0x85]);
            failures.push(code.len());
            code.extend_from_slice(&[0; 4]);
        }
        check(&mut image.code, &mut failures, 0);
        for _ in 0..2 {
            for (op, n) in [
                (vec![0xbf], 1u32),
                (vec![0xbe], 2),
                (vec![0xba], 3),
                (vec![0xb9], 4),
                (vec![0x41, 0xb8], 5),
                (vec![0x41, 0xb9], 6),
            ] {
                image.code.extend_from_slice(&op);
                image.code.extend_from_slice(&n.to_le_bytes());
            }
            image.code.extend_from_slice(&[0x6a, 8, 0x6a, 7]);
            call(&mut image, "probe_i");
            image.code.extend_from_slice(&[0x48, 0x83, 0xc4, 16]);
            check(&mut image.code, &mut failures, 204);
        }
        for n in 0..8u8 {
            mov_rax(&mut image.code, f64::from(n + 1).to_bits());
            image
                .code
                .extend_from_slice(&[0x66, 0x48, 0x0f, 0x6e, 0xc0 + n * 8]);
        }
        for n in [10f64, 9f64] {
            mov_rax(&mut image.code, n.to_bits());
            image.code.push(0x50);
        }
        call(&mut image, "probe_d");
        image
            .code
            .extend_from_slice(&[0x48, 0x83, 0xc4, 16, 0xf2, 0x0f, 0x2c, 0xc0]);
        check(&mut image.code, &mut failures, 55);
        image.code.push(0xb8);
        image
            .code
            .extend_from_slice(&2.5f32.to_bits().to_le_bytes());
        image.code.extend_from_slice(&[0x66, 0x0f, 0x6e, 0xc0]);
        call(&mut image, "probe_f");
        image.code.extend_from_slice(&[0x66, 0x0f, 0x7e, 0xc0]);
        check(&mut image.code, &mut failures, 3.75f32.to_bits());
        image.code.extend_from_slice(&[0x89, 0xd8]);
        check(&mut image.code, &mut failures, 42);
        image.code.extend_from_slice(&[0xb8, 42, 0, 0, 0, 0xeb, 5]);
        let fail = image.code.len();
        image
            .code
            .extend_from_slice(&[0xb8, 99, 0, 0, 0, 0x48, 0x83, 0xc4, 8, 0x5b, 0x5d, 0xc3]);
        for offset in failures {
            image.code[offset..offset + 4]
                .copy_from_slice(&((fail as i32) - (offset + 4) as i32).to_le_bytes());
        }
        let path = temp.write_image("abi", &image, &["libnative-probe.so".into()]);
        let output = run(&path, &[]);
        assert_eq!(
            output.status.code(),
            Some(42),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        assert_eq!(output.stdout, b"CAED");
        assert!(output.stderr.is_empty());
    }

    #[test]
    fn libc_exit_runs_finalizers_but_runtime_syscall_exit_keeps_existing_behavior() {
        let _guard = SERIAL.lock().unwrap_or_else(|error| error.into_inner());
        let temp = Temp::new();
        dso(&temp);
        for syscall in [false, true] {
            let mut image = image(vec![0x55]);
            call(&mut image, "marker");
            image.code.extend_from_slice(&[0xbf, 101, 0, 0, 0]);
            if syscall {
                image
                    .code
                    .extend_from_slice(&[0xb8, 60, 0, 0, 0, 0x0f, 0x05]);
            } else {
                call(&mut image, "exit");
            }
            let path = temp.write_image("exit", &image, &["libnative-probe.so".into()]);
            let output = run(&path, &[]);
            assert_eq!(output.status.code(), Some(101));
            assert_eq!(
                output.stdout,
                if syscall {
                    b"CA".as_slice()
                } else {
                    b"CAED".as_slice()
                }
            );
        }
    }

    #[test]
    fn source_device_owner_cleanup_runs_with_mock_driver_without_gpu() {
        let _guard = SERIAL.lock().unwrap_or_else(|error| error.into_inner());
        let temp = Temp::new();
        dso(&temp);
        let image = inline_image(
            r#"
            #entrypoint main;
            #fn main : () #with IO {
                #let (status, device) <- IO::arrayvlptx_new i32 1i32;
                #let _ <- IO::device_free device;
                #let _ <- IO::sys_exit 42i32;
                ()
            }
        "#,
        );
        let path = temp.write_image("device", &image, &["libnative-probe.so".into()]);
        let output = run(&path, &[]);
        assert_eq!(
            output.status.code(),
            Some(42),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        assert_eq!(output.stdout, b"CMFD");
    }

    #[test]
    fn startup_passes_glibc_register_and_stack_contract() {
        let _guard = SERIAL.lock().unwrap_or_else(|error| error.into_inner());
        let temp = Temp::new();
        let source = temp.0.join("start.c");
        fs::write(
            &source,
            r#"
            #define _GNU_SOURCE
            #include <dlfcn.h>
            #include <stdint.h>
            #include <string.h>
            #include <unistd.h>
            typedef int (*main_fn)(int,char**,char**);
            typedef void (*fini_fn)(void);
            typedef int (*start_fn)(main_fn,int,char**,fini_fn,fini_fn,fini_fn,void*);
            int __libc_start_main(main_fn main, int argc, char **argv,
                fini_fn init, fini_fn fini, fini_fn rtld_fini, void *stack_end) {
                uintptr_t stack = (uintptr_t)stack_end;
                if ((uintptr_t)main != 0x401000 || argc != 3 || argv[argc] != 0
                    || strcmp(argv[1], "") || strcmp(argv[2], "tail")
                    || init || fini || !rtld_fini || (stack & 15) != 8
                    || stack >= (uintptr_t)argv || (uintptr_t)argv-stack > 32) {
                    write(2, "bad startup contract", 20); _exit(99);
                }
                start_fn next = (start_fn)dlsym(RTLD_NEXT, "__libc_start_main");
                if (!next) _exit(98);
                return next(main, argc, argv, init, fini, rtld_fini, stack_end);
            }
        "#,
        )
        .unwrap();
        let library = temp.0.join("libstart-probe.so");
        let result = Command::new("cc")
            .args(["-shared", "-fPIC", "-O2"])
            .arg(source)
            .arg("-o")
            .arg(&library)
            .arg("-ldl")
            .output()
            .unwrap();
        assert!(
            result.status.success(),
            "{}",
            String::from_utf8_lossy(&result.stderr)
        );
        let path = temp.write_image("startup", &image(vec![0xb8, 42, 0, 0, 0, 0xc3]), &[]);
        let output = run_env(
            &path,
            &["", "tail"],
            &[("LD_PRELOAD", library.to_str().unwrap())],
        );
        assert_eq!(
            output.status.code(),
            Some(42),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        assert!(output.stderr.is_empty());
    }
}
