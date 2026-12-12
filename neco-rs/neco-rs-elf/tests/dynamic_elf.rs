use neco_rs_elf::{DynamicElf64Executable, DynamicError, DynamicLoadSegment, SegmentFlags};

const CODE: u64 = 0x401000;
const DATA: u64 = 0x1000000;
const BSS: u64 = 0x2000000;
const META: u64 = 0x3000000;
const INTERP: &str = "/lib64/ld-linux-x86-64.so.2";
fn segment(
    address: u64,
    flags: SegmentFlags,
    data: Vec<u8>,
    memory_size: u64,
) -> DynamicLoadSegment {
    DynamicLoadSegment {
        virtual_address: address,
        flags,
        data,
        memory_size,
    }
}
fn exit_code(status: u8) -> Vec<u8> {
    vec![0xb8, 60, 0, 0, 0, 0xbf, status, 0, 0, 0, 0x0f, 0x05]
}
fn basic() -> DynamicElf64Executable {
    let mut elf = DynamicElf64Executable::new(CODE, META, INTERP);
    let code = exit_code(42);
    elf.load_segments.push(segment(
        CODE,
        SegmentFlags::READ_EXECUTE,
        code.clone(),
        code.len() as u64,
    ));
    elf
}

// This reader follows file headers and linked section tables, independent of
// writer layout constants and internal Plan. All accesses are bounds checked.
struct View<'a>(&'a [u8]);
impl View<'_> {
    fn u16(&self, at: usize) -> u16 {
        u16::from_le_bytes(self.0[at..at + 2].try_into().unwrap())
    }
    fn u32(&self, at: usize) -> u32 {
        u32::from_le_bytes(self.0[at..at + 4].try_into().unwrap())
    }
    fn u64(&self, at: usize) -> u64 {
        u64::from_le_bytes(self.0[at..at + 8].try_into().unwrap())
    }
    fn phdrs(&self) -> Vec<usize> {
        (0..self.u16(56) as usize)
            .map(|i| self.u64(32) as usize + i * self.u16(54) as usize)
            .collect()
    }
    fn shdrs(&self) -> Vec<usize> {
        (0..self.u16(60) as usize)
            .map(|i| self.u64(40) as usize + i * self.u16(58) as usize)
            .collect()
    }
    fn contents(&self, sh: usize) -> &[u8] {
        let off = self.u64(sh + 24) as usize;
        &self.0[off..off + self.u64(sh + 32) as usize]
    }
    fn cstr<'a>(&self, table: &'a [u8], offset: usize) -> &'a str {
        let rest = &table[offset..];
        let end = rest.iter().position(|b| *b == 0).unwrap();
        std::str::from_utf8(&rest[..end]).unwrap()
    }
    fn section(&self, name: &str) -> usize {
        let sh = self.shdrs();
        let names = self.contents(sh[self.u16(62) as usize]);
        *sh.iter()
            .find(|&&s| self.cstr(names, self.u32(s) as usize) == name)
            .unwrap()
    }
    fn address_offset(&self, address: u64, size: u64) -> usize {
        let p = self
            .phdrs()
            .into_iter()
            .find(|&p| {
                self.u32(p) == 1
                    && address >= self.u64(p + 16)
                    && address.checked_add(size).unwrap() <= self.u64(p + 16) + self.u64(p + 32)
            })
            .unwrap();
        (self.u64(p + 8) + address - self.u64(p + 16)) as usize
    }
}
fn inspect(elf: &DynamicElf64Executable, expected_imports: &[&str], expected_libraries: &[&str]) {
    let bytes = elf.to_bytes().unwrap();
    let v = View(&bytes);
    assert_eq!(&bytes[..7], b"\x7fELF\x02\x01\x01");
    assert_eq!(v.u16(16), 2);
    assert_eq!(v.u16(18), 62);
    assert_eq!(v.u16(52), 64);
    assert_eq!(v.u16(54), 56);
    assert_eq!(v.u16(58), 64);
    assert_eq!(v.u64(24), elf.entry_virtual_address);
    let ph = v.phdrs();
    let mut previous_end = 0;
    for &p in ph.iter().filter(|&&p| v.u32(p) == 1) {
        let (off, addr, filesz, memsz, align) = (
            v.u64(p + 8),
            v.u64(p + 16),
            v.u64(p + 32),
            v.u64(p + 40),
            v.u64(p + 48),
        );
        assert_eq!(align, 4096);
        assert_eq!(off % align, addr % align);
        assert!(filesz <= memsz);
        assert!(off + filesz <= bytes.len() as u64);
        assert!(addr & !4095 >= previous_end);
        previous_end = (addr + memsz + 4095) & !4095;
        assert_ne!(v.u32(p + 4) & 3, 3);
    }
    let interp = *ph.iter().find(|&&p| v.u32(p) == 3).unwrap();
    assert_eq!(v.cstr(&bytes, v.u64(interp + 8) as usize), elf.interpreter);
    let hdr = *ph.iter().find(|&&p| v.u32(p) == 6).unwrap();
    assert_eq!(
        v.address_offset(v.u64(hdr + 16), v.u64(hdr + 32)),
        v.u64(32) as usize
    );
    let stack = *ph.iter().find(|&&p| v.u32(p) == 0x6474e551).unwrap();
    assert_eq!(v.u32(stack + 4), 6);
    let dynsh = v.section(".dynamic");
    let dynamic = *ph.iter().find(|&&p| v.u32(p) == 2).unwrap();
    assert_eq!(v.u64(dynamic + 16), v.u64(dynsh + 16));
    assert_eq!(v.u64(dynamic + 32), v.u64(dynsh + 32));
    let tags: Vec<_> = (0..v.u64(dynsh + 32) as usize / 16)
        .map(|n| {
            let at = v.u64(dynsh + 24) as usize + n * 16;
            (v.u64(at), v.u64(at + 8))
        })
        .collect();
    assert_eq!(tags.last(), Some(&(0, 0)));
    assert!(!tags[..tags.len() - 1].iter().any(|&(t, _)| t == 0));
    let tag = |t| tags.iter().find(|(a, _)| *a == t).unwrap().1;
    assert_eq!(tag(30), 8);
    assert_eq!(tag(0x6ffffffb), 1);
    assert!(!tags.iter().any(|(t, _)| [22, 23, 2].contains(t)));
    let strsh = v.section(".dynstr");
    let strings = v.contents(strsh);
    assert_eq!(strings[0], 0);
    assert_eq!(strings.last(), Some(&0));
    assert_eq!(tag(5), v.u64(strsh + 16));
    assert_eq!(tag(10), strings.len() as u64);
    let libs: Vec<_> = tags
        .iter()
        .filter(|(t, _)| *t == 1)
        .map(|(_, o)| v.cstr(strings, *o as usize))
        .collect();
    assert_eq!(libs, expected_libraries);
    let symsh = v.section(".dynsym");
    let sym = View(v.contents(symsh));
    assert_eq!(&sym.0[..24], &[0; 24]);
    assert_eq!(sym.0.len(), (expected_imports.len() + 1) * 24);
    assert_eq!(tag(6), v.u64(symsh + 16));
    assert_eq!(tag(11), 24);
    assert_eq!(v.u64(symsh + 56), 24);
    assert_eq!(
        v.u32(symsh + 40) as usize,
        v.shdrs().iter().position(|s| *s == strsh).unwrap()
    );
    for (n, name) in expected_imports.iter().enumerate() {
        let at = (n + 1) * 24;
        assert_eq!(v.cstr(strings, sym.u32(at) as usize), *name);
        assert_eq!(sym.0[at + 4], 0x12);
        assert_eq!(sym.0[at + 5], 0);
        assert_eq!(sym.u16(at + 6), 0);
        assert_eq!(sym.u64(at + 8), 0);
        assert_eq!(sym.u64(at + 16), 0);
    }
    let hashsh = v.section(".hash");
    let hash = View(v.contents(hashsh));
    assert_eq!(tag(4), v.u64(hashsh + 16));
    let buckets = hash.u32(0) as usize;
    let chains = hash.u32(4) as usize;
    assert!(buckets > 0);
    assert_eq!(chains, expected_imports.len() + 1);
    // Look up every symbol through the standard SysV ELF hash algorithm.
    for name in expected_imports {
        let mut h = 0u32;
        for b in name.bytes() {
            h = (h << 4).wrapping_add(b as u32);
            let g = h & 0xf0000000;
            h ^= g >> 24;
            h &= !g;
        }
        let mut n = hash.u32(8 + (h as usize % buckets) * 4) as usize;
        let mut found = false;
        for _ in 0..chains {
            if n == 0 {
                break;
            }
            assert!(n < chains);
            if v.cstr(strings, sym.u32(n * 24) as usize) == *name {
                found = true;
                break;
            }
            n = hash.u32(8 + buckets * 4 + n * 4) as usize;
        }
        assert!(found, "hash lookup failed: {name}");
    }
    let relash = v.section(".rela.dyn");
    let rela = View(v.contents(relash));
    assert_eq!(tag(7), v.u64(relash + 16));
    assert_eq!(tag(8), rela.0.len() as u64);
    assert_eq!(tag(9), 24);
    assert_eq!(rela.0.len(), expected_imports.len() * 24);
    let gotsh = v.section(".got");
    let got = v.contents(gotsh);
    assert_eq!(got, vec![0; expected_imports.len() * 8]);
    let relro = *ph.iter().find(|&&p| v.u32(p) == 0x6474e552).unwrap();
    assert_eq!(v.u64(relro + 16) % 4096, 0);
    assert_eq!(v.u64(relro + 40) % 4096, 0);
    let layout = elf.layout().unwrap();
    for (n, name) in expected_imports.iter().enumerate() {
        let target = rela.u64(n * 24);
        assert_eq!(target, layout.got_address(name).unwrap());
        assert_eq!(target, v.u64(gotsh + 16) + n as u64 * 8);
        assert_eq!(rela.u64(n * 24 + 8), ((n as u64 + 1) << 32) | 6);
        assert_eq!(rela.u64(n * 24 + 16), 0);
        assert!(target >= v.u64(relro + 16) && target + 8 <= v.u64(relro + 16) + v.u64(relro + 40));
        let load = *ph
            .iter()
            .find(|&&p| {
                v.u32(p) == 1
                    && target >= v.u64(p + 16)
                    && target + 8 <= v.u64(p + 16) + v.u64(p + 40)
            })
            .unwrap();
        assert_eq!(v.u32(load + 4), 6);
    }
    for s in &elf.load_segments {
        let load = *ph
            .iter()
            .find(|&&p| v.u32(p) == 1 && v.u64(p + 16) == s.virtual_address)
            .unwrap();
        assert_eq!(v.u64(load + 32), s.data.len() as u64);
        assert_eq!(v.u64(load + 40), s.memory_size);
        let off = v.u64(load + 8) as usize;
        assert_eq!(&bytes[off..off + s.data.len()], s.data);
    }
}

#[test]
fn independent_structure_and_deduplication() {
    let mut elf = basic();
    inspect(&elf, &[], &[]);
    elf.imports = vec!["write".into(), "strlen".into(), "write".into()];
    elf.needed_libraries = vec!["libc.so.6".into(), "libm.so.6".into(), "libc.so.6".into()];
    elf.load_segments
        .push(segment(DATA + 3, SegmentFlags::READ_ONLY, vec![1, 2, 3], 3));
    elf.load_segments
        .push(segment(BSS + 7, SegmentFlags::READ_WRITE, vec![], 8193));
    inspect(&elf, &["write", "strlen"], &["libc.so.6", "libm.so.6"]);
    assert_eq!(elf.to_bytes().unwrap(), elf.to_bytes().unwrap());
    assert_eq!(elf.layout().unwrap().got_address("absent"), None);
}
#[test]
fn metadata_spanning_pages() {
    let mut elf = basic();
    elf.imports = (0..600).map(|i| format!("symbol_{i}")).collect();
    let names: Vec<_> = elf.imports.iter().map(String::as_str).collect();
    inspect(&elf, &names, &[]);
    let layout = elf.layout().unwrap();
    assert!(layout.got_slots.last().unwrap().1 > layout.got_slots[0].1 + 4096);
}
#[test]
fn rejects_invalid_layouts_and_names() {
    let mut cases = Vec::new();
    let mut e = basic();
    e.metadata_virtual_address += 1;
    cases.push(e);
    let mut e = basic();
    e.metadata_virtual_address = CODE;
    cases.push(e);
    let mut e = basic();
    e.metadata_virtual_address = u64::MAX - 4095;
    cases.push(e);
    let mut e = basic();
    e.entry_virtual_address = DATA;
    cases.push(e);
    let mut e = basic();
    e.entry_virtual_address = CODE + 12;
    cases.push(e);
    let mut e = basic();
    e.load_segments[0].memory_size = 11;
    cases.push(e);
    let mut e = basic();
    e.load_segments[0].memory_size = 0;
    cases.push(e);
    let mut e = basic();
    e.load_segments[0].memory_size += 1;
    cases.push(e);
    let mut e = basic();
    e.load_segments
        .push(segment(CODE + 100, SegmentFlags::READ_ONLY, vec![0], 1));
    cases.push(e);
    let mut e = basic();
    e.load_segments
        .push(segment(DATA, SegmentFlags::READ_WRITE, vec![], u64::MAX));
    cases.push(e);
    let mut e = basic();
    e.load_segments.push(segment(
        (1 << 47) - 4096,
        SegmentFlags::READ_WRITE,
        vec![],
        4097,
    ));
    cases.push(e);
    let mut e = basic();
    e.load_segments[0].virtual_address = 4096;
    e.entry_virtual_address = 4096;
    cases.push(e);
    let mut e = basic();
    e.load_segments
        .push(segment(DATA, SegmentFlags::READ_ONLY, vec![1], 4096));
    cases.push(e);
    let mut e = basic();
    e.interpreter = format!("/{}", "a".repeat(4095));
    cases.push(e);
    let mut e = basic();
    e.load_segments.resize(1164, e.load_segments[0].clone());
    cases.push(e);
    for value in ["", "relative/ld", "/path\0ld"] {
        let mut e = basic();
        e.interpreter = value.into();
        cases.push(e);
    }
    for value in ["", "foo\0bar"] {
        let mut e = basic();
        e.imports.push(value.into());
        cases.push(e);
        let mut e = basic();
        e.needed_libraries.push(value.into());
        cases.push(e);
    }
    for e in cases {
        assert!(e.to_bytes().is_err(), "{e:?}");
        assert!(e.layout().is_err());
    }
    let mut e = basic();
    e.load_segments
        .push(segment(DATA, SegmentFlags::READ_WRITE, vec![], u64::MAX));
    assert_eq!(e.to_bytes(), Err(DynamicError::Overflow));
}
#[test]
fn permits_page_boundaries_and_memory_only_bss() {
    let mut e = basic();
    e.load_segments[0].data.resize(4096, 0);
    e.load_segments[0].memory_size = 4096;
    e.load_segments
        .push(segment(CODE + 4096, SegmentFlags::READ_ONLY, vec![1], 1));
    e.load_segments
        .push(segment(DATA, SegmentFlags::READ_WRITE, vec![5], 8192));
    e.load_segments.push(segment(
        (1 << 47) - 4096,
        SegmentFlags::READ_WRITE,
        vec![],
        4096,
    ));
    inspect(&e, &[], &[]);
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
mod linux {
    use super::*;
    use std::{
        fs,
        os::unix::{fs::PermissionsExt, process::ExitStatusExt},
        path::PathBuf,
        process::{Command, Output},
        sync::{
            Mutex, MutexGuard,
            atomic::{AtomicU64, Ordering},
        },
    };
    static NEXT: AtomicU64 = AtomicU64::new(0);
    // Serialize writing and spawning: another test fork can inherit an open
    // executable writer briefly, causing ETXTBSY even with distinct paths.
    static ELF_EXECUTION: Mutex<()> = Mutex::new(());
    struct Fixture(PathBuf, #[allow(dead_code)] MutexGuard<'static, ()>);
    impl Fixture {
        fn new(elf: &DynamicElf64Executable) -> Self {
            let execution = ELF_EXECUTION.lock().unwrap();
            // Explicitly fail if the supported glibc environment is unavailable.
            assert!(
                std::path::Path::new(INTERP).exists(),
                "fixture requires {INTERP}"
            );
            let path = std::env::temp_dir().join(format!(
                "neco-dynamic-elf-{}-{}",
                std::process::id(),
                NEXT.fetch_add(1, Ordering::Relaxed)
            ));
            fs::write(&path, elf.to_bytes().unwrap()).unwrap();
            fs::set_permissions(&path, fs::Permissions::from_mode(0o700)).unwrap();
            Self(path, execution)
        }
        fn run(&self) -> Output {
            Command::new(&self.0)
                .env_remove("LD_PRELOAD")
                .env_remove("LD_LIBRARY_PATH")
                .env_remove("LD_AUDIT")
                .output()
                .unwrap()
        }
    }
    impl Drop for Fixture {
        fn drop(&mut self) {
            fs::remove_file(&self.0).unwrap();
        }
    }
    fn call(code: &mut Vec<u8>, patches: &mut Vec<(usize, &'static str)>, name: &'static str) {
        code.extend([0xff, 0x15]);
        let at = code.len();
        code.extend([0; 4]);
        patches.push((at, name));
    }
    fn libc_fixture() -> DynamicElf64Executable {
        let mut elf = basic();
        elf.imports = vec!["strlen".into(), "write".into(), "strlen".into()];
        elf.needed_libraries = vec!["libc.so.6".into(), "libc.so.6".into()];
        elf.load_segments.push(segment(
            DATA,
            SegmentFlags::READ_ONLY,
            b"dynamic ELF\n\0".to_vec(),
            13,
        ));
        elf.load_segments
            .push(segment(BSS, SegmentFlags::READ_WRITE, vec![], 8192));
        let mut code = vec![0x48, 0xbf];
        code.extend(DATA.to_le_bytes());
        let mut patches = Vec::new();
        call(&mut code, &mut patches, "strlen");
        code.extend([0x48, 0x89, 0xc2, 0xbf, 1, 0, 0, 0, 0x48, 0xbe]);
        code.extend(DATA.to_le_bytes());
        call(&mut code, &mut patches, "write");
        code.extend([0x48, 0x83, 0xf8, 12, 0x75, 0]);
        let fail_write = code.len() - 1;
        // Check kernel zero-fill across BSS pages, then writable user BSS.
        code.extend([0x48, 0xbb]);
        code.extend((BSS + 8191).to_le_bytes());
        code.extend([0x80, 0x3b, 0, 0x75, 0]);
        let fail_bss = code.len() - 1;
        code.extend([0xc6, 0x03, 7]);
        code.extend(exit_code(42));
        let failure = code.len();
        code.extend(exit_code(1));
        code[fail_write] = (failure - fail_write - 1) as u8;
        code[fail_bss] = (failure - fail_bss - 1) as u8;
        elf.load_segments[0].data = code;
        elf.load_segments[0].memory_size = elf.load_segments[0].data.len() as u64;
        let layout = elf.layout().unwrap();
        for (at, name) in patches {
            let disp = i32::try_from(
                layout.got_address(name).unwrap() as i64 - (CODE + at as u64 + 4) as i64,
            )
            .unwrap();
            elf.load_segments[0].data[at..at + 4].copy_from_slice(&disp.to_le_bytes());
        }
        elf
    }
    #[test]
    fn loader_calls_libc_and_initializes_bss() {
        let elf = libc_fixture();
        inspect(&elf, &["strlen", "write"], &["libc.so.6"]);
        let out = Fixture::new(&elf).run();
        assert_eq!(out.status.code(), Some(42), "{out:?}");
        assert_eq!(out.stdout, b"dynamic ELF\n");
        assert!(out.stderr.is_empty());
    }
    #[test]
    fn loader_preserves_initialized_data_and_zeroes_bss_tail() {
        let mut elf = basic();
        elf.load_segments
            .push(segment(DATA + 3, SegmentFlags::READ_WRITE, vec![19], 8193));
        let mut code = vec![0x48, 0xbb];
        code.extend((DATA + 3).to_le_bytes());
        // Check initialized byte, first BSS byte and the final BSS byte.
        code.extend([0x80, 0x3b, 19, 0x75, 0]);
        let first = code.len() - 1;
        code.extend([0x80, 0x7b, 1, 0, 0x75, 0]);
        let second = code.len() - 1;
        code.extend([0x80, 0xbb, 0, 0x20, 0, 0, 0, 0x75, 0]);
        let third = code.len() - 1;
        code.extend([0xc6, 0x03, 7]);
        code.extend(exit_code(42));
        let failure = code.len();
        code.extend(exit_code(1));
        for at in [first, second, third] {
            code[at] = (failure - at - 1) as u8;
        }
        elf.load_segments[0].memory_size = code.len() as u64;
        elf.load_segments[0].data = code;
        let out = Fixture::new(&elf).run();
        assert_eq!(out.status.code(), Some(42), "{out:?}");
    }
    #[test]
    fn loader_without_imports_or_dependencies() {
        let mut elf = basic();
        // Also run with a non-page-aligned code address and entry.
        elf.entry_virtual_address += 17;
        elf.load_segments[0].virtual_address += 17;
        let out = Fixture::new(&elf).run();
        assert_eq!(out.status.code(), Some(42), "{out:?}");
    }
    #[test]
    fn loader_rejects_missing_library_and_uncalled_symbol() {
        let mut elf = basic();
        elf.needed_libraries
            .push("libneco_definitely_missing_0049.so".into());
        let out = Fixture::new(&elf).run();
        assert!(!out.status.success());
        assert!(out.status.code().is_some());
        assert!(
            String::from_utf8_lossy(&out.stderr).contains("libneco_definitely_missing_0049.so")
        );
        elf.needed_libraries = vec!["libc.so.6".into()];
        elf.imports
            .push("neco_definitely_missing_symbol_0049".into());
        let out = Fixture::new(&elf).run();
        assert!(!out.status.success());
        assert!(out.status.code().is_some());
        assert!(
            String::from_utf8_lossy(&out.stderr)
                .contains("undefined symbol: neco_definitely_missing_symbol_0049")
        );
    }
    #[test]
    fn loader_makes_got_read_only() {
        let mut elf = basic();
        elf.imports.push("write".into());
        elf.needed_libraries.push("libc.so.6".into());
        let mut code = vec![0x48, 0xb8];
        code.extend([0; 8]);
        code.extend([0x48, 0xc7, 0x00, 0, 0, 0, 0]);
        code.extend(exit_code(1));
        elf.load_segments[0].memory_size = code.len() as u64;
        elf.load_segments[0].data = code;
        let got = elf.layout().unwrap().got_address("write").unwrap();
        elf.load_segments[0].data[2..10].copy_from_slice(&got.to_le_bytes());
        let out = Fixture::new(&elf).run();
        assert_eq!(out.status.signal(), Some(11), "{out:?}");
    }
    #[test]
    fn readelf_decodes_tables_and_permissions() {
        let elf = libc_fixture();
        let file = Fixture::new(&elf);
        let out = Command::new("readelf")
            .args(["-W", "-h", "-l", "-S", "-d", "-r", "--dyn-syms", "-I"])
            .arg(&file.0)
            .env("LC_ALL", "C")
            .output()
            .expect("readelf required for ELF verification");
        assert!(out.status.success(), "{out:?}");
        assert!(out.stderr.is_empty(), "{out:?}");
        let text = String::from_utf8(out.stdout).unwrap();
        for word in [
            "EXEC (Executable file)",
            "INTERP",
            "DYNAMIC",
            "GNU_STACK",
            "GNU_RELRO",
            ".dynsym",
            ".hash",
            ".rela.dyn",
            "GLOB_DAT",
            "strlen",
            "write",
            "libc.so.6",
            "BIND_NOW",
            "Histogram",
        ] {
            assert!(text.contains(word), "missing {word}: {text}");
        }
        assert!(!text.contains("TEXTREL"));
        assert!(!text.contains("RWE"));
        assert_eq!(text.matches("(NEEDED)").count(), 1);
        assert_eq!(text.matches("R_X86_64_GLOB_DAT").count(), 2);
    }
}
