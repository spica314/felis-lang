//! Fixed-address Linux x86-64 dynamic executables, independent of source codegen.
use crate::{SegmentFlags, write_u16, write_u32, write_u64};
use std::fmt;
const PAGE: u64 = 4096;
const USER_END: u64 = 1 << 47;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DynamicError {
    InvalidInput(&'static str),
    Overflow,
    AllocationFailure,
}
impl fmt::Display for DynamicError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidInput(reason) => write!(f, "invalid dynamic ELF: {reason}"),
            Self::Overflow => write!(f, "dynamic ELF layout overflow"),
            Self::AllocationFailure => write!(f, "dynamic ELF allocation failed"),
        }
    }
}
impl std::error::Error for DynamicError {}
type Result<T> = std::result::Result<T, DynamicError>;

/// A preplaced segment. Zero-filled memory follows `data`, without file storage.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DynamicLoadSegment {
    pub virtual_address: u64,
    pub flags: SegmentFlags,
    pub data: Vec<u8>,
    pub memory_size: u64,
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DynamicElf64Executable {
    pub entry_virtual_address: u64,
    /// Page-aligned address for writer-owned metadata. Input segments never move.
    pub metadata_virtual_address: u64,
    pub interpreter: String,
    pub load_segments: Vec<DynamicLoadSegment>,
    pub needed_libraries: Vec<String>,
    pub imports: Vec<String>,
}
/// Addresses for caller-generated GOT calls or trampolines. Recompute after
/// changing any layout input (including segment count, names and libraries).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DynamicLayout {
    pub got_slots: Vec<(String, u64)>,
}
impl DynamicLayout {
    pub fn got_address(&self, name: &str) -> Option<u64> {
        self.got_slots
            .iter()
            .find(|(n, _)| n == name)
            .map(|(_, a)| *a)
    }
}
struct Section {
    name: String,
    kind: u32,
    flags: u64,
    address: u64,
    offset: u64,
    size: u64,
    link: u32,
    info: u32,
    alignment: u64,
    entry_size: u64,
}
struct Plan {
    imports: Vec<String>,
    strings: Vec<u8>,
    library_names: Vec<u32>,
    symbol_names: Vec<u32>,
    phnum: u16,
    interp: u64,
    dynstr: u64,
    dynsym: u64,
    hash: u64,
    rela: u64,
    ro_size: u64,
    rw_address: u64,
    dynamic_size: u64,
    got: u64,
    rw_size: u64,
}
fn add(a: u64, b: u64) -> Result<u64> {
    a.checked_add(b).ok_or(DynamicError::Overflow)
}
fn mul(a: u64, b: u64) -> Result<u64> {
    a.checked_mul(b).ok_or(DynamicError::Overflow)
}
fn align(value: u64, alignment: u64) -> Result<u64> {
    Ok(add(value, alignment - 1)? & !(alignment - 1))
}
fn index(value: u64) -> Result<usize> {
    usize::try_from(value).map_err(|_| DynamicError::Overflow)
}
fn grow(bytes: &mut Vec<u8>, size: u64) -> Result<()> {
    let size = index(size)?;
    if size > bytes.len() {
        bytes
            .try_reserve_exact(size - bytes.len())
            .map_err(|_| DynamicError::AllocationFailure)?;
        bytes.resize(size, 0);
    }
    Ok(())
}
fn valid_string(value: &str) -> Result<()> {
    if value.is_empty() || value.as_bytes().contains(&0) {
        return Err(DynamicError::InvalidInput("empty or NUL-containing name"));
    }
    Ok(())
}
fn unique(values: &[String]) -> Result<Vec<String>> {
    let mut out = Vec::new();
    for value in values {
        valid_string(value)?;
        if !out.contains(value) {
            out.push(value.clone());
        }
    }
    Ok(out)
}
fn string(bytes: &mut Vec<u8>, value: &str) -> Result<u32> {
    let offset = u32::try_from(bytes.len()).map_err(|_| DynamicError::Overflow)?;
    let end = add(bytes.len() as u64, add(value.len() as u64, 1)?)?;
    u32::try_from(end).map_err(|_| DynamicError::Overflow)?;
    bytes.extend_from_slice(value.as_bytes());
    bytes.push(0);
    Ok(offset)
}
fn range(address: u64, size: u64) -> Result<(u64, u64)> {
    let end = add(address, size)?;
    if address < 0x10000 || end > USER_END {
        return Err(DynamicError::InvalidInput(
            "segment outside Linux low canonical user addresses",
        ));
    }
    Ok((address & !(PAGE - 1), align(end, PAGE)?))
}
impl DynamicElf64Executable {
    pub fn new(entry: u64, metadata_address: u64, interpreter: impl Into<String>) -> Self {
        Self {
            entry_virtual_address: entry,
            metadata_virtual_address: metadata_address,
            interpreter: interpreter.into(),
            load_segments: Vec::new(),
            needed_libraries: Vec::new(),
            imports: Vec::new(),
        }
    }
    fn plan(&self) -> Result<Plan> {
        valid_string(&self.interpreter)?;
        if !self.interpreter.starts_with('/') {
            return Err(DynamicError::InvalidInput(
                "interpreter must be an absolute path",
            ));
        }
        if self.interpreter.len() >= 4096 {
            return Err(DynamicError::InvalidInput(
                "interpreter exceeds Linux PATH_MAX",
            ));
        }
        if !self.metadata_virtual_address.is_multiple_of(PAGE) {
            return Err(DynamicError::InvalidInput(
                "metadata address must be page aligned",
            ));
        }
        let libraries = unique(&self.needed_libraries)?;
        let imports = unique(&self.imports)?;
        let phnum = u16::try_from(add(self.load_segments.len() as u64, 7)?)
            .map_err(|_| DynamicError::Overflow)?;
        // Linux load_elf_phdrs limits the program header table to 64 KiB.
        if mul(phnum as u64, 56)? > 65536 {
            return Err(DynamicError::InvalidInput(
                "program headers exceed Linux 64 KiB limit",
            ));
        }
        // Reserve section indices for up to two sections per input segment.
        if phnum == 0xffff || add(mul(self.load_segments.len() as u64, 2)?, 9)? >= 0xff00 {
            return Err(DynamicError::InvalidInput("too many segments or sections"));
        }
        let symbols = add(imports.len() as u64, 1)?;
        u32::try_from(symbols).map_err(|_| DynamicError::Overflow)?;
        let mut strings = vec![0];
        let library_names = libraries
            .iter()
            .map(|s| string(&mut strings, s))
            .collect::<Result<Vec<_>>>()?;
        let symbol_names = imports
            .iter()
            .map(|s| string(&mut strings, s))
            .collect::<Result<Vec<_>>>()?;
        let interp = add(64, mul(phnum as u64, 56)?)?;
        let dynstr = add(interp, add(self.interpreter.len() as u64, 1)?)?;
        let dynsym = align(add(dynstr, strings.len() as u64)?, 8)?;
        let hash = add(dynsym, mul(symbols, 24)?)?;
        // One SysV bucket; chain contains every undefined symbol.
        let rela = align(add(hash, mul(add(symbols, 3)?, 4)?)?, 8)?;
        let ro_size = add(rela, mul(imports.len() as u64, 24)?)?;
        let rw_address = add(self.metadata_virtual_address, align(ro_size, PAGE)?)?;
        // NEEDED + HASH/STRTAB/SYMTAB/STRSZ/SYMENT/RELA/RELASZ/RELAENT/
        // FLAGS/FLAGS_1/DEBUG + NULL.
        let dynamic_size = mul(add(libraries.len() as u64, 12)?, 16)?;
        let got = add(rw_address, dynamic_size)?;
        let rw_size = align(add(dynamic_size, mul(imports.len() as u64, 8)?)?, PAGE)?;
        let mut ranges = vec![
            range(self.metadata_virtual_address, ro_size)?,
            range(rw_address, rw_size)?,
        ];
        let mut entry_valid = false;
        for segment in &self.load_segments {
            if segment.memory_size == 0 || segment.memory_size < segment.data.len() as u64 {
                return Err(DynamicError::InvalidInput(
                    "segment memory size must be nonzero and cover file data",
                ));
            }
            if segment.flags.writable && segment.flags.executable {
                return Err(DynamicError::InvalidInput("writable executable segment"));
            }
            if !segment.flags.readable {
                return Err(DynamicError::InvalidInput("segments must be readable"));
            }
            // Linux padzero cannot clear a read-only file-backed tail, and
            // anonymous BSS pages are mapped writable by vm_brk_flags.
            if !segment.flags.writable && segment.memory_size != segment.data.len() as u64 {
                return Err(DynamicError::InvalidInput(
                    "BSS must be writable and nonexecutable",
                ));
            }
            ranges.push(range(segment.virtual_address, segment.memory_size)?);
            if segment.flags.executable
                && self.entry_virtual_address >= segment.virtual_address
                && self.entry_virtual_address
                    < add(segment.virtual_address, segment.data.len() as u64)?
            {
                entry_valid = true;
            }
        }
        ranges.sort_unstable();
        if ranges.windows(2).any(|w| w[0].1 > w[1].0) {
            return Err(DynamicError::InvalidInput(
                "segments overlap at page granularity",
            ));
        }
        if !entry_valid {
            return Err(DynamicError::InvalidInput(
                "entry must lie in file-backed executable code",
            ));
        }
        Ok(Plan {
            imports,
            strings,
            library_names,
            symbol_names,
            phnum,
            interp,
            dynstr,
            dynsym,
            hash,
            rela,
            ro_size,
            rw_address,
            dynamic_size,
            got,
            rw_size,
        })
    }
    pub fn layout(&self) -> Result<DynamicLayout> {
        let p = self.plan()?;
        Ok(DynamicLayout {
            got_slots: p
                .imports
                .iter()
                .enumerate()
                .map(|(i, name)| Ok((name.clone(), add(p.got, mul(i as u64, 8)?)?)))
                .collect::<Result<_>>()?,
        })
    }
    pub fn to_bytes(&self) -> Result<Vec<u8>> {
        let p = self.plan()?;
        let base = self.metadata_virtual_address;
        let mut bytes = Vec::new();
        grow(&mut bytes, p.ro_size)?;
        bytes[..4].copy_from_slice(b"\x7fELF");
        bytes[4..7].copy_from_slice(&[2, 1, 1]);
        write_u16(&mut bytes, 16, 2);
        write_u16(&mut bytes, 18, 62);
        write_u32(&mut bytes, 20, 1);
        write_u64(&mut bytes, 24, self.entry_virtual_address);
        write_u64(&mut bytes, 32, 64);
        write_u16(&mut bytes, 52, 64);
        write_u16(&mut bytes, 54, 56);
        write_u16(&mut bytes, 56, p.phnum);
        let i = index(p.interp)?;
        bytes[i..i + self.interpreter.len()].copy_from_slice(self.interpreter.as_bytes());
        let i = index(p.dynstr)?;
        bytes[i..i + p.strings.len()].copy_from_slice(&p.strings);
        for (n, name) in p.symbol_names.iter().enumerate() {
            let i = index(add(p.dynsym, mul(n as u64 + 1, 24)?)?)?;
            write_u32(&mut bytes, i, *name);
            bytes[i + 4] = 0x12; // GLOBAL FUNC, UNDEF, default visibility
        }
        let i = index(p.hash)?;
        write_u32(&mut bytes, i, 1);
        write_u32(&mut bytes, i + 4, p.imports.len() as u32 + 1);
        write_u32(&mut bytes, i + 8, if p.imports.is_empty() { 0 } else { 1 });
        // chain[0] and final chain entry are zero.
        for n in 1..p.imports.len() {
            write_u32(&mut bytes, i + 12 + n * 4, n as u32 + 1);
        }
        for n in 0..p.imports.len() {
            let i = index(add(p.rela, mul(n as u64, 24)?)?)?;
            write_u64(&mut bytes, i, add(p.got, mul(n as u64, 8)?)?);
            write_u64(&mut bytes, i + 8, ((n as u64 + 1) << 32) | 6); // R_X86_64_GLOB_DAT
        }
        let rw_offset = align(bytes.len() as u64, PAGE)?;
        grow(&mut bytes, add(rw_offset, p.rw_size)?)?;
        let mut tags: Vec<(u64, u64)> = p.library_names.iter().map(|n| (1, *n as u64)).collect();
        tags.extend([
            (4, add(base, p.hash)?),
            (5, add(base, p.dynstr)?),
            (6, add(base, p.dynsym)?),
            (10, p.strings.len() as u64),
            (11, 24),
            (7, add(base, p.rela)?),
            (8, mul(p.imports.len() as u64, 24)?),
            (9, 24),
            (30, 8),
            (0x6ffffffb, 1),
            (21, 0),
            (0, 0),
        ]);
        for (n, (tag, value)) in tags.iter().enumerate() {
            let i = index(add(rw_offset, mul(n as u64, 16)?)?)?;
            write_u64(&mut bytes, i, *tag);
            write_u64(&mut bytes, i + 8, *value);
        }
        let mut sections = vec![Section {
            name: String::new(),
            kind: 0,
            flags: 0,
            address: 0,
            offset: 0,
            size: 0,
            link: 0,
            info: 0,
            alignment: 0,
            entry_size: 0,
        }];
        for (name, kind, offset, size, alignment, entry_size, link, info) in [
            (
                ".interp",
                1,
                p.interp,
                self.interpreter.len() as u64 + 1,
                1,
                0,
                0,
                0,
            ),
            (".dynstr", 3, p.dynstr, p.strings.len() as u64, 1, 0, 0, 0),
            (
                ".dynsym",
                11,
                p.dynsym,
                mul(p.imports.len() as u64 + 1, 24)?,
                8,
                24,
                2,
                1,
            ),
            (
                ".hash",
                5,
                p.hash,
                mul(p.imports.len() as u64 + 4, 4)?,
                4,
                4,
                3,
                0,
            ),
            (
                ".rela.dyn",
                4,
                p.rela,
                mul(p.imports.len() as u64, 24)?,
                8,
                24,
                3,
                0,
            ),
        ] {
            sections.push(Section {
                name: name.into(),
                kind,
                flags: 2,
                address: add(base, offset)?,
                offset,
                size,
                link,
                info,
                alignment,
                entry_size,
            });
        }
        sections.push(Section {
            name: ".dynamic".into(),
            kind: 6,
            flags: 3,
            address: p.rw_address,
            offset: rw_offset,
            size: p.dynamic_size,
            link: 2,
            info: 0,
            alignment: 8,
            entry_size: 16,
        });
        sections.push(Section {
            name: ".got".into(),
            kind: 1,
            flags: 3,
            address: p.got,
            offset: add(rw_offset, p.dynamic_size)?,
            size: mul(p.imports.len() as u64, 8)?,
            link: 0,
            info: 0,
            alignment: 8,
            entry_size: 8,
        });
        let mut loads = vec![
            (base, 0, p.ro_size, p.ro_size, 4),
            (p.rw_address, rw_offset, p.rw_size, p.rw_size, 6),
        ];
        for (n, segment) in self.load_segments.iter().enumerate() {
            let offset = add(
                align(bytes.len() as u64, PAGE)?,
                segment.virtual_address % PAGE,
            )?;
            grow(&mut bytes, add(offset, segment.data.len() as u64)?)?;
            let i = index(offset)?;
            bytes[i..i + segment.data.len()].copy_from_slice(&segment.data);
            loads.push((
                segment.virtual_address,
                offset,
                segment.data.len() as u64,
                segment.memory_size,
                segment.flags.to_elf_bits(),
            ));
            let flags = 2
                | if segment.flags.writable { 1 } else { 0 }
                | if segment.flags.executable { 4 } else { 0 };
            sections.push(Section {
                name: format!(".load{n}"),
                kind: 1,
                flags,
                address: segment.virtual_address,
                offset,
                size: segment.data.len() as u64,
                link: 0,
                info: 0,
                alignment: 1,
                entry_size: 0,
            });
            if segment.memory_size > segment.data.len() as u64 {
                sections.push(Section {
                    name: format!(".bss{n}"),
                    kind: 8,
                    flags,
                    address: add(segment.virtual_address, segment.data.len() as u64)?,
                    offset: add(offset, segment.data.len() as u64)?,
                    size: segment.memory_size - segment.data.len() as u64,
                    link: 0,
                    info: 0,
                    alignment: 1,
                    entry_size: 0,
                });
            }
        }
        // PHDR and INTERP precede LOAD; LOADs sorted by virtual address.
        let mut headers = vec![
            (
                6,
                4,
                64,
                add(base, 64)?,
                mul(p.phnum as u64, 56)?,
                mul(p.phnum as u64, 56)?,
                8,
            ),
            (
                3,
                4,
                p.interp,
                add(base, p.interp)?,
                self.interpreter.len() as u64 + 1,
                self.interpreter.len() as u64 + 1,
                1,
            ),
        ];
        loads.sort_by_key(|l| l.0);
        for (address, offset, filesz, memsz, flags) in loads {
            headers.push((1, flags, offset, address, filesz, memsz, PAGE));
        }
        headers.extend([
            (
                2,
                6,
                rw_offset,
                p.rw_address,
                p.dynamic_size,
                p.dynamic_size,
                8,
            ),
            (0x6474e551, 6, 0, 0, 0, 0, 16),
            (
                0x6474e552,
                4,
                rw_offset,
                p.rw_address,
                p.rw_size,
                p.rw_size,
                1,
            ),
        ]);
        for (n, (kind, flags, offset, address, filesz, memsz, alignment)) in
            headers.into_iter().enumerate()
        {
            let i = 64 + n * 56;
            write_u32(&mut bytes, i, kind);
            write_u32(&mut bytes, i + 4, flags);
            for (j, value) in [offset, address, address, filesz, memsz, alignment]
                .into_iter()
                .enumerate()
            {
                write_u64(&mut bytes, i + 8 + j * 8, value);
            }
        }
        let shstr_index = u16::try_from(sections.len()).map_err(|_| DynamicError::Overflow)?;
        let mut names = vec![0];
        let mut name_offsets = sections
            .iter()
            .map(|s| string(&mut names, &s.name))
            .collect::<Result<Vec<_>>>()?;
        name_offsets.push(string(&mut names, ".shstrtab")?);
        let names_offset = bytes.len() as u64;
        bytes.extend_from_slice(&names);
        sections.push(Section {
            name: ".shstrtab".into(),
            kind: 3,
            flags: 0,
            address: 0,
            offset: names_offset,
            size: names.len() as u64,
            link: 0,
            info: 0,
            alignment: 1,
            entry_size: 0,
        });
        let shoff = align(bytes.len() as u64, 8)?;
        grow(&mut bytes, add(shoff, mul(sections.len() as u64, 64)?)?)?;
        write_u64(&mut bytes, 40, shoff);
        write_u16(&mut bytes, 58, 64);
        write_u16(&mut bytes, 60, sections.len() as u16);
        write_u16(&mut bytes, 62, shstr_index);
        for (n, section) in sections.iter().enumerate().skip(1) {
            let i = index(add(shoff, mul(n as u64, 64)?)?)?;
            write_u32(&mut bytes, i, name_offsets[n]);
            write_u32(&mut bytes, i + 4, section.kind);
            for (j, value) in [section.flags, section.address, section.offset, section.size]
                .into_iter()
                .enumerate()
            {
                write_u64(&mut bytes, i + 8 + j * 8, value);
            }
            write_u32(&mut bytes, i + 40, section.link);
            write_u32(&mut bytes, i + 44, section.info);
            write_u64(&mut bytes, i + 48, section.alignment);
            write_u64(&mut bytes, i + 56, section.entry_size);
        }
        Ok(bytes)
    }
}
