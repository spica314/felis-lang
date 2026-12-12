mod dynamic;

pub use dynamic::{DynamicElf64Executable, DynamicError, DynamicLayout, DynamicLoadSegment};

use std::fmt;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SegmentFlags {
    readable: bool,
    writable: bool,
    executable: bool,
}

impl SegmentFlags {
    pub const READ_ONLY: Self = Self {
        readable: true,
        writable: false,
        executable: false,
    };

    pub const READ_WRITE: Self = Self {
        readable: true,
        writable: true,
        executable: false,
    };

    pub const READ_EXECUTE: Self = Self {
        readable: true,
        writable: false,
        executable: true,
    };

    fn to_elf_bits(self) -> u32 {
        let mut bits = 0;
        if self.executable {
            bits |= 0x1;
        }
        if self.writable {
            bits |= 0x2;
        }
        if self.readable {
            bits |= 0x4;
        }
        bits
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LoadSegment {
    virtual_address: u64,
    alignment: u64,
    flags: SegmentFlags,
    data: Vec<u8>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Elf64Executable {
    entry_virtual_address: u64,
    load_segments: Vec<LoadSegment>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Error {
    InvalidFirstLoadSegmentAlignment { alignment: u64 },
    LayoutOverflow,
    AllocationFailed,
}

impl fmt::Display for Error {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::LayoutOverflow => write!(f, "ELF size, address or file offset overflow"),
            Self::AllocationFailed => write!(f, "ELF allocation failed"),
            Self::InvalidFirstLoadSegmentAlignment { alignment } => write!(
                f,
                "the first load segment alignment must be 0, found {alignment}"
            ),
        }
    }
}

impl std::error::Error for Error {}

impl LoadSegment {
    pub fn new(virtual_address: u64, alignment: u64, flags: SegmentFlags, data: Vec<u8>) -> Self {
        Self {
            virtual_address,
            alignment,
            flags,
            data,
        }
    }
}

impl Elf64Executable {
    pub fn new(entry_virtual_address: u64) -> Self {
        Self {
            entry_virtual_address,
            load_segments: Vec::new(),
        }
    }

    pub fn add_load_segment(&mut self, segment: LoadSegment) {
        self.load_segments.push(segment);
    }

    pub fn to_bytes(&self) -> Result<Vec<u8>, Error> {
        // This crate currently emits only ELF64 little-endian / System V ABI / x86_64 / ET_EXEC images.
        const ELF_HEADER_SIZE: usize = 64;
        const PROGRAM_HEADER_SIZE: usize = 56;

        if let Some(segment) = self.load_segments.first()
            // Some loaders reject the first PT_LOAD when p_align is non-zero, so this
            // crate keeps the first load segment's alignment fixed at 0.
            && segment.alignment != 0
        {
            return Err(Error::InvalidFirstLoadSegmentAlignment {
                alignment: segment.alignment,
            });
        }

        u16::try_from(self.load_segments.len()).map_err(|_| Error::LayoutOverflow)?;
        let phoff = ELF_HEADER_SIZE;
        let header_region_size = checked_add(
            ELF_HEADER_SIZE,
            PROGRAM_HEADER_SIZE
                .checked_mul(self.load_segments.len())
                .ok_or(Error::LayoutOverflow)?,
        )?;

        let mut segment_offsets = Vec::with_capacity(self.load_segments.len());
        let mut file_size = header_region_size;

        for (index, segment) in self.load_segments.iter().enumerate() {
            file_size = if index == 0 {
                align_first_load_segment_offset(file_size, segment.virtual_address)?
            } else {
                align_usize(
                    file_size,
                    usize::try_from(segment.alignment).map_err(|_| Error::LayoutOverflow)?,
                )?
            };
            segment_offsets.push(file_size);
            file_size = checked_add(file_size, segment.data.len())?;
            segment
                .virtual_address
                .checked_add(segment.data.len() as u64)
                .ok_or(Error::LayoutOverflow)?;
        }

        let mut elf = Vec::new();
        elf.try_reserve_exact(file_size)
            .map_err(|_| Error::AllocationFailed)?;
        elf.resize(file_size, 0);

        /* ELF Header (Elf64_Ehdr) (64 bytes) */
        // e_ident (16 bytes)
        // 0..4: Magic Number
        elf[0..4].copy_from_slice(b"\x7FELF");
        // class
        // ELFCLASS64: 2
        elf[4] = 2;
        // encoding
        // ELFDATA2LSB: 1
        elf[5] = 1;
        // version
        elf[6] = 1;
        // osabi
        // ELFOSABI_SYSV: 0
        elf[7] = 0;
        // abiversion
        elf[8] = 0;
        // pad
        elf[9..16].fill(0);

        // e_type (2 bytes)
        // ET_EXEC: 2
        write_u16(&mut elf, 16, 2);
        // e_machine (2 bytes)
        // EM_X86_64: 62
        write_u16(&mut elf, 18, 62);
        // e_version (4 bytes)
        write_u32(&mut elf, 20, 1);
        // e_entry (8 bytes)
        write_u64(&mut elf, 24, self.entry_virtual_address);
        // e_phoff (8 bytes)
        write_u64(&mut elf, 32, phoff as u64);
        // e_shoff (8 bytes)
        write_u64(&mut elf, 40, 0);
        // e_flags (4 bytes)
        write_u32(&mut elf, 48, 0);
        // e_ehsize (2 bytes)
        write_u16(&mut elf, 52, ELF_HEADER_SIZE as u16);
        // e_phentsize (2 bytes)
        write_u16(&mut elf, 54, PROGRAM_HEADER_SIZE as u16);
        // e_phnum (2 bytes)
        write_u16(&mut elf, 56, self.load_segments.len() as u16);
        // e_shentsize (2 bytes)
        write_u16(&mut elf, 58, 0);
        // e_shnum (2 bytes)
        write_u16(&mut elf, 60, 0);
        // e_shstrndx (2 bytes)
        write_u16(&mut elf, 62, 0);

        /* Program Headers and Segment Data */
        for (index, segment) in self.load_segments.iter().enumerate() {
            let offset = segment_offsets[index];
            let phdr = phoff + index * PROGRAM_HEADER_SIZE;

            /* Program Header (Elf64_Phdr) (56 bytes) */
            // p_type (4 bytes)
            // PT_LOAD: 1
            write_u32(&mut elf, phdr, 1);
            // p_flags (4 bytes)
            write_u32(&mut elf, phdr + 4, segment.flags.to_elf_bits());
            // p_offset (8 bytes)
            write_u64(&mut elf, phdr + 8, offset as u64);
            // p_vaddr (8 bytes)
            write_u64(&mut elf, phdr + 16, segment.virtual_address);
            // p_paddr (8 bytes)
            write_u64(&mut elf, phdr + 24, segment.virtual_address);
            // p_filesz (8 bytes)
            write_u64(&mut elf, phdr + 32, segment.data.len() as u64);
            // p_memsz (8 bytes)
            write_u64(&mut elf, phdr + 40, segment.data.len() as u64);
            // p_align (8 bytes)
            write_u64(&mut elf, phdr + 48, segment.alignment);

            /* Segment Data */
            elf[offset..offset + segment.data.len()].copy_from_slice(&segment.data);
        }

        Ok(elf)
    }
}

fn checked_add(value: usize, increment: usize) -> Result<usize, Error> {
    value.checked_add(increment).ok_or(Error::LayoutOverflow)
}
fn align_usize(value: usize, alignment: usize) -> Result<usize, Error> {
    if alignment <= 1 {
        return Ok(value);
    }
    let remainder = value % alignment;
    checked_add(
        value,
        if remainder == 0 {
            0
        } else {
            alignment - remainder
        },
    )
}
fn align_first_load_segment_offset(value: usize, virtual_address: u64) -> Result<usize, Error> {
    // Linux maps PT_LOAD pages even when the first segment has p_align=0.
    const PAGE_SIZE: usize = 4096;
    let required = (virtual_address % PAGE_SIZE as u64) as usize;
    let current = value % PAGE_SIZE;
    let padding = (required + PAGE_SIZE - current) % PAGE_SIZE;
    checked_add(value, padding)
}

fn write_u16(buffer: &mut [u8], offset: usize, value: u16) {
    buffer[offset..offset + 2].copy_from_slice(&value.to_le_bytes());
}

fn write_u32(buffer: &mut [u8], offset: usize, value: u32) {
    buffer[offset..offset + 4].copy_from_slice(&value.to_le_bytes());
}

fn write_u64(buffer: &mut [u8], offset: usize, value: u64) {
    buffer[offset..offset + 8].copy_from_slice(&value.to_le_bytes());
}

#[cfg(test)]
mod tests {
    use super::{Elf64Executable, Error, LoadSegment, SegmentFlags};

    #[test]
    fn rejects_checked_file_offset_and_address_overflow() {
        assert_eq!(
            super::align_usize(usize::MAX, 4096),
            Err(Error::LayoutOverflow)
        );
        assert_eq!(
            super::align_first_load_segment_offset(usize::MAX, 0x401000),
            Err(Error::LayoutOverflow)
        );
        assert_eq!(
            super::checked_add(usize::MAX, 1),
            Err(Error::LayoutOverflow)
        );
        let mut elf = Elf64Executable::new(u64::MAX);
        elf.add_load_segment(LoadSegment::new(
            u64::MAX,
            0,
            SegmentFlags::READ_EXECUTE,
            vec![0xc3],
        ));
        assert_eq!(elf.to_bytes(), Err(Error::LayoutOverflow));
    }

    #[test]
    fn serializes_single_load_segment_executable() {
        let mut elf = Elf64Executable::new(0x401000);
        elf.add_load_segment(LoadSegment::new(
            0x401000,
            0,
            SegmentFlags::READ_EXECUTE,
            vec![
                0xb8, 0x3c, 0x00, 0x00, 0x00, 0xbf, 42, 0x00, 0x00, 0x00, 0x0f, 0x05,
            ],
        ));

        let bytes = elf.to_bytes().expect("serialize ELF");

        assert_eq!(&bytes[0..4], b"\x7FELF");
        assert_eq!(&bytes[0x1000..0x1005], &[0xb8, 0x3c, 0x00, 0x00, 0x00]);
        assert_eq!(&bytes[0x1005..0x100a], &[0xbf, 42, 0x00, 0x00, 0x00]);
        assert_eq!(&bytes[0x100a..0x100c], &[0x0f, 0x05]);
        assert_eq!(&bytes[112..120], &0_u64.to_le_bytes());
    }

    #[test]
    fn rejects_non_zero_alignment_for_first_load_segment() {
        let mut elf = Elf64Executable::new(0x401000);
        elf.add_load_segment(LoadSegment::new(
            0x401000,
            0x1000,
            SegmentFlags::READ_EXECUTE,
            vec![0x0f, 0x05],
        ));

        assert_eq!(
            elf.to_bytes(),
            Err(Error::InvalidFirstLoadSegmentAlignment { alignment: 0x1000 })
        );
    }
}
