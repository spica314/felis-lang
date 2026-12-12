//! A final virtual layout, independent of the ELF writer's file offsets.
use crate::{Error, Result};

const PAGE: u64 = 4096;
fn invalid(message: &str) -> Error {
    Error::InvalidImage(format!("native image layout: {message}"))
}
fn add(address: u64, size: u64) -> Result<u64> {
    address
        .checked_add(size)
        .ok_or_else(|| invalid("size/address overflow"))
}
fn page_end(address: u64) -> Result<u64> {
    Ok(add(address, PAGE - 1)? & !(PAGE - 1))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct ExecutableImageLayout {
    pub(crate) code_virtual_address: u64,
    pub(crate) data_virtual_address: u64,
    pub(crate) argv_global_address: u64,
    pub(crate) metadata_virtual_address: u64,
}
impl ExecutableImageLayout {
    /// Sizes include every startup byte and import trampoline. Metadata is sized
    /// independently by the dynamic writer, which validates its final pages.
    pub(crate) fn plan(base: u64, code_size: u64, data_size: u64, argv: bool) -> Result<Self> {
        if !base.is_multiple_of(PAGE) || code_size == 0 {
            return Err(invalid("code must be nonempty and page aligned"));
        }
        // All generated internal branches and code identities use rel32. This
        // conservative bound also keeps their intermediate patches representable.
        if code_size > i32::MAX as u64 {
            return Err(invalid(
                "code exceeds signed 32-bit relative reference range",
            ));
        }
        let data_virtual_address = page_end(add(base, code_size)?)?;
        let argv_global_address = page_end(add(data_virtual_address, data_size)?)?;
        let metadata_virtual_address = if argv {
            page_end(add(argv_global_address, 24)?)?
        } else {
            argv_global_address
        };
        let layout = Self {
            code_virtual_address: base,
            data_virtual_address,
            argv_global_address,
            metadata_virtual_address,
        };
        layout.validate(code_size, data_size, argv)?;
        Ok(layout)
    }
    fn validate(self, code_size: u64, data_size: u64, argv: bool) -> Result<()> {
        for address in [
            self.code_virtual_address,
            self.data_virtual_address,
            self.argv_global_address,
            self.metadata_virtual_address,
        ] {
            if address % PAGE != 0 {
                return Err(invalid("segment address is not page aligned"));
            }
        }
        if self.code_virtual_address < 0x10000 || self.metadata_virtual_address >= 0x800000000000 {
            return Err(invalid(
                "image exceeds Linux low canonical user address range",
            ));
        }
        let code_end = page_end(add(self.code_virtual_address, code_size)?)?;
        let data_end = page_end(add(self.data_virtual_address, data_size)?)?;
        if code_end > self.data_virtual_address || data_end > self.metadata_virtual_address {
            return Err(invalid("code/data/metadata overlap"));
        }
        if argv
            && (data_end > self.argv_global_address
                || page_end(add(self.argv_global_address, 24)?)? > self.metadata_virtual_address)
        {
            return Err(invalid("static data/argv/metadata overlap"));
        }
        Ok(())
    }
    pub(crate) fn argv_storage_size(self) -> usize {
        24
    }
    pub(crate) fn patch(
        self,
        code: &mut [u8],
        relocations: &[ImageRelocation],
        data_size: u64,
        argv: bool,
    ) -> Result<()> {
        let mut previous_end = 0;
        for relocation in relocations {
            let end = relocation
                .offset
                .checked_add(8)
                .ok_or_else(|| invalid("relocation offset overflow"))?;
            if relocation.offset < previous_end || code.get(relocation.offset..end) != Some(&[0; 8])
            {
                return Err(invalid(
                    "relocation must cover a distinct zero u64 placeholder",
                ));
            }
            let address = match relocation.target {
                AddressTarget::Data(offset) if offset < data_size => {
                    add(self.data_virtual_address, offset)?
                }
                AddressTarget::Argv if argv => self.argv_global_address,
                AddressTarget::Argc if argv => add(self.argv_global_address, 8)?,
                AddressTarget::ArenaCounter if argv => add(self.argv_global_address, 16)?,
                _ => {
                    return Err(invalid(
                        "relocation refers outside available data/argv storage",
                    ));
                }
            };
            code[relocation.offset..end].copy_from_slice(&address.to_le_bytes());
            previous_end = end;
        }
        Ok(())
    }
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AddressTarget {
    Data(u64),
    Argv,
    Argc,
    ArenaCounter,
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ImageRelocation {
    pub offset: usize,
    pub target: AddressTarget,
}
pub fn emit_address(
    code: &mut Vec<u8>,
    relocations: &mut Vec<ImageRelocation>,
    target: AddressTarget,
) {
    relocations.push(ImageRelocation {
        offset: code.len(),
        target,
    });
    code.extend_from_slice(&[0; 8]);
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn plans_exact_pages_empty_data_and_old_boundaries() {
        for code in [1, PAGE, PAGE + 1, 0xc00000, 0xc00001] {
            for data in [0, 1, PAGE, PAGE + 1, 0x1000000, 0x1000001] {
                for argv in [false, true] {
                    let p = ExecutableImageLayout::plan(0x401000, code, data, argv).unwrap();
                    assert_eq!(
                        p.data_virtual_address,
                        (0x401000 + code + PAGE - 1) & !(PAGE - 1)
                    );
                    assert_eq!(
                        p.argv_global_address,
                        (p.data_virtual_address + data + PAGE - 1) & !(PAGE - 1)
                    );
                    assert_eq!(
                        p.metadata_virtual_address,
                        p.argv_global_address + if argv { PAGE } else { 0 }
                    );
                    p.validate(code, data, argv).unwrap();
                }
            }
        }
    }
    #[test]
    fn rejects_overflow_overlap_and_invalid_relocations() {
        for (base, code, data) in [
            (u64::MAX, 1, 0),
            (!(PAGE - 1), PAGE, 0),
            (0x401000, 1, u64::MAX),
            (0x401000, i32::MAX as u64 + 1, 0),
            (0x401001, 1, 0),
            (0x401000, 0, 0),
        ] {
            assert!(ExecutableImageLayout::plan(base, code, data, true).is_err());
        }
        let p = ExecutableImageLayout::plan(0x401000, 1, 32, true).unwrap();
        let mut overlap = p;
        overlap.data_virtual_address = p.code_virtual_address;
        assert!(overlap.validate(1, 32, true).is_err());
        overlap = p;
        overlap.argv_global_address = p.data_virtual_address;
        assert!(overlap.validate(1, 32, true).is_err());
        for r in [
            ImageRelocation {
                offset: usize::MAX,
                target: AddressTarget::Argv,
            },
            ImageRelocation {
                offset: 0,
                target: AddressTarget::Data(32),
            },
        ] {
            assert!(p.patch(&mut [0; 8], &[r], 32, true).is_err());
        }
        assert!(
            p.patch(
                &mut [0; 8],
                &[ImageRelocation {
                    offset: 0,
                    target: AddressTarget::Argv
                }],
                32,
                false
            )
            .is_err()
        );
        let r = ImageRelocation {
            offset: 0,
            target: AddressTarget::Data(0),
        };
        assert!(p.patch(&mut [0; 8], &[r, r], 32, true).is_err());
        assert!(p.patch(&mut [1; 8], &[r], 32, true).is_err());
    }
}
