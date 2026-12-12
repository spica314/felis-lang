# neco-rs-elf

`Elf64Executable` and `LoadSegment` retain the existing static executable API.
`DynamicElf64Executable` emits fixed-address ELF64 little-endian Linux x86-64
`ET_EXEC` images with a system interpreter and explicit dependency SONAMEs.
The compiler's normal libc-start path uses this writer through its internal
image linker, which supplies libc startup and external call trampolines.
No C toolchain or CRT objects are used for Felis emission; see the
[compiler guide](../README.md) for the image/emission boundary and the
[manifest guide](../../docs/the-felis-programming-language/src/reference/package-manifest.md) for SONAME resolution.

## Dynamic executable input

Supply the entry address, a page-aligned metadata address, an absolute interpreter
path, preplaced `DynamicLoadSegment`s, `needed_libraries`, and function `imports`.
Each segment supplies its address, flags, initialized bytes and total memory size.
A segment with empty bytes and a positive memory size represents pure BSS; a
larger memory size than byte length adds zero-filled BSS after initialized data.
No file space is consumed for BSS. Omit a completely empty segment.

The writer preserves all supplied addresses. It validates file/memory sizes,
entry membership in initialized executable code, arithmetic, low canonical Linux
user addresses (`0x10000..0x800000000000`), and page-level overlap, including BSS
and metadata. LOAD offsets match addresses modulo the 4096-byte page size.
BSS must be writable and nonexecutable. Unreadable segments, RWX and extended ELF header numbering are
rejected. Linux limits interpreter paths to 4095 bytes plus NUL and program
headers to 64 KiB (at most 1163 input segments with the seven writer headers).
Metadata collisions fail rather than relocating code or data.

The compiler keeps code at `0x401000` and derives static data, optional argv
storage and metadata addresses from actual sizes on page boundaries, including
startup and import stubs. The writer still preserves the caller's finalized
addresses; it does not relocate input code/data. Its example below chooses
`0x3000000` for metadata independently of the compiler's placement policy.
Static `Elf64Executable` serialization now checks size/address/file-offset
arithmetic and allocation failure as well as first-segment alignment; these
return `Error::LayoutOverflow` or `Error::AllocationFailed`.

```rust
use neco_rs_elf::{DynamicElf64Executable, DynamicLoadSegment, SegmentFlags};

let mut image = DynamicElf64Executable::new(
    0x401000, 0x3000000, "/lib64/ld-linux-x86-64.so.2",
);
// Linux exit(42), without any imports.
let code = vec![0xb8, 60, 0, 0, 0, 0xbf, 42, 0, 0, 0, 0x0f, 0x05];
image.load_segments.push(DynamicLoadSegment {
    virtual_address: 0x401000,
    flags: SegmentFlags::READ_EXECUTE,
    memory_size: code.len() as u64,
    data: code,
});
let bytes = image.to_bytes().expect("valid dynamic ELF layout");
```

For external calls, add names to `imports` and the actual library SONAMEs to
`needed_libraries` (for example `libc.so.6`, rather than `c`). `layout()?` returns
`DynamicLayout::got_address(name)` for each unique import. Reserve the code and
all other input segments first, obtain the layout, then patch the caller's GOT
calls without changing layout inputs. Recompute after changing segment count,
metadata address, interpreter, library names or imports. The writer does not
create call stubs, enforce call displacement ranges or generate libc startup.

Imports and dependencies are deduplicated separately, retaining first occurrence
order. Symbols are unversioned, global undefined functions with default visibility;
resolution and missing DSO/symbol errors belong to the system loader. There is no
DSO parsing, library-name conversion, object/archive linker, PIE or lazy PLT.

## Generated layout and verification

The read-only metadata LOAD maps the ELF/program headers, interpreter, dynstr,
dynsym (including the null symbol), SysV hash and RELA table. A separate writable,
nonexecutable LOAD contains the dynamic table and zero-initialized GOT.
`R_X86_64_GLOB_DAT` resolves each GOT slot before entry. `DF_BIND_NOW` and
`DF_1_NOW` declare eager binding; `DT_DEBUG` is writable during loader startup.
The whole writable metadata LOAD is page-padded and covered by `PT_GNU_RELRO`,
so the loader can protect every GOT slot without protecting mutable user data.
`PT_GNU_STACK` requests a nonexecutable stack. There are no text relocations.

The SysV hash uses one bucket with a valid symbol chain; lookup is linear in the
number of imports. Section headers describe the same generated tables and input
segments (`.loadN` and `.bssN`), enabling inspection with `readelf`.

Run from the workspace's Cargo root:

```sh
cargo test --offline -p neco-rs-elf
cargo fmt --all -- --check
```

The portable tests independently read ELF headers, section links, symbol/hash
lookups, dynamic tags, relocations and segment bounds, including multi-page GOTs.
Linux x86-64 tests require glibc at `/lib64/ld-linux-x86-64.so.2` and GNU `readelf`;
missing tools are test failures, not silent skips. They run generated machine code
without a compiler, assembler, linker or GPU: libc `strlen` and `write`, BSS zero
fill, import-free execution, eager missing-symbol failures and actual RELRO write
protection. These fixtures do not validate a complete libc-start transition.
The implementation was verified with glibc 2.44 and GNU Binutils 2.47; other Linux
x86-64 glibc installations are not individually verified.

## References

- [System V ELF program headers](https://gabi.xinuos.com/elf/07-pheader.html)
- [System V ELF dynamic linking and SysV hash](https://gabi.xinuos.com/elf/08-dynamic.html)
- [x86-64 psABI object files and relocations](https://gitlab.com/x86-psABIs/x86-64-ABI/-/raw/master/x86-64-ABI/object-files.tex)
- [glibc x86-64 relocation handling](https://github.com/bminor/glibc/blob/master/sysdeps/x86_64/dl-machine.h)
- [glibc RELRO protection](https://github.com/bminor/glibc/blob/master/elf/dl-reloc.c)
- [Linux ELF loading and input limits](https://github.com/torvalds/linux/blob/master/fs/binfmt_elf.c)
