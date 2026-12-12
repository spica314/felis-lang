//! Versioned, opt-in CPU source sidecar. This is not DWARF or a disassembly map.
use crate::{Error, Result, core_ir as c};
use std::fmt::Write;

use neco_rs_codegen::CodeRange;
fn invalid(s: impl Into<String>) -> Error {
    Error::Unsupported(format!("source map: {}", s.into()))
}
fn quoted(s: &str) -> String {
    let mut out = String::from("\"");
    for ch in s.chars() {
        match ch {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if c < ' ' => {
                write!(out, "\\u{:04x}", c as u32).unwrap();
            }
            c => out.push(c),
        }
    }
    out.push('"');
    out
}
fn span(span: c::SourceSpan) -> String {
    format!(
        "{{\"file\":{},\"start\":{},\"end\":{}}}",
        span.file.0, span.start, span.end
    )
}
fn origin(origin: &c::SourceOrigin) -> String {
    format!(
        "{{\"span\":{},\"generated_reason\":{},\"supplementary\":[{}],\"supplementary_omitted\":{}}}",
        origin.span.map(span).unwrap_or_else(|| "null".into()),
        origin
            .generated_reason
            .as_deref()
            .map(quoted)
            .unwrap_or_else(|| "null".into()),
        origin
            .supplementary
            .iter()
            .copied()
            .map(span)
            .collect::<Vec<_>>()
            .join(","),
        origin.supplementary_omitted
    )
}
fn subject(subject: c::SourceSubject) -> String {
    use c::SourceSubject::*;
    match subject {
        CheckedTypeArgument(context, node, i) => format!(
            "{{\"kind\":\"checked-type-argument\",\"context\":{context},\"node\":{node},\"index\":{i}}}"
        ),
        CheckedNode(context, i) => format!(
            "{{\"kind\":\"checked-node\",\"context\":{},\"index\":{}}}",
            context, i
        ),
        Function(f) => format!("{{\"kind\":\"function\",\"function\":{}}}", f.0),
        Block(b) | Terminator(b) => format!(
            "{{\"kind\":\"{}\",\"function\":{},\"block\":{}}}",
            if matches!(subject, Block(_)) {
                "block"
            } else {
                "terminator"
            },
            b.function.0,
            b.index
        ),
        Instruction(b, i) | Edge(b, i) => format!(
            "{{\"kind\":\"{}\",\"function\":{},\"block\":{},\"index\":{}}}",
            if matches!(subject, Instruction(..)) {
                "instruction"
            } else {
                "edge"
            },
            b.function.0,
            b.index,
            i
        ),
        Region(r) => format!(
            "{{\"kind\":\"region\",\"function\":{},\"index\":{}}}",
            r.function.0, r.index
        ),
    }
}
/// Locate the final executable PT_LOAD containing the generated image. Offsets
/// are relative to that segment, not the ELF header, file or virtual address.
fn code_segment(elf: &[u8], base: u64, image_length: usize) -> Result<(usize, u64, u64, u64)> {
    let word = |offset: usize| -> Result<u64> {
        Ok(u64::from_le_bytes(
            elf.get(offset..offset + 8)
                .ok_or_else(|| invalid("truncated ELF"))?
                .try_into()
                .unwrap(),
        ))
    };
    if elf.get(..6) != Some(b"\x7fELF\x02\x01") {
        return Err(invalid("expected little-endian ELF64"));
    }
    let phoff = usize::try_from(word(32)?).map_err(|_| invalid("ELF header offset overflow"))?;
    let size = u16::from_le_bytes(
        elf.get(54..56)
            .ok_or_else(|| invalid("truncated ELF"))?
            .try_into()
            .unwrap(),
    ) as usize;
    let count = u16::from_le_bytes(
        elf.get(56..58)
            .ok_or_else(|| invalid("truncated ELF"))?
            .try_into()
            .unwrap(),
    ) as usize;
    if size != 56 {
        return Err(invalid("unexpected program-header size"));
    }
    for i in 0..count {
        let p = phoff
            .checked_add(
                i.checked_mul(size)
                    .ok_or_else(|| invalid("header overflow"))?,
            )
            .ok_or_else(|| invalid("header overflow"))?;
        let header = elf
            .get(p..p + 56)
            .ok_or_else(|| invalid("truncated program header"))?;
        let kind = u32::from_le_bytes(header[..4].try_into().unwrap());
        let flags = u32::from_le_bytes(header[4..8].try_into().unwrap());
        let address = word(p + 16)?;
        let length = word(p + 32)?;
        let file_offset = word(p + 8)?;
        if kind == 1
            && flags & 1 != 0
            && base >= address
            && base.checked_add(image_length as u64).is_some_and(|end| {
                address
                    .checked_add(length)
                    .is_some_and(|limit| end <= limit)
            })
        {
            return Ok((i, address, file_offset, length));
        }
    }
    Err(invalid(
        "generated code is not contained in an executable load segment",
    ))
}

pub(crate) fn sidecar(
    module: &c::Module,
    elf: &[u8],
    image_length: usize,
    ranges: &[CodeRange],
) -> Result<String> {
    module.validate_source_metadata().map_err(invalid)?;
    let base = crate::codegen::CODE_VIRTUAL_ADDRESS;
    let (segment, address, file_offset, length) = code_segment(elf, base, image_length)?;
    let delta = base - address;
    let mut out = format!(
        "{{\"version\":1,\"elf_sha256\":{},\"segments\":[{{\"id\":{segment},\"virtual_address\":{address},\"file_offset\":{file_offset},\"length\":{length}}}],\"sources\":[",
        quoted(&sha256(elf))
    );
    for (i, file) in module.source_map.files().iter().enumerate() {
        if i > 0 {
            out.push(',');
        }
        write!(
            out,
            "{{\"id\":{i},\"logical_name\":{},\"sha256\":{},\"bytes\":{}}}",
            quoted(&file.logical_name),
            quoted(&sha256(file.source.text().as_bytes())),
            file.source.text().len()
        )
        .unwrap();
    }
    out.push_str("],\"checked_contexts\":[");
    for (i, (id, name)) in module.source_contexts.iter().enumerate() {
        if i > 0 {
            out.push(',');
        }
        write!(out, "{{\"id\":{id},\"declaration\":{}}}", quoted(name)).unwrap();
    }
    out.push_str("],\"origins\":[");
    for (i, (s, o)) in module.source_origins.iter().enumerate() {
        if i > 0 {
            out.push(',');
        }
        write!(
            out,
            "{{\"subject\":{},\"origin\":{}}}",
            subject(*s),
            origin(o)
        )
        .unwrap();
    }
    out.push_str("],\"checked_node_links\":[");
    for (i, (s, n)) in module.source_node_links.iter().enumerate() {
        if i > 0 {
            out.push(',');
        }
        write!(
            out,
            "{{\"subject\":{},\"checked_node\":{}}}",
            subject(*s),
            subject(*n)
        )
        .unwrap();
    }
    out.push_str("],\"elided_checked_nodes\":[");
    let linked: std::collections::BTreeSet<_> =
        module.source_node_links.values().copied().collect();
    let mut first = true;
    for s in module
        .source_origins
        .keys()
        .filter(|s| matches!(s, c::SourceSubject::CheckedNode(..)) && !linked.contains(s))
    {
        if !first {
            out.push(',');
        }
        first = false;
        out.push_str(&subject(*s));
    }
    out.push_str("],\"ranges\":[");
    for (i, r) in ranges.iter().enumerate() {
        if r.offset
            .checked_add(r.length)
            .is_none_or(|end| end > image_length)
        {
            return Err(invalid("code range outside generated image"));
        }
        if let Some(s) = r.subject
            && !module.source_origins.contains_key(&s)
        {
            return Err(invalid("range has no source metadata subject"));
        }
        if i > 0 {
            out.push(',');
        }
        write!(out, "{{\"subject\":{},\"generated_reason\":{},\"segment\":{segment},\"offset\":{},\"length\":{},\"elided\":{}}}", r.subject.map(subject).unwrap_or_else(|| "null".into()), r.reason.map(quoted).unwrap_or_else(|| "null".into()), delta + r.offset as u64, r.length, r.length == 0).unwrap();
    }
    // Native startup and import stubs are appended without moving image code.
    if delta + (image_length as u64) < length {
        if !ranges.is_empty() {
            out.push(',');
        }
        write!(out, "{{\"subject\":null,\"generated_reason\":\"native startup and import stubs\",\"segment\":{segment},\"offset\":{},\"length\":{},\"elided\":false}}", delta + image_length as u64, length - delta - image_length as u64).unwrap();
    }
    out.push_str("]}\n");
    Ok(out)
}

/// SHA-256 over the exact emitted bytes. No external process or dependency.
fn sha256(bytes: &[u8]) -> String {
    const K: [u32; 64] = [
        0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4,
        0xab1c5ed5, 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe,
        0x9bdc06a7, 0xc19bf174, 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f,
        0x4a7484aa, 0x5cb0a9dc, 0x76f988da, 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7,
        0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967, 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc,
        0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b,
        0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070, 0x19a4c116,
        0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
        0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7,
        0xc67178f2,
    ];
    let mut h = [
        0x6a09e667u32,
        0xbb67ae85,
        0x3c6ef372,
        0xa54ff53a,
        0x510e527f,
        0x9b05688c,
        0x1f83d9ab,
        0x5be0cd19,
    ];
    let mut data = bytes.to_vec();
    data.push(0x80);
    while data.len() % 64 != 56 {
        data.push(0);
    }
    data.extend_from_slice(&(bytes.len() as u64).wrapping_mul(8).to_be_bytes());
    for chunk in data.as_chunks::<64>().0 {
        let mut w = [0u32; 64];
        for (i, word) in chunk.as_chunks::<4>().0.iter().enumerate() {
            w[i] = u32::from_be_bytes(*word);
        }
        for i in 16..64 {
            let a = w[i - 15].rotate_right(7) ^ w[i - 15].rotate_right(18) ^ (w[i - 15] >> 3);
            let b = w[i - 2].rotate_right(17) ^ w[i - 2].rotate_right(19) ^ (w[i - 2] >> 10);
            w[i] = w[i - 16]
                .wrapping_add(a)
                .wrapping_add(w[i - 7])
                .wrapping_add(b);
        }
        let [mut a, mut b, mut c, mut d, mut e, mut f, mut g, mut hh] = h;
        for i in 0..64 {
            let s1 = e.rotate_right(6) ^ e.rotate_right(11) ^ e.rotate_right(25);
            let t1 = hh
                .wrapping_add(s1)
                .wrapping_add((e & f) ^ (!e & g))
                .wrapping_add(K[i])
                .wrapping_add(w[i]);
            let s0 = a.rotate_right(2) ^ a.rotate_right(13) ^ a.rotate_right(22);
            let t2 = s0.wrapping_add((a & b) ^ (a & c) ^ (b & c));
            hh = g;
            g = f;
            f = e;
            e = d.wrapping_add(t1);
            d = c;
            c = b;
            b = a;
            a = t1.wrapping_add(t2);
        }
        for (x, y) in h.iter_mut().zip([a, b, c, d, e, f, g, hh]) {
            *x = x.wrapping_add(y);
        }
    }
    h.iter().map(|w| format!("{w:08x}")).collect()
}

/// Stage both files before changing either destination. Remove the previous map
/// before replacing the ELF, so partial publication never leaves an old map
/// beside a new executable. There is no cross-file atomicity guarantee.
pub(crate) fn publish(
    output: &std::path::Path,
    elf: &[u8],
    map: &std::path::Path,
    json: &[u8],
) -> Result<()> {
    use std::{
        fs,
        io::Write,
        path::{Path, PathBuf},
        sync::atomic::{AtomicU64, Ordering},
    };
    static SEQUENCE: AtomicU64 = AtomicU64::new(0);
    let io = |path: &Path, source| Error::Io {
        path: Some(path.to_path_buf()),
        source,
    };
    fn parent(path: &Path) -> &Path {
        path.parent()
            .filter(|p| !p.as_os_str().is_empty())
            .unwrap_or(Path::new("."))
    }
    for path in [output, map] {
        fs::create_dir_all(parent(path)).map_err(|e| io(path, e))?;
    }
    let resolved = |path: &Path| -> Result<PathBuf> {
        Ok(fs::canonicalize(parent(path))
            .map_err(|e| io(path, e))?
            .join(
                path.file_name()
                    .ok_or_else(|| invalid("output must name a file"))?,
            ))
    };
    if resolved(output)? == resolved(map)? {
        return Err(invalid("ELF and source map must have different paths"));
    }
    let mut staged = Vec::new();
    let result = (|| {
        for (path, bytes) in [(output, elf), (map, json)] {
            let n = SEQUENCE.fetch_add(1, Ordering::Relaxed);
            let temporary =
                parent(path).join(format!(".felis-source-map-{}-{n}.tmp", std::process::id()));
            let mut file = fs::OpenOptions::new()
                .write(true)
                .create_new(true)
                .open(&temporary)
                .map_err(|e| io(&temporary, e))?;
            staged.push(temporary.clone());
            file.write_all(bytes).map_err(|e| io(&temporary, e))?;
        }
        crate::cli::set_output_executable(&staged[0])?;
        match fs::remove_file(map) {
            Ok(()) => (),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => (),
            Err(e) => return Err(io(map, e)),
        }
        fs::rename(&staged[0], output).map_err(|e| io(output, e))?;
        fs::rename(&staged[1], map).map_err(|e| io(map, e))?;
        Ok(())
    })();
    for path in staged {
        let _ = fs::remove_file(path);
    }
    result
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn hash_vectors_and_json_escape() {
        assert_eq!(
            sha256(b""),
            "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        );
        assert_eq!(
            sha256(b"abc"),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        );
        assert_eq!(
            sha256(&vec![b'a'; 1_000_000]),
            "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0"
        );
        assert_eq!(quoted("\"\\\n\r\t\0猫"), "\"\\\"\\\\\\n\\r\\t\\u0000猫\"");
        assert!(code_segment(b"bad", 0, 0).is_err());
    }
}
