use super::*;

const CODE_VIRTUAL_ADDRESS: u64 = 0x401000;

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
fn rejects_invalid_external_calls_and_symbols() {
    for (code, offsets, symbol) in [
        (vec![0xc3], vec![0], "puts"),
        (vec![0xe8, 0, 0, 0, 0], vec![usize::MAX], "puts"),
        (vec![0xe8, 0, 0, 0, 0], vec![1], "puts"),
        (vec![0x90, 0, 0, 0, 0], vec![0], "puts"),
        (vec![0xe8, 1, 0, 0, 0], vec![0], "puts"),
        (vec![0xe8, 0, 0, 0, 0], vec![0, 0], "puts"),
        (vec![0xe8, 0xe8, 0, 0, 0, 0], vec![0, 1], "puts"),
        (vec![0xe8, 0, 0, 0, 0], vec![0], ""),
        (vec![0xe8, 0, 0, 0, 0], vec![0], "bad\0name"),
    ] {
        let mut image = image(code);
        image.external_calls = offsets
            .into_iter()
            .map(|offset| ExternalCall { offset, symbol })
            .collect();
        assert!(build_linux_x86_64_libc_start_executable(&image, &[]).is_err());
    }
    assert!(build_linux_x86_64_libc_start_executable(&image(vec![]), &[]).is_err());
    for soname in ["", "libc\0.so"] {
        assert!(matches!(
            emit_linux_x86_64_libc_start_executable(&image(vec![0xc3]), &[soname.into()]),
            Err(Error::DynamicElf(_))
        ));
    }
}

#[test]
fn rejects_overflow_and_unreachable_got() {
    let mut overflow = image(vec![0xc3]);
    overflow.code_virtual_address = u64::MAX;
    assert!(build_linux_x86_64_libc_start_executable(&overflow, &[]).is_err());
    assert!(
        rel32(0x401000, 0x90000000)
            .unwrap_err()
            .to_string()
            .contains("signed 32-bit")
    );
}

#[test]
fn relative_branches_accept_only_exact_signed_32_bit_range() {
    let next = 0x90000000;
    for displacement in [i32::MIN, i32::MAX, 0] {
        let target = (next as i128 + i128::from(displacement)) as u64;
        assert_eq!(rel32(next, target).unwrap(), displacement.to_le_bytes());
    }
    for displacement in [i128::from(i32::MIN) - 1, i128::from(i32::MAX) + 1] {
        assert!(rel32(next, (next as i128 + displacement) as u64).is_err());
    }
    assert!(rel32(u64::MAX, 0).is_err());
}

#[test]
fn patches_only_external_displacements_and_deduplicates_imports() {
    let mut image = image(vec![0x90; 8]);
    call(&mut image, "unknown_future_import");
    image.code.push(0x90);
    call(&mut image, "puts");
    call(&mut image, "unknown_future_import");
    image.code.push(0xc3);
    image.external_calls.reverse();
    let elf = build_linux_x86_64_libc_start_executable(&image, &["libc.so.6".into()]).unwrap();
    assert_eq!(elf.imports, [START_MAIN, "unknown_future_import", "puts"]);
    let code = &elf.load_segments[0].data;
    for (offset, byte) in image.code.iter().enumerate() {
        if !image
            .external_calls
            .iter()
            .any(|call| (call.offset + 1..call.offset + 5).contains(&offset))
        {
            assert_eq!(code[offset], *byte);
        }
    }
    let destinations = image
        .external_calls
        .iter()
        .filter(|call| call.symbol == "unknown_future_import")
        .map(|call| {
            let relative =
                i32::from_le_bytes(code[call.offset + 1..call.offset + 5].try_into().unwrap());
            (call.offset + 5) as i64 + i64::from(relative)
        })
        .collect::<Vec<_>>();
    assert_eq!(destinations[0], destinations[1]);
    assert_eq!(
        elf.to_bytes().unwrap(),
        build_linux_x86_64_libc_start_executable(&image, &["libc.so.6".into()])
            .unwrap()
            .to_bytes()
            .unwrap()
    );
}

#[test]
fn large_data_does_not_overlap_metadata() {
    let mut large = image(vec![0xb8, 42, 0, 0, 0, 0xc3]);
    large.data = vec![b'x'; 0x1001000]; // exceeds the old fixed data/argv capacity
    let elf = build_linux_x86_64_libc_start_executable(&large, &[]).unwrap();
    assert!(
        elf.metadata_virtual_address
            >= elf.load_segments[1].virtual_address + large.data.len() as u64
    );
    large.requires_argv = true;
    assert!(build_linux_x86_64_libc_start_executable(&large, &[]).is_ok());
}
