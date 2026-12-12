use super::support::*;
use std::fs;

// Independent parser: does not use the Python generator or its interval table.
fn direct_categories(version: &str) -> Vec<u8> {
    let source = fs::read_to_string(
        repo_root().join(format!("std/std_unicode/data/{version}/UnicodeData.txt")),
    )
    .unwrap();
    let mut result = vec![0; 0x110000];
    let mut first = None;
    for line in source.lines() {
        let fields: Vec<_> = line.split(';').collect();
        let cp = usize::from_str_radix(fields[0], 16).unwrap();
        let kind = match fields[2].as_bytes()[0] {
            b'L' => 1,
            b'N' => 2,
            _ => 0,
        };
        if fields[1].ends_with(", First>") {
            first = Some(cp);
        } else if fields[1].ends_with(", Last>") {
            result[first.take().unwrap()..=cp].fill(kind);
        } else {
            result[cp] = kind;
        }
    }
    result
}

#[test]
fn std_unicode_public_api_matches_independent_ucd_oracle_all_code_points() {
    let output = run_fixture_output(
        &repo_root().join("tests/testcases/std-unicode"),
        "std-unicode",
    );
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(output.stdout.len(), 0x110000 * 4);
    let current = direct_categories("16.0.0");
    let letters = direct_categories("14.0.0");
    let numbers = direct_categories("15.0.0");
    for cp in 0..0x110000 {
        let expected = [
            u8::from(current[cp] == 1),
            u8::from(current[cp] == 2),
            u8::from(letters[cp] == 1),
            u8::from(numbers[cp] == 2),
        ];
        assert_eq!(&output.stdout[cp * 4..cp * 4 + 4], &expected, "U+{cp:04X}");
    }
}
