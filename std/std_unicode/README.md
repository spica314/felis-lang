# Official Unicode classification

`std_unicode::category::{is_letter,is_number}` accepts an `i32` Unicode scalar
and returns `bool`. L includes Lu/Ll/Lt/Lm/Lo; N includes Nd/Nl/No, including
nondecimal numbers. Negative values, values above U+10FFFF, surrogates and
unassigned code points return false. UTF-8 decoding remains in `std_core::utf8`.
`std_unicode::unicode_version ()` returns the immutable static bytes `16.0.0`.
`category::is_white_space` uses the separate official White_Space property.

The predicates search immutable static intervals without allocating memory.
`category::ranges ()` and `smollm2::ranges ()` are ownership-preserving internal
adapters for existing tokenizer owners: each returns a fresh linear array of
(start,end,kind) triples, with 0=other, 1=L, 2=N, 3=White_Space. Tokenizers create
that adapter once when loading, return the owner from encode/decode, and free it
explicitly. Calling a predicate never creates an adapter.

## Compatibility

GPT-2 uses Unicode 16.0.0. The tokenizers 0.20.3 compatibility
reference uses ByteLevel L/N/White_Space from Unicode 14.0.0 and Digits N from
Unicode 15.0.0. `std_unicode::smollm2` explicitly preserves L14/N15/White_Space14;
it is not an alias for the current profile. The versioned official inputs and
manifest define these current profiles. The generated intervals are checked
exhaustively against those inputs.

Case folding is a separate property: the generator reads official
`CaseFolding.txt` and verifies that simple folding for the model contraction
letters `strvemld` admits exactly their ASCII capitals and U+017F (long s).
The tokenizers keep their existing model-specific piece splitting. This package
does not provide a general regex engine, normalization, XID or grapheme APIs.

## Offline generation and verification

From the published `felis-lang/` root:

```sh
python3 -B std/std_unicode/tools/generate.py
python3 -B std/std_unicode/tools/generate.py --check
python3 -B std/std_unicode/tools/test_generate.py
cargo test --offline -p neco-rs --test runtime_fixtures std_unicode
```

Only Python's standard library is used for generation. The host Python Unicode
database and third-party tokenizer/regex engines do not supply classifications.
The manifest pins input URLs, versions, actual SHA-256 values and generator
version. The checked-in inputs support offline regeneration. First/Last records
are validated and expanded before normalization into complete, ordered intervals,
including other/unassigned regions. Corrupt, missing or hash-mismatched inputs
fail rather than falling back to another Unicode database.

Acquisition is an explicit separate operation: `tools/fetch.py --output-dir DIR`
fetches only manifest URLs, checks their hashes and creates files exclusively.
It never runs during a build, ordinary test or regeneration. A Unicode version
update requires an intentional manifest/input/generation/compatibility review.

## Data, generated files and licenses

The full notice is [UNICODE-LICENSE.txt](UNICODE-LICENSE.txt), SPDX identifier
`Unicode-3.0`. Unicode version numbers and license version numbers are distinct.
The notice was downloaded on 2026-10-30 from the official license URL and is
preserved byte-for-byte with its SHA-256 in the manifest. The versioned official
ReadMe files and property-file headers point to Unicode's terms of use. Those
terms identify Unicode data files under `/Public/` and apply Unicode License v3.
Generation depends on the vendored, hashed inputs, not a mutable live license
page or a host's Unicode version.

| Files | Origin and applicable notice |
| --- | --- |
| `data/{14.0.0,15.0.0,16.0.0}/UnicodeData.txt` | Official Unicode General_Category data; full Unicode notice above |
| `data/*/PropList.txt` | Official White_Space and other properties; full Unicode notice above |
| `data/*/CaseFolding.txt` | Official folding data; full Unicode notice above |
| `data/*/ReadMe.txt` | Official version and terms reference; full Unicode notice above |
| `src/data16.fe` | Generated Unicode16 L/N/White_Space; Unicode-3.0 |
| `src/data_smollm2.fe` | Generated L14/N15/White_Space14 compatibility data; Unicode-3.0 |
| `src/{lib,category,smollm2,search}.fe`, `tools/*.py` | Original API, search and tooling; project MIT OR Apache-2.0 |
| Reference wheel's generated regex classes and numeric predicate | Derived from the same official inputs; wheel includes `felis-unicode-LICENSE.txt` |

The root project license remains MIT OR Apache-2.0. Model weights, vocabularies,
merges and model license conditions are separate and are not bundled here.
