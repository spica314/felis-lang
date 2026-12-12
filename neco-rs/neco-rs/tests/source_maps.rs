use neco_rs::{compile_path_to_elf, compile_path_to_elf_with_source_map, run_cli};
use neco_rs_json::JsonValue as J;
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    sync::atomic::{AtomicUsize, Ordering},
};
struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let path = std::env::temp_dir().join(format!(
            "felis-source-map-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
    fn package(&self, name: &str, native: bool) -> PathBuf {
        let path = self.0.join(name);
        fs::create_dir_all(path.join("src")).unwrap();
        fs::write(
            path.join("neco-package.json"),
            format!(
                "{{\"name\":\"source-map-test\",\"felis-bin-entrypoints\":[\"src/main.fe\"]{}}}",
                if native {
                    ",\"native-link-mode\":\"libc-start\""
                } else {
                    ""
                }
            ),
        )
        .unwrap();
        fs::write(path.join("src/main.fe"), "// 猫\r\n#entrypoint main;\r\n#fn helper : (x : i32) -> i32 { x }\r\n#fn main : () { #let x = helper 37i32; #if i32_eq x 37i32 { () } #else { () }; () }\r\n").unwrap();
        path
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
fn get<'a>(j: &'a J, name: &str) -> &'a J {
    let J::Object(es) = j else {
        panic!("object expected")
    };
    &es.iter().find(|e| e.key == name).unwrap().value
}
fn array(j: &J) -> &[J] {
    let J::Array(xs) = j else {
        panic!("array expected")
    };
    xs
}
fn number(j: &J) -> u64 {
    let J::Number(n) = j else {
        panic!("number expected")
    };
    n.parse().unwrap()
}
fn text(j: &J) -> &str {
    let J::String(s) = j else {
        panic!("string expected")
    };
    s
}
fn sha256(path: &Path) -> String {
    let result = Command::new("sha256sum").arg(path).output().unwrap();
    assert!(result.status.success());
    String::from_utf8(result.stdout)
        .unwrap()
        .split_whitespace()
        .next()
        .unwrap()
        .to_string()
}
#[test]
fn public_api_cli_ranges_hashes_roots_and_publication_failure() {
    let temp = Temp::new();
    for native in [false, true] {
        let package = temp.package(if native { "native" } else { "kernel" }, native);
        let ordinary = temp.0.join("ordinary");
        let mapped = temp.0.join("mapped");
        let sidecar = temp.0.join("map.json");
        compile_path_to_elf(&package, &ordinary).unwrap();
        compile_path_to_elf_with_source_map(&package, &mapped, &sidecar).unwrap();
        assert_eq!(fs::read(&ordinary).unwrap(), fs::read(&mapped).unwrap());
        assert_eq!(Command::new(&mapped).status().unwrap().code(), Some(0));
        let json = fs::read_to_string(&sidecar).unwrap();
        let (_, map) = neco_rs_json::parse(&json).unwrap();
        assert_eq!(number(get(&map, "version")), 1);
        assert_eq!(text(get(&map, "elf_sha256")), sha256(&mapped));
        assert!(!json.contains(temp.0.to_str().unwrap()));
        let sources = array(get(&map, "sources"));
        assert!(
            sources
                .iter()
                .any(|s| text(get(s, "logical_name")) == "source-map-test/src/main.fe")
        );
        assert!(
            sources
                .iter()
                .any(|s| text(get(s, "sha256")) == sha256(&package.join("src/main.fe")))
        );
        let segments = array(get(&map, "segments"));
        let ranges = array(get(&map, "ranges"));
        assert!(!ranges.is_empty());
        for r in ranges {
            let segment = segments
                .iter()
                .find(|s| number(get(s, "id")) == number(get(r, "segment")))
                .unwrap();
            assert!(
                number(get(r, "offset")) + number(get(r, "length"))
                    <= number(get(segment, "length"))
            );
            assert_eq!(get(r, "elided"), &J::Boolean(number(get(r, "length")) == 0));
        }
        assert!(ranges.iter().any(|r| get(r, "subject") != &J::Null));
        assert!(
            ranges
                .iter()
                .any(|r| get(r, "generated_reason") == &J::String("startup shim".into()))
        );
        let args = vec![
            "neco-rs".into(),
            "build".into(),
            package.display().to_string(),
            "-o".into(),
            mapped.display().to_string(),
            "--source-map".into(),
            sidecar.display().to_string(),
        ];
        assert_eq!(run_cli(args).unwrap(), 0);
        assert_eq!(fs::read(&ordinary).unwrap(), fs::read(&mapped).unwrap());
        let before = fs::read(&mapped).unwrap();
        let bad_map = temp.0.join("directory-map");
        fs::create_dir_all(&bad_map).unwrap();
        assert!(compile_path_to_elf_with_source_map(&package, &mapped, &bad_map).is_err());
        assert_eq!(fs::read(&mapped).unwrap(), before);
        assert!(compile_path_to_elf_with_source_map(&package, &mapped, &mapped).is_err());
        assert_eq!(fs::read(&mapped).unwrap(), before);
        // A different file cannot reuse this map merely by occupying the ELF path.
        fs::write(&mapped, b"different executable bytes").unwrap();
        assert_ne!(text(get(&map, "elf_sha256")), sha256(&mapped));
        // Moving the same source package to a different host root preserves its map.
        let copied = temp
            .0
            .join(if native { "native-copy" } else { "kernel-copy" });
        fs::create_dir_all(copied.join("src")).unwrap();
        for path in ["neco-package.json", "src/main.fe"] {
            fs::copy(package.join(path), copied.join(path)).unwrap();
        }
        compile_path_to_elf_with_source_map(&copied, &mapped, &sidecar).unwrap();
        assert_eq!(fs::read_to_string(&sidecar).unwrap(), json);
    }
}

#[test]
fn type_alias_expansion_keeps_the_use_site_file_and_qualified_path_range() {
    let temp = Temp::new();
    let package = temp.package("alias-use", false);
    let source = "#pub #mod definitions;\n#entrypoint main;\n#fn identity : (t : Type[0]) -> (x : t) -> t { x }\n#fn main : () { #let x = identity definitions::Alias 37i32; () }\n";
    fs::write(package.join("src/main.fe"), source).unwrap();
    fs::write(
        package.join("src/definitions.fe"),
        format!(
            "{}#bind_builtin \"i32\" #as i32;\n#pub #use i32;\n#pub #type_alias Alias = i32;\n",
            "\n".repeat(80)
        ),
    )
    .unwrap();
    let output = temp.0.join("alias");
    let map_path = temp.0.join("alias.json");
    compile_path_to_elf_with_source_map(&package, &output, &map_path).unwrap();
    let (_, map) = neco_rs_json::parse(&fs::read_to_string(map_path).unwrap()).unwrap();
    let main_id = number(get(
        array(get(&map, "sources"))
            .iter()
            .find(|f| text(get(f, "logical_name")) == "source-map-test/src/main.fe")
            .unwrap(),
        "id",
    ));
    let start = source.find("definitions::Alias").unwrap() as u64;
    assert!(array(get(&map, "origins")).iter().any(|o| {
        let span = get(get(o, "origin"), "span");
        span != &J::Null
            && number(get(span, "file")) == main_id
            && number(get(span, "start")) == start
            && number(get(span, "end")) == start + "definitions::Alias".len() as u64
    }));
}

#[test]
fn implementation_body_keeps_its_declaring_file_after_dispatch_renaming() {
    let temp = Temp::new();
    let input =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/trait-implementations");
    let path = temp.0.join("trait.json");
    compile_path_to_elf_with_source_map(&input, &temp.0.join("trait"), &path).unwrap();
    let (_, map) = neco_rs_json::parse(&fs::read_to_string(path).unwrap()).unwrap();
    let contexts: Vec<_> = array(get(&map, "checked_contexts"))
        .iter()
        .filter(|c| text(get(c, "declaration")).contains("$impl$"))
        .collect();
    assert!(!contexts.is_empty());
    for context in contexts {
        let id = number(get(context, "id"));
        assert!(array(get(&map, "origins")).iter().any(|o| {
            let subject = get(o, "subject");
            text(get(subject, "kind")) == "checked-node"
                && number(get(subject, "context")) == id
                && get(get(o, "origin"), "span") != &J::Null
        }));
    }
}
