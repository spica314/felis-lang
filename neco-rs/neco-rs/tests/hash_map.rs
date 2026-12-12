#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use neco_rs::{compile_path_to_elf, run_cli};
use std::{fs, path::PathBuf, process::Command};
fn root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..")
}
fn field(report: &str, name: &str) -> usize {
    report
        .split_once(&format!("\"{name}\": "))
        .unwrap()
        .1
        .split([',', '}'])
        .next()
        .unwrap()
        .trim()
        .parse()
        .unwrap()
}
fn trace(binary: &std::path::Path, site: usize, live: usize, sites: bool) -> std::process::Output {
    let mut command = Command::new("python3");
    command
        .arg(root().join("tests/testcases/owned-memory/trace.py"))
        .arg(binary)
        .arg(site.to_string())
        .arg(live.to_string())
        .arg("--program-only");
    if sites {
        command.arg("--allocation-sites");
    }
    let output = command.output().unwrap();
    assert!(output.status.success(), "{output:?}");
    output
}
// Each expansion is a libtest job; no inner worker pool or shared outputs.
macro_rules! fixture {
    ($kernel:ident, $libc:ident, $source:literal) => {
        fixture!($kernel, $libc, $source, 0, 1);
    };
    ($kernel:ident, $libc:ident, $source:literal, $shard:expr, $shards:expr) => {
        #[test]
        fn $kernel() {
            run_source($source, false, $shard, $shards);
        }
        #[test]
        fn $libc() {
            run_source($source, true, $shard, $shards);
        }
    };
}
fixture!(hash_map_main_kernel, hash_map_main_libc, "main.fe");
fixture!(hash_map_strings_kernel, hash_map_strings_libc, "strings.fe");
fixture!(
    hash_map_recursive_kernel,
    hash_map_recursive_libc,
    "recursive.fe"
);
fixture!(
    hash_map_callbacks_kernel,
    hash_map_callbacks_libc,
    "callbacks.fe"
);
fixture!(
    hash_map_collision_kernel_enomem_0,
    hash_map_collision_libc_enomem_0,
    "collision.fe",
    0,
    2
);
fixture!(
    hash_map_collision_kernel_enomem_1,
    hash_map_collision_libc_enomem_1,
    "collision.fe",
    1,
    2
);
fixture!(hash_map_churn_kernel, hash_map_churn_libc, "churn.fe");
fixture!(hash_map_model_kernel, hash_map_model_libc, "model.fe");
fixture!(
    hash_map_access_strings_kernel,
    hash_map_access_strings_libc,
    "access-strings.fe"
);
fixture!(
    hash_map_access_rc_kernel,
    hash_map_access_rc_libc,
    "access-rc.fe"
);
fixture!(
    hash_map_access_finish_kernel,
    hash_map_access_finish_libc,
    "access-finish.fe"
);
fixture!(
    hash_map_access_count_kernel,
    hash_map_access_count_libc,
    "access-count.fe"
);

fn run_source(source: &str, native: bool, shard: usize, shards: usize) {
    assert!(shards > 0 && shard < shards);
    let temp = temp_dir();
    let package = temp.join(if native { "native" } else { "kernel" });
    fs::create_dir_all(&package).unwrap();
    fs::write(
        package.join("neco-package.json"),
        format!(
            r#"{{"name":"hash-map","felis-bin-entrypoints":["main.fe"]{}}}"#,
            if native {
                r#", "native-link-mode":"libc-start""#
            } else {
                ""
            }
        ),
    )
    .unwrap();
    fs::write(
        package.join("main.fe"),
        if matches!(source, "model.fe" | "collision.fe" | "churn.fe") {
            if source == "churn.fe" {
                churn_source()
            } else {
                model_source(source == "collision.fe")
            }
        } else {
            fs::read_to_string(root().join("tests/hash-map").join(source)).unwrap()
        },
    )
    .unwrap();
    let api = package.join("api");
    let cli = package.join("cli");
    let mut phase = Phase::new(source, native);
    compile_path_to_elf(&package, &api).unwrap();
    assert_eq!(
        run_cli(
            [
                "neco-rs",
                "build",
                package.to_str().unwrap(),
                "--output",
                cli.to_str().unwrap()
            ]
            .map(str::to_owned)
        )
        .unwrap(),
        0
    );
    assert_eq!(fs::read(&api).unwrap(), fs::read(&cli).unwrap());
    phase.mark("compile_api_cli");
    for binary in [&api, &cli] {
        assert_eq!(Command::new(binary).status().unwrap().code(), Some(37));
    }
    phase.mark("run_api_cli");
    if matches!(source, "recursive.fe" | "callbacks.fe" | "access-rc.fe") {
        let output = Command::new("python3")
            .arg(root().join("tests/testcases/owned-memory/trace-rc-counts.py"))
            .arg(&api)
            .args([
                if source == "callbacks.fe" {
                    "32,40"
                } else {
                    "32"
                },
                "--program-only",
            ])
            .output()
            .unwrap();
        assert!(output.status.success(), "{output:?}");
        let report = String::from_utf8(output.stdout).unwrap();
        for (key, expected) in if source == "callbacks.fe" {
            [("initializes", 10), ("retains", 5), ("releases", 15)]
        } else if source == "access-rc.fe" {
            [("initializes", 1), ("retains", 1), ("releases", 2)]
        } else {
            [("initializes", 6), ("retains", 1), ("releases", 7)]
        } {
            assert_eq!(field(&report, key), expected, "{report}");
        }
        eprintln!("MAP RC native={native}: {report}");
    }
    phase.mark("rc");
    let normal = trace(&api, 0, 0, true);
    let report = String::from_utf8(normal.stdout).unwrap();
    assert_eq!(field(&report, "exit"), 37);
    assert_eq!(field(&report, "live"), 0);
    assert_eq!(field(&report, "allocations"), field(&report, "frees"));
    eprintln!("MAP {source} native={native}: {report}");
    let sites = String::from_utf8(normal.stderr).unwrap();
    assert_eq!(sites.lines().count(), field(&report, "allocations"));
    phase.mark("allocation_trace");
    let mut visited = Vec::new();
    for (index, line) in sites.lines().enumerate() {
        let numbers = line
            .strip_prefix("allocation-site ")
            .unwrap()
            .split_whitespace()
            .map(|n| n.parse::<usize>().unwrap())
            .collect::<Vec<_>>();
        assert_eq!(numbers.len(), 3);
        // The observer's complete normal trace fixes the site domain 1..=N.
        assert_eq!(numbers[0], index + 1);
        if index % shards != shard {
            continue;
        }
        visited.push(numbers[0]);
        let fault = trace(&api, numbers[0], numbers[1], false);
        let report = String::from_utf8(fault.stdout).unwrap();
        assert_eq!(field(&report, "attempts"), numbers[0]);
        assert_eq!(field(&report, "live"), numbers[1]);
        if report.contains("\"signal\"") {
            assert_eq!(field(&report, "signal"), 4);
        } else {
            assert_eq!(field(&report, "exit"), 101);
        }
    }
    assert_eq!(
        visited.len(),
        (0..sites.lines().count())
            .filter(|i| i % shards == shard)
            .count()
    );
    phase.mark("enomem_sweep");
    if phase.enabled {
        eprintln!("MAP SWEEP {source} native={native} shard={shard}/{shards} sites={visited:?}");
    }
    fs::remove_dir_all(temp).unwrap();
}

// A plain association list supplies expectations without using a hash table.
fn model_source(collision: bool) -> String {
    let mut source = fs::read_to_string(root().join("tests/hash-map/header.fe")).unwrap();
    let (key_type, key_expr) = if collision {
        source.push_str("#use std_core::key::KeyEq; #use std_core::key::KeyHash; #use std_core::primitive::u64::u64; #struct Key : Type[0] { value : i32, } #impl KeyEq Key { #fn key_eq : (a : Key) -> (b : Key) -> (Key,Key,bool) {(a,b,i32_eq a.value b.value)} } #impl KeyHash Key { #fn key_hash : (k : Key) -> (Key,u64) {(k,7u64)} }\n");
        ("Key", "Key { value = KEYi32 }")
    } else {
        ("i32", "KEYi32")
    };
    source.push_str(&format!("#fn expect : (pair : Option ({key_type},i32)) -> (key : i32) -> (value : i32) -> (present : bool) -> bool {{ #match pair {{ Option::none _ => std_core::primitive::bool::bool_not present, Option::some _ pair => {{ #let (k,v) = pair; bool_and present (bool_and (i32_eq {} key) (i32_eq v value)) }}, }} }}\n", if collision {"k.value"} else {"k"}));
    source.push_str(&format!("#entrypoint main; #fn main : () #with IO {{ #let m = hash_map_new {key_type} i32 (); #let ok = true;\n"));
    let mut model: Vec<(i32, i32)> = Vec::new();
    let mut seed = 23u32;
    for step in 0..80 {
        seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        let key = if step == 20 {
            0
        } else if step == 21 {
            19
        } else if step < 20 {
            step
        } else {
            (seed % 25) as i32
        };
        let value = (seed % 1000) as i32;
        let op = if step == 20 {
            1
        } else if step == 21 || step < 20 {
            0
        } else {
            (seed >> 16) % 3
        };
        let position = model.iter().position(|p| p.0 == key);
        let previous = position.map(|p| model[p]);
        let expr = key_expr.replace("KEY", &key.to_string());
        match op {
            0 => {
                if let Some(p) = position {model[p] = (key,value)} else {model.push((key,value))}
                source.push_str(&format!("#let (m,p) = hash_map_insert {key_type} i32 m ({expr}) {value}i32; #let ok = bool_and ok (expect p {key}i32 {}i32 {});\n", previous.map_or(0,|p|p.1),previous.is_some()));
            }
            1 => {
                if let Some(p) = position {model.remove(p);}
                source.push_str(&format!("#let (m,q,p) = hash_map_remove {key_type} i32 m ({expr}); #let ok = bool_and ok (bool_and (i32_eq {} {key}i32) (expect p {key}i32 {}i32 {}));\n",if collision {"q.value"} else {"q"}, previous.map_or(0,|p|p.1),previous.is_some()));
            }
            _ => source.push_str(&format!("#let (m,q,found) = hash_map_contains_key {key_type} i32 m ({expr}); #let ok = bool_and ok (bool_and (i32_eq {} {key}i32) (#if found {{ {} }} #else {{ {} }}));\n",if collision {"q.value"} else {"q"},previous.is_some(),previous.is_none())),
        }
        source.push_str(&format!("#let (m,len) = hash_map_len {key_type} i32 m; #let ok = bool_and ok (i32_eq len {}i32);\n",model.len()));
    }
    for (key, value) in model {
        let expr = key_expr.replace("KEY", &key.to_string());
        source.push_str(&format!("#let (m,q,p) = hash_map_remove {key_type} i32 m ({expr}); #let ok = bool_and ok (expect p {key}i32 {value}i32 true);\n"));
    }
    source.push_str(&format!("#let (m,p) = hash_map_pop_entry {key_type} i32 m; #let ok = bool_and ok (expect p 0i32 0i32 false); #let (m,p) = hash_map_insert {key_type} i32 m ({}) 37i32; #let ok = bool_and ok (expect p 0i32 0i32 false); #let (m,p) = hash_map_pop_entry {key_type} i32 m; #let ok = bool_and ok (expect p 7i32 37i32 true); hash_map_free_empty {key_type} i32 m; #let _ <- IO::sys_exit (#if ok {{37i32}} #else {{99i32}}); () }}", key_expr.replace("KEY","7")));
    source
}

// B=8: deleting home 0 and inserting into empty home 4 requires rehash.
fn churn_source() -> String {
    let keys: Vec<i32> = (0..8)
        .map(|bucket| {
            (0i32..100)
                .find(|key| {
                    key.to_le_bytes()
                        .iter()
                        .fold(14695981039346656037u64, |h, b| {
                            (h ^ u64::from(*b)).wrapping_mul(1099511628211)
                        })
                        % 8
                        == bucket
                })
                .unwrap()
        })
        .collect();
    let mut s = fs::read_to_string(root().join("tests/hash-map/header.fe")).unwrap();
    s.push_str("#entrypoint main; #fn main : () #with IO { #let m = hash_map_with_capacity i32 i32 4i32;\n");
    for key in &keys[..4] {
        s.push_str(&format!(
            "#let (m,p) = hash_map_insert i32 i32 m {key}i32 0i32;\n"
        ));
    }
    s.push_str(&format!("#let (m,q,p) = hash_map_remove i32 i32 m {}i32; #let (m,p) = hash_map_insert i32 i32 m {}i32 0i32; #let (m,cap) = hash_map_capacity i32 i32 m;\n",keys[0],keys[4]));
    s.push_str("#let m = #loop (m : HashMap i32 i32 = m) { #let (m,p) = hash_map_pop_entry i32 i32 m; #match p { Option::none _ => { #break m; }, Option::some _ p => { #continue m; }, }; }; hash_map_free_empty i32 i32 m; #let _ <- IO::sys_exit (#if i32_eq cap 4i32 {37i32} #else {99i32}); () }");
    s
}

// The original rejection matrix is partitioned by purpose, not sampled.
#[test]
fn hash_map_capacity_traps() {
    run_rejections("capacity");
}
#[test]
fn hash_map_ownership_rejections() {
    run_rejections("ownership");
}
#[test]
fn hash_map_private_rejection() {
    run_rejections("private");
}
#[test]
fn hash_map_key_trait_rejections() {
    run_rejections("key_traits");
}
#[test]
fn hash_map_value_trait_rejections() {
    run_rejections("value_traits");
}
#[test]
fn hash_map_orphan_rejection() {
    run_rejections("orphan");
}
#[test]
fn hash_map_move_only_positive() {
    run_rejections("positive");
}

fn temp_dir() -> PathBuf {
    static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let temp = std::env::temp_dir().join(format!(
        "felis-hash-map-{}-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos(),
        NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
    ));
    // Exclusive creation also detects collisions with another process.
    fs::create_dir(&temp).unwrap();
    std::os::unix::fs::symlink(root().join("std"), temp.join("std")).unwrap();
    temp
}

fn run_rejections(group: &str) {
    use std::os::unix::process::ExitStatusExt;
    let temp = temp_dir();
    let package = temp.join("package");
    fs::create_dir(&package).unwrap();
    fs::write(package.join("neco-package.json"),
        r#"{"name":"hash-map","felis-bin-entrypoints":["main.fe"],"native-link-mode":"libc-start"}"#).unwrap();
    let header = fs::read_to_string(root().join("tests/hash-map/header.fe")).unwrap();
    if group == "capacity" {
        for body in [
            "#let m = hash_map_with_capacity i32 i32 -1i32; hash_map_free_empty i32 i32 m;",
            "#let m = hash_map_with_capacity i32 i32 2147483647i32; hash_map_free_empty i32 i32 m;",
            "#let m = hash_map_new i32 i32 (); #let (m,p) = hash_map_insert i32 i32 m 1i32 2i32; hash_map_free_empty i32 i32 m;",
        ] {
            for native in [false, true] {
                fs::write(package.join("neco-package.json"),format!(r#"{{"name":"hash-map","felis-bin-entrypoints":["main.fe"],"native-link-mode":"{}"}}"#,if native {"libc-start"} else {"kernel-start"})).unwrap();
                fs::write(
                    package.join("main.fe"),
                    format!("{header} #entrypoint main; #fn main : () {{ {body} () }}"),
                )
                .unwrap();
                let binary = package.join("app");
                compile_path_to_elf(&package, &binary).unwrap();
                assert_eq!(
                    Command::new(binary)
                        .current_dir(&package)
                        .status()
                        .unwrap()
                        .signal(),
                    Some(4),
                    "{body}"
                );
            }
        }
    }
    for (index, (extra, body, expected)) in [
        (
            "",
            "#let m = hash_map_new i32 i32 (); hash_map_free_empty i32 i32 m; hash_map_free_empty i32 i32 m;",
            "ownership",
        ),
        ("", "#let m = hash_map_new i32 i32 ();", "ownership"),
        (
            "",
            "#let m = HashMap::table i32 i32 (std_core::owned_slots::owned_slots_new (i32,i32) 0i32) (std_core::primitive::array::arrayvl_new u8 0i32) (std_core::primitive::array::arrayvl_new u64 0i32) 0i32 0i32 0i32; hash_map_free_empty i32 i32 m;",
            "private",
        ),
        (
            "#fn unused : (t : Type[0]) -> (m : HashMap t i32) -> (q : t) -> (HashMap t i32,t,bool) { hash_map_contains_key t i32 m q }",
            "",
            "unconstrained type variable",
        ),
        (
            "#fn unused : (t : Type[0]) -> (m : HashMap t i32) -> (q : t) -> (HashMap t i32,t,bool) #requires std_core::key::KeyEq t { hash_map_contains_key t i32 m q }",
            "",
            "unconstrained type variable",
        ),
        (
            "#fn unused : (t : Type[0]) -> (m : HashMap t i32) -> (q : t) -> (HashMap t i32,t,bool) #requires std_core::key::KeyHash t { hash_map_contains_key t i32 m q }",
            "",
            "unconstrained type variable",
        ),
    ].into_iter().enumerate() {
        if group != match index { 0 | 1 => "ownership", 2 => "private", _ => "key_traits" } { continue; }
        fs::write(package.join("main.fe"),format!("{header} #use std_core::primitive::u8::u8; #use std_core::primitive::u64::u64; {extra} #entrypoint main; #fn main : () {{ {body} () }}")).unwrap();
        let error = compile_path_to_elf(&package, &package.join("app"))
            .unwrap_err()
            .to_string();
        assert!(error.contains(expected), "{body}: {error}");
    }
    for (index, extra) in [
        "#fn unused : (v : Type[0]) -> (m : HashMap i32 v) -> (HashMap i32 v,i32,Option v) { std_core::collections::hash_map::hash_map_get_clone i32 v m 1i32 }",
        "#fn unused : (v : Type[0]) -> (m : HashMap i32 v) -> () { std_core::collections::hash_map::hash_map_free i32 v m }",
        "#fn unused : (k : Type[0]) -> (m : HashMap k i32) -> HashMap k i32 { std_core::collections::hash_map::hash_map_clear k i32 m }",
        "#use std_core::primitive::i32::i32; #impl std_core::finish::Finish i32 { #fn finish : (x : i32) -> () { () } }",
    ].into_iter().enumerate() {
        if group != if index == 3 { "orphan" } else { "value_traits" } { continue; }
        fs::write(
            package.join("main.fe"),
            format!("{header} {extra} #entrypoint main; #fn main : () {{ () }}"),
        )
        .unwrap();
        let error = compile_path_to_elf(&package, &package.join("app"))
            .unwrap_err()
            .to_string();
        assert!(
            error.contains("unconstrained type variable") || error.contains("orphan"),
            "{extra}: {error}"
        );
    }
    if group == "positive" {
        // Unconstrained no-trait key and value remain usable through move-only APIs.
        fs::write(package.join("main.fe"),format!("{header} #use std_core::string::String; #fn unused : (m : HashMap String String) -> (HashMap String String,Option (String,String)) {{ hash_map_pop_entry String String m }} #fn no_traits : (k : Type[0]) -> (v : Type[0]) -> (m : HashMap k v) -> () {{ hash_map_free_empty k v m }} #entrypoint main; #fn main : () {{ #let m = hash_map_new () () (); hash_map_free_empty () () m; () }}")).unwrap();
        let binary = package.join("app");
        compile_path_to_elf(&package, &binary).unwrap();
        assert!(Command::new(binary).status().unwrap().success());
    }
    fs::remove_dir_all(temp).unwrap();
}

// Opt-in focused diagnostics, disabled for full-suite duration measurements.
struct Phase<'a> {
    source: &'a str,
    native: bool,
    last: std::time::Instant,
    enabled: bool,
}
impl<'a> Phase<'a> {
    fn new(source: &'a str, native: bool) -> Self {
        Self {
            source,
            native,
            last: std::time::Instant::now(),
            enabled: std::env::var_os("NECO_RS_HASH_MAP_TIMINGS").is_some(),
        }
    }
    fn mark(&mut self, stage: &str) {
        if self.enabled {
            let now = std::time::Instant::now();
            let elapsed = now.duration_since(self.last).as_secs_f64();
            self.last = now;
            eprintln!(
                "HASH_PHASE {} {} {stage} {elapsed:.6}",
                self.source,
                if self.native { "libc" } else { "kernel" }
            );
        }
    }
}
