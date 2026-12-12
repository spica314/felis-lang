//! Explicit adapter for verification/lean; never invoked by normal builds/tests.
use neco_rs::core_ir::*;
use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::Path;
use std::process::{Command, ExitCode};
#[path = "lean_ownership/calls.rs"]
mod calls;
#[path = "lean_ownership/rc_copy.rs"]
mod rc_copy;
#[path = "lean_ownership/resources.rs"]
mod resources;
#[path = "lean_ownership/typed_heap.rs"]
mod typed_heap;
type Result<T> = std::result::Result<T, String>;
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Ty {
    Unit,
    Bool,
    Owner,
}
impl Ty {
    fn parse(s: &str) -> Result<Self> {
        match s {
            "u" => Ok(Self::Unit),
            "b" => Ok(Self::Bool),
            "o" => Ok(Self::Owner),
            _ => Err(format!("unknown type {s}")),
        }
    }
}
#[derive(Debug)]
struct Ins {
    dst: usize,
    ty: Ty,
    src: Option<usize>,
    op: String,
}
#[derive(Debug)]
struct BlockSpec {
    label: usize,
    params: Vec<(usize, Ty)>,
    code: Vec<Ins>,
    term: Vec<String>,
}
#[derive(Debug)]
struct Fixture {
    name: String,
    expected: String,
    result: Ty,
    blocks: Vec<BlockSpec>,
}
fn number(s: &str) -> Result<usize> {
    if s.is_empty() || !s.bytes().all(|b| b.is_ascii_digit()) {
        return Err(format!("invalid natural {s}"));
    }
    s.parse()
        .map_err(|_| format!("natural outside usize range: {s}"))
}
fn parse(text: &str) -> Result<Vec<Fixture>> {
    let mut lines = text
        .lines()
        .map(str::trim)
        .filter(|s| !s.is_empty() && !s.starts_with('#'))
        .map(|s| s.split(' ').filter(|s| !s.is_empty()).collect::<Vec<_>>());
    if lines.next() != Some(vec!["ownership-fixtures", "1"]) {
        return Err("unsupported fixture version".into());
    }
    let mut fixtures = vec![];
    let mut names = BTreeSet::new();
    while let Some(header) = lines.next() {
        let ["case", name, expected, result] = header.as_slice() else {
            return Err("expected case header".into());
        };
        if !["accept", "structure", "ownership"].contains(expected) || !names.insert(*name) {
            return Err("invalid or duplicate case".into());
        }
        let mut blocks = vec![];
        loop {
            let line = lines.next().ok_or("missing endcase")?;
            if line == ["endcase"] {
                break;
            }
            let ["block", label, params @ ..] = line.as_slice() else {
                return Err("expected block header".into());
            };
            let params = params
                .iter()
                .map(|p| {
                    let (v, t) = p.split_once(':').ok_or("expected value:type")?;
                    Ok((number(v)?, Ty::parse(t)?))
                })
                .collect::<Result<Vec<_>>>()?;
            let mut code = vec![];
            let term;
            loop {
                let line = lines.next().ok_or("missing terminator")?;
                match line.as_slice() {
                    [op @ ("unit" | "bool" | "new"), dst] => code.push(Ins {
                        dst: number(dst)?,
                        ty: match *op {
                            "unit" => Ty::Unit,
                            "bool" => Ty::Bool,
                            _ => Ty::Owner,
                        },
                        src: None,
                        op: (*op).into(),
                    }),
                    [op @ ("move" | "drop"), dst, src] => code.push(Ins {
                        dst: number(dst)?,
                        ty: if *op == "move" { Ty::Owner } else { Ty::Unit },
                        src: Some(number(src)?),
                        op: (*op).into(),
                    }),
                    ["ret", v] => {
                        number(v)?;
                        term = line;
                        break;
                    }
                    ["trap"] | ["exit"] => {
                        term = line;
                        break;
                    }
                    ["br", target, args @ ..] => {
                        number(target)?;
                        for a in args {
                            number(a)?;
                        }
                        term = line;
                        break;
                    }
                    ["cond", c, rest @ ..] => {
                        number(c)?;
                        let parts = rest.split(|s| *s == "|").collect::<Vec<_>>();
                        if parts.len() != 2 || parts.iter().any(|p| p.is_empty()) {
                            return Err("invalid conditional edges".into());
                        }
                        for p in parts {
                            for v in p {
                                number(v)?;
                            }
                        }
                        term = line;
                        break;
                    }
                    _ => return Err(format!("unknown instruction/terminator {line:?}")),
                }
            }
            if lines.next() != Some(vec!["endblock"]) {
                return Err("missing endblock".into());
            }
            blocks.push(BlockSpec {
                label: number(label)?,
                params,
                code,
                term: term.into_iter().map(str::to_owned).collect(),
            });
        }
        fixtures.push(Fixture {
            name: (*name).into(),
            expected: (*expected).into(),
            result: Ty::parse(result)?,
            blocks,
        });
    }
    if fixtures.is_empty() {
        return Err("empty corpus".into());
    }
    Ok(fixtures)
}
fn origin() -> Origin {
    Origin::generated("Lean ownership subset adapter")
}
fn value(f: FunctionId, index: usize) -> ValueId {
    ValueId { function: f, index }
}
fn edge(f: FunctionId, words: &[String]) -> Result<Edge> {
    Ok(Edge {
        block: BlockId {
            function: f,
            index: number(&words[0])?,
        },
        arguments: words[1..]
            .iter()
            .map(|s| number(s).map(|n| value(f, n)))
            .collect::<Result<_>>()?,
        end_regions: vec![],
    })
}
/// Explicit block-local scopes are stricter than general SSA dominance.
/// Only scope is checked here; production verifiers decide types and ownership.
fn local_scope(f: &Fixture) -> Result<bool> {
    if f.blocks.is_empty() {
        return Ok(false);
    }
    for (idx, b) in f.blocks.iter().enumerate() {
        if b.label != idx {
            return Ok(false);
        }
        let mut scope = b.params.iter().map(|p| p.0).collect::<BTreeSet<_>>();
        for i in &b.code {
            if i.src.is_some_and(|v| !scope.contains(&v)) {
                return Ok(false);
            }
            scope.insert(i.dst);
        }
        let operands = match b.term[0].as_str() {
            "ret" => vec![number(&b.term[1])?],
            "br" => b.term[2..]
                .iter()
                .map(|s| number(s))
                .collect::<Result<_>>()?,
            "cond" => {
                let mut v = vec![number(&b.term[1])?];
                for e in b.term[2..].split(|s| s == "|") {
                    for s in &e[1..] {
                        v.push(number(s)?);
                    }
                }
                v
            }
            _ => vec![],
        };
        if operands.iter().any(|v| !scope.contains(v)) {
            return Ok(false);
        }
    }
    Ok(true)
}
#[derive(Debug)]
struct CallSpec {
    target: usize,
    args: Vec<usize>,
}
fn rust_outcome(f: &Fixture) -> Result<&'static str> {
    rust_module_outcome(std::slice::from_ref(f), &[BTreeMap::new()])
}
fn rust_module_outcome(
    functions: &[Fixture],
    calls: &[BTreeMap<usize, CallSpec>],
) -> Result<&'static str> {
    if functions.len() != calls.len() {
        return Err("function/call table count mismatch".into());
    }
    if functions.is_empty() {
        return Ok("structure");
    }
    for (f, sites) in functions.iter().zip(calls) {
        if !local_scope(f)? {
            return Ok("structure");
        }
        for b in &f.blocks {
            let mut scope = b.params.iter().map(|p| p.0).collect::<BTreeSet<_>>();
            for i in &b.code {
                if sites
                    .get(&i.dst)
                    .is_some_and(|c| c.args.iter().any(|v| !scope.contains(v)))
                {
                    return Ok("structure");
                }
                scope.insert(i.dst);
            }
        }
    }
    let mut m = Module::default();
    let unit = m.intern_type(Type::Unit);
    let boolean = m.intern_type(Type::Bool);
    let int = m.intern_type(Type::I32);
    let owner = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "LeanAtom".into(),
        },
        arguments: vec![boolean],
    });
    let new = m
        .owned_rc_intrinsic(RcIntrinsic::New, owner)
        .ok_or("new contract")?;
    let drop = m
        .owned_rc_intrinsic(RcIntrinsic::Release, owner)
        .ok_or("drop contract")?;
    let exit = m
        .owned_io_intrinsic(IoIntrinsic::Exit, None)
        .ok_or("exit contract")?;
    let cu = m.constant(Constant::Unit);
    let cb = m.constant(Constant::Bool(true));
    let ci = m.constant(Constant::I32(0));
    let ty = |t| match t {
        Ty::Unit => unit,
        Ty::Bool => boolean,
        Ty::Owner => owner,
    };
    let fids = functions
        .iter()
        .map(|f| {
            m.function(
                &f.name,
                Signature {
                    parameters: f.blocks[0].params.iter().map(|p| ty(p.1)).collect(),
                    result: ty(f.result),
                },
                Target::Cpu,
            )
        })
        .collect::<Vec<_>>();
    for (idx, f) in functions.iter().enumerate() {
        let fid = fids[idx];
        let sites = &calls[idx];
        let mut next = f
            .blocks
            .iter()
            .flat_map(|b| {
                b.params
                    .iter()
                    .map(|p| p.0)
                    .chain(b.code.iter().map(|i| i.dst))
            })
            .max()
            .unwrap_or(0)
            .checked_add(1)
            .ok_or("value ID overflow")?;
        for b in &f.blocks {
            let mut code = vec![];
            let mut helper = |t, c| -> Result<ValueId> {
                let id = value(fid, next);
                next = next.checked_add(1).ok_or("helper ID overflow")?;
                code.push(Instruction {
                    result: Value { id, ty: t },
                    operation: Operation::Constant(c),
                    origin: origin(),
                });
                Ok(id)
            };
            let mut inputs = BTreeMap::new();
            for (n, i) in b.code.iter().enumerate() {
                if i.op == "new" && !sites.contains_key(&i.dst) {
                    inputs.insert(n, helper(boolean, cb)?);
                }
            }
            let exit_arg = if b.term[0] == "exit" {
                Some(helper(int, ci)?)
            } else {
                None
            };
            for (n, i) in b.code.iter().enumerate() {
                let operation = if let Some(call) = sites.get(&i.dst) {
                    Operation::Call {
                        function: FunctionId(call.target),
                        arguments: call.args.iter().map(|&v| value(fid, v)).collect(),
                    }
                } else {
                    match i.op.as_str() {
                        "unit" => Operation::Constant(cu),
                        "bool" => Operation::Constant(cb),
                        "new" => Operation::Intrinsic {
                            intrinsic: new,
                            arguments: vec![inputs[&n]],
                        },
                        "move" => Operation::WidenPayload(value(fid, i.src.unwrap())),
                        "drop" => Operation::Intrinsic {
                            intrinsic: drop,
                            arguments: vec![value(fid, i.src.unwrap())],
                        },
                        _ => return Err("model-external operation".into()),
                    }
                };
                code.push(Instruction {
                    result: Value {
                        id: value(fid, i.dst),
                        ty: ty(i.ty),
                    },
                    operation,
                    origin: origin(),
                });
            }
            let term = match b.term[0].as_str() {
                "ret" => Terminator::Return {
                    value: value(fid, number(&b.term[1])?),
                    end_regions: vec![],
                },
                "trap" => Terminator::Trap {
                    end_regions: vec![],
                },
                "exit" => Terminator::NonReturning {
                    intrinsic: exit,
                    arguments: vec![exit_arg.unwrap()],
                    end_regions: vec![],
                },
                "br" => Terminator::Br(edge(fid, &b.term[1..])?),
                "cond" => {
                    let e = b.term[2..].split(|s| s == "|").collect::<Vec<_>>();
                    Terminator::CondBr {
                        condition: value(fid, number(&b.term[1])?),
                        yes: edge(fid, e[0])?,
                        no: edge(fid, e[1])?,
                    }
                }
                _ => return Err("model-external terminator".into()),
            };
            m.functions[fid.0].blocks.push(Block {
                parameters: b
                    .params
                    .iter()
                    .map(|p| Value {
                        id: value(fid, p.0),
                        ty: ty(p.1),
                    })
                    .collect(),
                instructions: code,
                terminator: Some(term),
                origin: origin(),
            });
        }
    }
    if verify(&m).is_err() {
        return Ok("structure");
    }
    Ok(if verify_owned(&m).is_ok() {
        "accept"
    } else {
        "ownership"
    })
}
fn compare(file: &Path, lean: &Path) -> Result<usize> {
    let fixtures = parse(&fs::read_to_string(file).map_err(|e| e.to_string())?)?;
    let output = Command::new(lean)
        .arg(file)
        .output()
        .map_err(|e| format!("Lean process: {e}"))?;
    if !output.status.success() {
        return Err(format!(
            "Lean failed: {}: {}",
            output.status,
            String::from_utf8_lossy(&output.stderr)
        ));
    }
    let stdout = String::from_utf8(output.stdout).map_err(|e| e.to_string())?;
    let count = compare_rows(&fixtures, &stdout)?;
    println!("{}: {count} matched", file.display());
    Ok(count)
}
fn compare_rows(fixtures: &[Fixture], stdout: &str) -> Result<usize> {
    let rows = stdout.lines().collect::<Vec<_>>();
    if rows.len() != fixtures.len() {
        return Err("Lean output case count mismatch".into());
    }
    let mut counts = BTreeMap::new();
    for (f, line) in fixtures.iter().zip(rows) {
        let rust = rust_outcome(f)?;
        let expected = format!("{} {}", f.name, f.expected);
        if line != expected || rust != f.expected {
            return Err(format!(
                "{}: expected {}, Rust {rust}, Lean {line:?}",
                f.name, f.expected
            ));
        }
        *counts.entry(rust).or_insert(0) += 1;
    }
    println!("outcomes: {counts:?}");
    Ok(fixtures.len())
}

fn generated() -> String {
    let mut out = String::from("ownership-fixtures 1\n# LCG seed 0x4e45434f, 256 cases.\n");
    let mut seed = 0x4e45_434fu64;
    for n in 0..256 {
        seed = seed
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        let count = (seed >> 32) as usize % 4 + 2;
        let mode = (seed >> 48) % 8;
        let expected = if mode == 1 || mode == 2 || mode == 5 {
            "ownership"
        } else {
            "accept"
        };
        out.push_str(&format!("case generated_{n:03} {expected} u\nblock 0"));
        for v in 0..count {
            out.push_str(&format!(" {v}:o"));
        }
        out.push_str(&format!("\nbool {count}\n"));
        if mode >= 6 {
            out.push_str("br 1");
            for v in 0..count {
                out.push_str(&format!(" {v}"));
            }
            out.push_str(&format!(" {count}\nendblock\nblock 1"));
            for v in 0..count {
                out.push_str(&format!(" {}:o", 100 + v));
            }
            out.push_str(" 110:b\n");
            if mode == 7 {
                for v in 0..count {
                    out.push_str(&format!("drop {} {}\nnew {}\n", 250 + v, 100 + v, 150 + v));
                }
            }
            let base = if mode == 7 { 150 } else { 100 };
            out.push_str("cond 110 1");
            for v in (0..count).rev() {
                out.push_str(&format!(" {}", base + v));
            }
            out.push_str(" 110 | 2");
            for v in 0..count {
                out.push_str(&format!(" {}", base + v));
            }
            out.push_str("\nendblock\nblock 2");
            for v in 0..count {
                out.push_str(&format!(" {}:o", 1000 + v));
            }
            out.push('\n');
            for v in 0..count {
                out.push_str(&format!("drop {} {}\n", 200 + v, 1000 + v));
            }
        } else if mode >= 4 {
            out.push_str(&format!("cond {count} 1"));
            for v in 0..count {
                out.push_str(&format!(" {}", if mode == 5 { 0 } else { v }));
            }
            out.push_str(" | 1");
            for v in (0..count).rev() {
                out.push_str(&format!(" {v}"));
            }
            out.push_str("\nendblock\nblock 1");
            for v in 0..count {
                out.push_str(&format!(" {}:o", 100 + v));
            }
            out.push('\n');
            for v in 0..count {
                out.push_str(&format!("drop {} {}\n", 200 + v, 100 + v));
            }
        } else {
            let mut order = (0..count).collect::<Vec<_>>();
            if seed & 1 != 0 {
                order.reverse();
            }
            for v in order {
                if mode != 1 || v != 0 {
                    out.push_str(&format!("drop {} {v}\n", 200 + v));
                }
            }
            if mode == 2 {
                out.push_str("drop 299 0\n");
            }
        }
        out.push_str("unit 300\nret 300\nendblock\nendcase\n");
    }
    out
}
fn self_test(file: &Path, lean: &Path) -> Result<()> {
    compare(file, lean)?;
    let dir = std::env::temp_dir().join(format!("felis-lean-self-test-{}", std::process::id()));
    fs::create_dir(&dir).map_err(|e| e.to_string())?;
    let result = (|| {
        let text = fs::read_to_string(file).map_err(|e| e.to_string())?;
        let fixtures = parse(&text)?;
        let output = Command::new(lean)
            .arg(file)
            .output()
            .map_err(|e| e.to_string())?;
        if !output.status.success() {
            return Err("negative-control baseline failed".into());
        }
        let actual = String::from_utf8(output.stdout).map_err(|e| e.to_string())?;
        let f = &fixtures[0];
        let wrong = if f.expected == "accept" {
            "ownership"
        } else {
            "accept"
        };
        // Feed a deliberately divergent Lean row through the exact comparator used by check.
        let divergent = actual.replacen(
            &format!("{} {}", f.name, f.expected),
            &format!("{} {wrong}", f.name),
            1,
        );
        if compare_rows(&fixtures, &divergent).is_ok() {
            return Err("divergent Lean result accepted".into());
        }
        if compare_rows(&fixtures, "").is_ok() {
            return Err("missing Lean rows accepted".into());
        }
        let changed = text.replacen(
            &format!("case {} {} ", f.name, f.expected),
            &format!("case {} {wrong} ", f.name),
            1,
        );
        let mismatch = dir.join("mismatch.txt");
        fs::write(&mismatch, changed).map_err(|e| e.to_string())?;
        if compare(&mismatch, lean).is_ok() {
            return Err("deliberate mismatch was accepted".into());
        }
        if compare(file, &dir.join("missing-lean")).is_ok() {
            return Err("missing Lean process accepted".into());
        }
        let malformed = dir.join("malformed.txt");
        fs::write(
            &malformed,
            "ownership-fixtures 1\ncase unknown accept u\nblock 0\nexternal 0\nendblock\nendcase\n",
        )
        .map_err(|e| e.to_string())?;
        if parse(&fs::read_to_string(&malformed).map_err(|e| e.to_string())?).is_ok() {
            return Err("Rust accepted unknown operation".into());
        }
        let status = Command::new(lean)
            .arg(&malformed)
            .output()
            .map_err(|e| e.to_string())?;
        if status.status.success() {
            return Err("Lean accepted unknown operation".into());
        }
        println!(
            "negative controls: divergent Lean row, missing rows, wrong expectation, missing process, Rust/Lean malformed-input failures detected"
        );
        Ok(())
    })();
    fs::remove_dir_all(&dir).map_err(|e| e.to_string())?;
    result
}
// Read a canonical observer's natural-number field. Missing, duplicate or
// malformed fields must never turn an unreached ENOMEM site into success.
fn observer_number(text: &str, key: &str) -> Result<usize> {
    let needle = format!("\"{key}\": ");
    let mut parts = text.split(&needle);
    parts.next();
    let rest = parts
        .next()
        .ok_or_else(|| format!("missing observer field {key}"))?;
    if parts.next().is_some() {
        return Err(format!("duplicate observer field {key}"));
    }
    let end = rest
        .find(|c: char| !c.is_ascii_digit())
        .ok_or("unterminated observer number")?;
    if !matches!(rest.as_bytes().get(end), Some(b',' | b'}')) {
        return Err("malformed observer number".into());
    }
    number(&rest[..end])
}
// Explicit correspondence job controls; normal Cargo never starts Lean.
fn correspondence_controls(
    file: &Path,
    lean: &Path,
    directory: &Path,
    sample: &str,
    parse_valid: impl Fn(&str) -> bool,
    check_rows: impl Fn(&str) -> bool,
    compare: impl Fn(&Path, &Path, &Path) -> Result<()>,
) -> Result<()> {
    use std::os::unix::fs::PermissionsExt;
    let controls = directory.join(".controls");
    fs::create_dir(&controls).map_err(|e| e.to_string())?;
    let out = Command::new(lean)
        .arg(file)
        .output()
        .map_err(|e| e.to_string())?;
    if !out.status.success() {
        return Err("negative control baseline process failed".into());
    }
    let text = String::from_utf8(out.stdout).map_err(|e| e.to_string())?;
    if !check_rows(&text)
        || check_rows("")
        || check_rows(&format!("{text}extra accept\n"))
        || check_rows(&text.replacen(" accept", " structure", 1))
    {
        return Err("correspondence row controls failed".into());
    }
    if compare(
        file,
        &controls.join("missing"),
        &controls.join("missing-output"),
    )
    .is_ok()
    {
        return Err("missing process accepted".into());
    }
    let failed = controls.join("failed");
    fs::write(&failed, "#!/bin/sh\nexit 7\n").map_err(|e| e.to_string())?;
    fs::set_permissions(&failed, fs::Permissions::from_mode(0o755)).map_err(|e| e.to_string())?;
    if compare(file, &failed, &controls.join("failed-output")).is_ok() {
        return Err("failed process accepted".into());
    }
    if !parse_valid(sample) {
        return Err("malformed control sample baseline".into());
    }
    let wrong = controls.join("wrong-expectation.txt");
    fs::write(&wrong, sample.replacen(" accept", " structure", 1)).map_err(|e| e.to_string())?;
    if compare(&wrong, lean, &controls.join("wrong-expectation-output")).is_ok() {
        return Err("changed fixture expectation accepted".into());
    }
    let inputs = [
        sample.replacen(" 1\n", " 99\n", 1),
        sample.replace("endcase\n", "external\nendcase\n"),
        sample.replace("endcase\n", ""),
        sample.replace("case probe ", "case ../probe "),
        sample
            .replace(" accept ", " accepted ")
            .replace(" accept\n", " accepted\n"),
        sample.lines().next().unwrap_or("").to_string() + "\n",
        sample.replace("case probe", "case\tprobe"),
        sample.to_string() + &sample.lines().skip(1).collect::<Vec<_>>().join("\n") + "\n",
    ];
    for (i, input) in inputs.iter().enumerate() {
        if parse_valid(input) {
            return Err(format!("Rust accepted malformed corpus control {i}"));
        }
        let path = controls.join(format!("malformed-{i}.txt"));
        fs::write(&path, input).map_err(|e| e.to_string())?;
        let out = Command::new(lean)
            .arg(path)
            .output()
            .map_err(|e| e.to_string())?;
        if out.status.success() {
            return Err(format!("Lean accepted malformed corpus control {i}"));
        }
    }
    let spaced = sample.replace(' ', "   ");
    if !parse_valid(&spaced) {
        return Err("Rust rejected repeated spaces".into());
    }
    let path = controls.join("spaced.txt");
    fs::write(&path, spaced).map_err(|e| e.to_string())?;
    let out = Command::new(lean)
        .arg(path)
        .output()
        .map_err(|e| e.to_string())?;
    if !out.status.success() || out.stdout != b"probe accept\n" {
        return Err("Lean repeated-space result mismatch".into());
    }
    println!(
        "negative controls: row/expectation/process/version/opcode/truncation/name/separator/duplicate failures detected"
    );
    Ok(())
}
fn run() -> Result<()> {
    let args = std::env::args().skip(1).collect::<Vec<_>>();
    match args.as_slice() {
        [cmd, file, lean, directory] if cmd == "check-typed-heap" => typed_heap::compare(Path::new(file), Path::new(lean), Path::new(directory)),
        [cmd, file, lean, directory] if cmd == "self-test-typed-heap" => typed_heap::self_test(Path::new(file), Path::new(lean), Path::new(directory)),
        [cmd, file, lean, directory] if cmd == "self-test-rc-copy" => rc_copy::self_test(Path::new(file), Path::new(lean), Path::new(directory)),
        [cmd, file, lean, directory] if cmd == "self-test-resources-cfg" => resources::cfg::self_test(Path::new(file), Path::new(lean), Path::new(directory)),
        [cmd, file, lean, directory] if cmd == "check-rc-copy" => rc_copy::compare(Path::new(file), Path::new(lean), Path::new(directory)),
        [cmd, file, lean, directory] if cmd == "check-resources-cfg" => resources::cfg::compare(Path::new(file), Path::new(lean), Path::new(directory)),
        [cmd, file, lean, directory] if cmd == "self-test-resources" => resources::self_test(Path::new(file), Path::new(lean), Path::new(directory)),
        [cmd, file, lean, directory] if cmd == "check-resources" => resources::compare(Path::new(file), Path::new(lean), Path::new(directory)),
        [cmd, file] if cmd == "generate" => fs::write(file, generated()).map_err(|e| e.to_string()),
        [cmd, file] if cmd == "check-generated" => {
            let actual = fs::read(file).map_err(|e| e.to_string())?;
            if actual != generated().as_bytes() {
                return Err("generated corpus differs from fixed seed output".into());
            }
            println!("generated corpus matches seed 0x4e45434f (256 cases)");
            Ok(())
        },
        [cmd, file, lean] if cmd == "check-calls" => calls::compare(Path::new(file), Path::new(lean)).map(|_| ()),
        [cmd, file, lean] if cmd == "self-test-calls" => calls::self_test(Path::new(file), Path::new(lean)),
        [cmd, file, lean] if cmd == "check" => {
            compare(Path::new(file), Path::new(lean)).map(|_| ())
        }
        [cmd, file, lean] if cmd == "self-test" => self_test(Path::new(file), Path::new(lean)),
        _ => Err(
            "usage: lean_ownership (check-resources|self-test-resources|check-resources-cfg|self-test-resources-cfg|check-rc-copy|self-test-rc-copy) FILE LEAN_EXECUTABLE OUTPUT_DIRECTORY | (generate|check-generated) FILE | (check|self-test|check-calls|self-test-calls) FILE LEAN_EXECUTABLE".into(),
        ),
    }
}
fn main() -> ExitCode {
    match run() {
        Ok(()) => ExitCode::SUCCESS,
        Err(e) => {
            eprintln!("ownership comparison: {e}");
            ExitCode::FAILURE
        }
    }
}
