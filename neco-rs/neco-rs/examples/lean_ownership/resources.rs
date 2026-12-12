//! Explicit finite aggregate correspondence tests. This adapter builds real IR;
//! production verify/verify_owned decide static type and ownership acceptance.
use super::*;
use neco_rs::compile_core_ir_to_elf;
use std::os::unix::fs::PermissionsExt;

#[derive(Clone, Debug, PartialEq, Eq)]
enum RType {
    Copy,
    Boolean,
    Owner,
    Pair(Box<RType>, Box<RType>),
    Record(Box<RType>, Box<RType>),
    Sum(Box<RType>, Box<RType>),
}
impl RType {
    fn ir(&self, m: &mut Module) -> TypeId {
        match self {
            Self::Copy => m.intern_type(Type::Unit),
            Self::Boolean => m.intern_type(Type::Bool),
            Self::Owner => {
                let boolean = m.intern_type(Type::Bool);
                m.intern_type(Type::Resource {
                    kind: ResourceKind::Rc {
                        name: "ResourceAtom".into(),
                    },
                    arguments: vec![boolean],
                })
            }
            Self::Pair(a, b) => {
                let a = a.ir(m);
                let b = b.ir(m);
                m.intern_type(Type::Tuple(vec![a, b]))
            }
            Self::Record(a, b) => {
                let a = a.ir(m);
                let b = b.ir(m);
                m.intern_type(Type::Struct {
                    name: format!("ResourcesRecord_{}_{}", a.0, b.0),
                    fields: vec![a, b],
                })
            }
            Self::Sum(a, b) => {
                let a = a.ir(m);
                let b = b.ir(m);
                m.intern_type(Type::Adt {
                    name: format!("ResourcesSum_{}_{}", a.0, b.0),
                    arguments: vec![],
                    variants: vec![
                        Variant {
                            name: "left".into(),
                            fields: vec![a],
                        },
                        Variant {
                            name: "right".into(),
                            fields: vec![b],
                        },
                    ],
                })
            }
        }
    }
}
#[derive(Debug)]
struct Case {
    name: String,
    expected: String,
    runtime: String,
    code: Vec<Vec<String>>,
}
fn parse(text: &str) -> Result<Vec<Case>> {
    let mut lines = text
        .lines()
        .map(str::trim)
        .filter(|l| !l.is_empty() && !l.starts_with('#'));
    if lines.next().map(|line| {
        line.split(' ')
            .filter(|word| !word.is_empty())
            .collect::<Vec<_>>()
    }) != Some(vec!["ownership-resources", "1"])
    {
        return Err("unsupported resource fixture version".into());
    }
    let mut cases = vec![];
    let mut names = BTreeSet::new();
    while let Some(line) = lines.next() {
        let words = line
            .split(' ')
            .filter(|word| !word.is_empty())
            .collect::<Vec<_>>();
        let ["case", name, expected, runtime] = words.as_slice() else {
            return Err("expected resource case".into());
        };
        if name.is_empty()
            || !name
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-')
            || !names.insert(*name)
            || !["accept", "structure", "ownership"].contains(expected)
            || !(if *expected == "accept" {
                ["normal", "trap"].contains(runtime)
            } else {
                *runtime == "-"
            })
        {
            return Err("invalid resource case expectation/name".into());
        }
        let mut code = vec![];
        loop {
            let line = lines.next().ok_or("missing endcase")?;
            if line == "endcase" {
                break;
            }
            let op = line
                .split(' ')
                .filter(|word| !word.is_empty())
                .map(str::to_string)
                .collect::<Vec<_>>();
            match op.iter().map(String::as_str).collect::<Vec<_>>().as_slice() {
                [
                    "copy" | "fresh" | "drop" | "pack" | "record" | "unpack" | "swap" | "discard"
                    | "unleft" | "unright" | "project-left" | "project-right",
                ]
                | ["left" | "right", "c" | "o"] => {}
                _ => return Err(format!("unknown resource operation: {line}")),
            }
            code.push(op);
        }
        cases.push(Case {
            name: name.to_string(),
            expected: expected.to_string(),
            runtime: runtime.to_string(),
            code,
        });
    }
    if cases.is_empty() {
        return Err("empty resource corpus".into());
    }
    Ok(cases)
}
pub(super) fn origin() -> Origin {
    Origin::generated("Lean aggregate correspondence")
}
pub(super) fn emit(
    m: &mut Module,
    f: FunctionId,
    b: BlockId,
    ty: TypeId,
    op: Operation,
) -> Result<ValueId> {
    FunctionBuilder::new(m, f)
        .map_err(|e| e.to_string())?
        .append(b, ty, op, origin())
        .map_err(|e| e.to_string())
}
// Stack shape is an adapter restriction, like the existing adapters' local SSA
// scope. It is not a replacement owner checker: even illegal Linear projections
// and discards are emitted for verify_owned to reject.
// Shared instruction translation; neither adapter replaces verify_owned.
fn apply_code(
    m: &mut Module,
    f: FunctionId,
    block: BlockId,
    stack: &mut Vec<(ValueId, RType)>,
    allocations: &mut usize,
    code: &[Vec<String>],
) -> Result<bool> {
    let unit = m.intern_type(Type::Unit);
    let boolean = m.intern_type(Type::Bool);
    let owner = RType::Owner.ir(m);
    let new = m
        .owned_rc_intrinsic(RcIntrinsic::New, owner)
        .ok_or("new contract")?;
    let drop = m
        .owned_rc_intrinsic(RcIntrinsic::Release, owner)
        .ok_or("drop contract")?;
    let cu = m.constant(Constant::Unit);
    let cb = m.constant(Constant::Bool(true));
    for line in code {
        let op = line[0].as_str();
        match op {
            "true" | "false" => {
                let c = m.constant(Constant::Bool(op == "true"));
                let v = emit(m, f, block, boolean, Operation::Constant(c))?;
                stack.insert(0, (v, RType::Boolean));
            }
            "copy" => {
                let v = emit(m, f, block, unit, Operation::Constant(cu))?;
                stack.insert(0, (v, RType::Copy));
            }
            "fresh" => {
                let v = emit(m, f, block, boolean, Operation::Constant(cb))?;
                let v = emit(
                    m,
                    f,
                    block,
                    owner,
                    Operation::Intrinsic {
                        intrinsic: new,
                        arguments: vec![v],
                    },
                )?;
                stack.insert(0, (v, RType::Owner));
                *allocations += 1;
            }
            "drop" => {
                if stack.is_empty() {
                    return Ok(false);
                }
                let (v, t) = stack.remove(0);
                if !matches!(t, RType::Owner) {
                    return Ok(false);
                }
                emit(
                    m,
                    f,
                    block,
                    unit,
                    Operation::Intrinsic {
                        intrinsic: drop,
                        arguments: vec![v],
                    },
                )?;
            }
            "discard" => {
                if stack.is_empty() {
                    return Ok(false);
                }
                stack.remove(0);
            }
            "swap" => {
                if stack.len() < 2 {
                    return Ok(false);
                }
                stack.swap(0, 1);
            }
            "pack" | "record" => {
                if stack.len() < 2 {
                    return Ok(false);
                }
                let (a, ta) = stack.remove(0);
                let (b, tb) = stack.remove(0);
                let ty = if op == "record" {
                    RType::Record(Box::new(ta), Box::new(tb))
                } else {
                    RType::Pair(Box::new(ta), Box::new(tb))
                };
                let ir = ty.ir(m);
                let v = emit(m, f, block, ir, Operation::Aggregate(vec![a, b]))?;
                stack.insert(0, (v, ty));
            }
            "unpack" | "project-left" | "project-right" => {
                if stack.is_empty() {
                    return Ok(false);
                }
                let (v, ty) = stack[0].clone();
                let record = matches!(ty, RType::Record(..));
                let (RType::Pair(a, b) | RType::Record(a, b)) = ty else {
                    return Ok(false);
                };
                if op == "unpack" {
                    stack.remove(0);
                    let at = a.ir(m);
                    let bt = b.ir(m);
                    let av = emit(
                        m,
                        f,
                        block,
                        at,
                        Operation::Project {
                            aggregate: v,
                            field: 0,
                        },
                    )?;
                    let bv = emit(
                        m,
                        f,
                        block,
                        bt,
                        Operation::Project {
                            aggregate: v,
                            field: 1,
                        },
                    )?;
                    stack.insert(0, (bv, *b));
                    stack.insert(0, (av, *a));
                } else {
                    // Core IR decomposes a Linear tuple atomically. Rebuild the
                    // parent from both fields, then expose the selected field.
                    // If it is Linear, the real verifier detects duplication.
                    let at = a.ir(m);
                    let bt = b.ir(m);
                    let av = emit(
                        m,
                        f,
                        block,
                        at,
                        Operation::Project {
                            aggregate: v,
                            field: 0,
                        },
                    )?;
                    let bv = emit(
                        m,
                        f,
                        block,
                        bt,
                        Operation::Project {
                            aggregate: v,
                            field: 1,
                        },
                    )?;
                    let parent = if record {
                        RType::Record(a.clone(), b.clone())
                    } else {
                        RType::Pair(a.clone(), b.clone())
                    };
                    let ir = parent.ir(m);
                    let rebuilt = emit(m, f, block, ir, Operation::Aggregate(vec![av, bv]))?;
                    stack[0] = (rebuilt, parent);
                    let selected = if op == "project-left" {
                        (av, *a)
                    } else {
                        (bv, *b)
                    };
                    stack.insert(0, selected);
                }
            }
            "left" | "right" => {
                if stack.is_empty() {
                    return Ok(false);
                }
                let (v, ty) = stack.remove(0);
                let other = if line[1] == "c" {
                    RType::Copy
                } else {
                    RType::Owner
                };
                let (ty, variant) = if op == "left" {
                    (RType::Sum(Box::new(ty), Box::new(other)), 0)
                } else {
                    (RType::Sum(Box::new(other), Box::new(ty)), 1)
                };
                let ir = ty.ir(m);
                if m.ownership(ir) == Ownership::Linear {
                    *allocations += 1;
                }
                let v = emit(
                    m,
                    f,
                    block,
                    ir,
                    Operation::Variant {
                        variant,
                        fields: vec![v],
                    },
                )?;
                stack.insert(0, (v, ty));
            }
            "unleft" | "unright" => {
                if stack.is_empty() {
                    return Ok(false);
                }
                let (v, ty) = stack.remove(0);
                let RType::Sum(a, b) = ty else {
                    return Ok(false);
                };
                let (ty, variant) = if op == "unleft" { (*a, 0) } else { (*b, 1) };
                let ir = ty.ir(m);
                let tuple = m.intern_type(Type::Tuple(vec![ir]));
                let p = emit(
                    m,
                    f,
                    block,
                    tuple,
                    Operation::VariantUnpack { value: v, variant },
                )?;
                let v = emit(
                    m,
                    f,
                    block,
                    ir,
                    Operation::Project {
                        aggregate: p,
                        field: 0,
                    },
                )?;
                stack.insert(0, (v, ty));
            }
            _ => return Err("unparsed resource operation".into()),
        }
    }
    Ok(true)
}

fn build(c: &Case) -> Result<Option<(Module, FunctionId, usize)>> {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let result = m.constant(Constant::I32(37));
    let f = m.function(
        &c.name,
        Signature {
            parameters: vec![],
            result: int,
        },
        Target::Cpu,
    );
    let block = FunctionBuilder::new(&mut m, f)
        .map_err(|e| e.to_string())?
        .block(&[], origin())
        .map_err(|e| e.to_string())?;
    let mut stack: Vec<(ValueId, RType)> = vec![];
    let mut allocations = 0;
    if !apply_code(&mut m, f, block, &mut stack, &mut allocations, &c.code)? {
        return Ok(None);
    }
    let v = emit(&mut m, f, block, int, Operation::Constant(result))?;
    FunctionBuilder::new(&mut m, f)
        .map_err(|e| e.to_string())?
        .terminate(
            block,
            Terminator::Return {
                value: v,
                end_regions: vec![],
            },
        )
        .map_err(|e| e.to_string())?;
    Ok(Some((m, f, allocations)))
}
fn rust_outcome(c: &Case, directory: &Path) -> Result<String> {
    let Some((m, f, allocations)) = build(c)? else {
        return Ok("structure -".into());
    };
    let checked = match verify(&m) {
        Ok(m) => m,
        Err(_) => return Ok("structure -".into()),
    };
    if let Err(e) = verify_owned(&m) {
        eprintln!("{} ownership diagnostic: {e}", c.name);
        return Ok("ownership -".into());
    }
    let elf = compile_core_ir_to_elf(&checked, f).map_err(|e| e.to_string())?;
    let path = directory.join(&c.name);
    fs::write(&path, elf).map_err(|e| e.to_string())?;
    fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).map_err(|e| e.to_string())?;
    let tracer =
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/owned-memory/trace.py");
    // The original observer checks exact live mappings and duplicate frees. It
    // fails on missing ptrace permission; no failed observer becomes a skip.
    let output = Command::new("python3")
        .arg("-B")
        .arg(tracer)
        .arg(&path)
        .args(["0", "0"])
        .output()
        .map_err(|e| e.to_string())?;
    if !output.status.success() {
        return Err(format!(
            "{} trace failed: {}",
            c.name,
            String::from_utf8_lossy(&output.stderr)
        ));
    }
    let text = String::from_utf8(output.stdout).map_err(|e| e.to_string())?;
    // The observer emits one canonical sorted JSON record; no third-party parser.
    let normal = format!(
        "{{\"allocations\": {allocations}, \"attempts\": {allocations}, \"exit\": 37, \"frees\": {allocations}, \"live\": 0}}\n"
    );
    let runtime = if text == normal {
        "normal"
    } else if text.contains("\"signal\": 4") {
        "trap"
    } else {
        return Err(format!("{} unexpected trace {text}", c.name));
    };
    fs::write(directory.join(format!("{}.trace.json", c.name)), &text)
        .map_err(|e| e.to_string())?;
    Ok(format!("accept {runtime}"))
}
fn compare_rows(cases: &[Case], text: &str) -> Result<()> {
    let lines = text.lines().collect::<Vec<_>>();
    if lines.len() != cases.len() {
        return Err("missing/extra Lean resource rows".into());
    }
    for (c, line) in cases.iter().zip(lines) {
        if line != format!("{} {} {}", c.name, c.expected, c.runtime) {
            return Err(format!("{} Lean resource mismatch: {line}", c.name));
        }
    }
    Ok(())
}
pub(super) fn compare(file: &Path, lean: &Path, directory: &Path) -> Result<()> {
    fs::create_dir(directory).map_err(|e| e.to_string())?;
    let cases = parse(&fs::read_to_string(file).map_err(|e| e.to_string())?)?;
    let output = Command::new(lean)
        .arg(file)
        .output()
        .map_err(|e| e.to_string())?;
    if !output.status.success() {
        return Err(format!(
            "Lean resource checker failed: {}",
            String::from_utf8_lossy(&output.stderr)
        ));
    }
    compare_rows(
        &cases,
        &String::from_utf8(output.stdout).map_err(|e| e.to_string())?,
    )?;
    for c in &cases {
        let actual = rust_outcome(c, directory)?;
        if actual != format!("{} {}", c.expected, c.runtime) {
            return Err(format!("{} Rust resource mismatch: {actual}", c.name));
        }
        println!("{} {actual}", c.name);
    }
    println!(
        "{} resource cases matched; accepted binaries traced",
        cases.len()
    );
    Ok(())
}

pub(super) fn self_test(file: &Path, lean: &Path, directory: &Path) -> Result<()> {
    compare(file, lean, directory)?;
    let text = fs::read_to_string(file).map_err(|e| e.to_string())?;
    let cases = parse(&text)?;
    let output = Command::new(lean)
        .arg(file)
        .output()
        .map_err(|e| e.to_string())?;
    if !output.status.success() {
        return Err("negative-control baseline failed".into());
    }
    let rows = String::from_utf8(output.stdout).map_err(|e| e.to_string())?;
    if compare_rows(&cases, "").is_ok()
        || compare_rows(&cases, &format!("{rows}extra accept normal\n")).is_ok()
    {
        return Err("missing/extra resource rows accepted".into());
    }
    let divergent = rows.replacen("accept normal", "ownership -", 1);
    if compare_rows(&cases, &divergent).is_ok() {
        return Err("divergent resource row accepted".into());
    }
    let mut changed = parse(&text)?;
    changed[0].expected = "ownership".into();
    changed[0].runtime = "-".into();
    if compare_rows(&changed, &rows).is_ok() {
        return Err("wrong resource expectation accepted".into());
    }
    let controls = directory.join(".controls");
    fs::create_dir(&controls).map_err(|e| e.to_string())?;
    if compare(
        file,
        &controls.join("missing-lean"),
        &controls.join("missing-process-control"),
    )
    .is_ok()
    {
        return Err("missing process accepted".into());
    }
    let failed = controls.join("failed-lean");
    fs::write(&failed, "#!/bin/sh\nexit 7\n").map_err(|e| e.to_string())?;
    fs::set_permissions(&failed, fs::Permissions::from_mode(0o755)).map_err(|e| e.to_string())?;
    if compare(file, &failed, &controls.join("failed-process-control")).is_ok() {
        return Err("failed process accepted".into());
    }
    let spaced = text
        .replace("ownership-resources 1", "ownership-resources   1")
        .replace("\ncase ", "\ncase  ")
        .replace("left c", "left   c");
    let parsed = parse(&spaced)?;
    if parsed.len() != cases.len()
        || parsed.iter().zip(&cases).any(|(a, b)| {
            a.name != b.name
                || a.expected != b.expected
                || a.runtime != b.runtime
                || a.code != b.code
        })
    {
        return Err("space-separated token parsing changed the resource cases".into());
    }
    let spaced_file = directory.join("spaces.txt");
    fs::write(&spaced_file, spaced).map_err(|e| e.to_string())?;
    let output = Command::new(lean)
        .arg(&spaced_file)
        .output()
        .map_err(|e| e.to_string())?;
    if !output.status.success() {
        return Err("Lean rejected repeated space separators".into());
    }
    compare_rows(
        &cases,
        &String::from_utf8(output.stdout).map_err(|e| e.to_string())?,
    )?;
    let invalid = [
        "ownership-resources 1\ncase ../bad accept normal\nendcase\n".to_string(),
        "ownership-resources 1\ncase bad accept normal\nleft\tc\nendcase\n".to_string(),
        "ownership-resources 2\ncase bad accept normal\nendcase\n".to_string(),
        "ownership-resources 1\ncase bad accept normal\nexternal\nendcase\n".to_string(),
        "ownership-resources 1\ncase bad accept normal\n".to_string(),
        "ownership-resources 1\n".to_string(),
        "ownership-resources 1\ncase same accept normal\nendcase\ncase same accept normal\nendcase\n".to_string(),
        "ownership-resources 1\ncase bad accepted normal\nendcase\n".to_string(),
    ];
    for (index, text) in invalid.iter().enumerate() {
        if parse(text).is_ok() {
            return Err(format!("Rust accepted malformed resource corpus {index}"));
        }
        let path = directory.join(format!("malformed-{index}.txt"));
        fs::write(&path, text).map_err(|e| e.to_string())?;
        let output = Command::new(lean)
            .arg(&path)
            .output()
            .map_err(|e| e.to_string())?;
        if output.status.success() {
            return Err(format!("Lean accepted malformed resource corpus {index}"));
        }
    }
    println!("resource negative controls: row/expectation/process/format failures detected");
    Ok(())
}

#[path = "resources_cfg.rs"]
pub(super) mod cfg;
