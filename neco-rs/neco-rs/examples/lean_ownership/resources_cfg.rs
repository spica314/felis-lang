//! Whole-stack CFG correspondence. Parameters preserve every concrete field type.
use super::*;
#[derive(Debug)]
struct Block {
    input: Vec<RType>,
    code: Vec<Vec<String>>,
    term: Vec<String>,
}
#[derive(Debug)]
struct CfgCase {
    name: String,
    expected: String,
    result: RType,
    blocks: Vec<Block>,
    allocations: usize,
    rc_objects: usize,
    runtime: String,
}
fn ty(chars: &mut std::str::Chars<'_>) -> Result<RType> {
    Ok(match chars.next().ok_or("missing type")? {
        'c' => RType::Copy,
        'b' => RType::Boolean,
        'o' => RType::Owner,
        k @ ('p' | 'r' | 's') => {
            let a = Box::new(ty(chars)?);
            let b = Box::new(ty(chars)?);
            match k {
                'p' => RType::Pair(a, b),
                'r' => RType::Record(a, b),
                _ => RType::Sum(a, b),
            }
        }
        _ => return Err("unknown CFG type".into()),
    })
}
fn parse_ty(s: &str) -> Result<RType> {
    let mut chars = s.chars();
    let t = ty(&mut chars)?;
    if chars.next().is_some() {
        return Err("trailing CFG type".into());
    }
    Ok(t)
}
fn parse_cfg(text: &str) -> Result<Vec<CfgCase>> {
    let mut lines = text
        .lines()
        .map(str::trim)
        .filter(|l| !l.is_empty() && !l.starts_with('#'))
        .map(|l| {
            l.split(' ')
                .filter(|s| !s.is_empty())
                .map(str::to_string)
                .collect::<Vec<_>>()
        });
    if lines.next() != Some(vec!["ownership-resources-cfg".into(), "1".into()]) {
        return Err("unsupported resource CFG version".into());
    }
    let mut cases = vec![];
    let mut names = BTreeSet::new();
    while let Some(line) = lines.next() {
        let ws = line.iter().map(String::as_str).collect::<Vec<_>>();
        let [
            "case",
            name,
            expected,
            result,
            allocations,
            rc_objects,
            runtime,
        ] = ws.as_slice()
        else {
            return Err("expected CFG case".into());
        };
        if name.is_empty()
            || !name
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-')
            || !names.insert(name.to_string())
            || !["accept", "structure", "ownership"].contains(expected)
        {
            return Err("invalid CFG name/expectation".into());
        }
        let allocations = number(allocations)?;
        let rc_objects = number(rc_objects)?;
        if rc_objects > allocations {
            return Err("Rc object count exceeds total allocations".into());
        }
        if !["normal", "trap", "-"].contains(runtime)
            || (*expected == "accept") == (*runtime == "-")
        {
            return Err("invalid CFG runtime expectation".into());
        }
        let mut blocks = vec![];
        loop {
            let line = lines.next().ok_or("missing endcase")?;
            if line == ["endcase"] {
                break;
            }
            if line.first().map(String::as_str) != Some("block") {
                return Err("expected CFG block".into());
            }
            let input = line[1..]
                .iter()
                .map(|s| parse_ty(s))
                .collect::<Result<Vec<_>>>()?;
            let mut code = vec![];
            let term = loop {
                let line = lines.next().ok_or("missing CFG terminator")?;
                let ws = line.iter().map(String::as_str).collect::<Vec<_>>();
                match ws.as_slice() {
                    ["ret" | "trap"] => break line,
                    ["br", n] => {
                        number(n)?;
                        break line;
                    }
                    ["cond", a, b] => {
                        number(a)?;
                        number(b)?;
                        break line;
                    }
                    ["true" | "false"] => code.push(line),
                    _ => {
                        // Reuse the strict v1 instruction grammar, not its case expectations.
                        let one = format!(
                            "ownership-resources 1\ncase op accept normal\n{}\nendcase\n",
                            line.join(" ")
                        );
                        super::parse(&one)?;
                        code.push(line);
                    }
                }
            };
            if lines.next() != Some(vec!["endblock".into()]) {
                return Err("missing endblock".into());
            }
            blocks.push(Block { input, code, term });
        }
        cases.push(CfgCase {
            name: name.to_string(),
            expected: expected.to_string(),
            result: parse_ty(result)?,
            blocks,
            allocations,
            rc_objects,
            runtime: runtime.to_string(),
        });
    }
    if cases.is_empty() {
        return Err("empty CFG corpus".into());
    }
    Ok(cases)
}
// Type-directed cleanup belongs to the native observation wrapper, outside the
// modeled function. It consumes each returned field and selected sum shell.
fn drop_function(m: &mut Module, ty: &RType) -> Result<FunctionId> {
    let ir = ty.ir(m);
    let unit = m.intern_type(Type::Unit);
    let f = m.function(
        format!("cfg_drop_{}_{}", ir.0, m.functions.len()),
        Signature {
            parameters: vec![ir],
            result: unit,
        },
        Target::Cpu,
    );
    let b = FunctionBuilder::new(m, f)
        .map_err(|e| e.to_string())?
        .block(&[ir], origin())
        .map_err(|e| e.to_string())?;
    let value = m.functions[f.0].blocks[b.index].parameters[0].id;
    match ty {
        RType::Copy | RType::Boolean => {}
        RType::Owner => {
            let intrinsic = m
                .owned_rc_intrinsic(RcIntrinsic::Release, ir)
                .ok_or("return release contract")?;
            emit(
                m,
                f,
                b,
                unit,
                Operation::Intrinsic {
                    intrinsic,
                    arguments: vec![value],
                },
            )?;
        }
        RType::Pair(a, c) | RType::Record(a, c) => {
            let at = a.ir(m);
            let ct = c.ir(m);
            let av = emit(
                m,
                f,
                b,
                at,
                Operation::Project {
                    aggregate: value,
                    field: 0,
                },
            )?;
            let cv = emit(
                m,
                f,
                b,
                ct,
                Operation::Project {
                    aggregate: value,
                    field: 1,
                },
            )?;
            for (ty, value) in [(a.as_ref(), av), (c.as_ref(), cv)] {
                let function = drop_function(m, ty)?;
                emit(
                    m,
                    f,
                    b,
                    unit,
                    Operation::Call {
                        function,
                        arguments: vec![value],
                    },
                )?;
            }
        }
        RType::Sum(a, c) => {
            let int = m.intern_type(Type::I32);
            let boolean = m.intern_type(Type::Bool);
            let pair = m.intern_type(Type::Tuple(vec![ir, int]));
            let tagged = emit(m, f, b, pair, Operation::VariantTag(value))?;
            let owner = emit(
                m,
                f,
                b,
                ir,
                Operation::Project {
                    aggregate: tagged,
                    field: 0,
                },
            )?;
            let tag = emit(
                m,
                f,
                b,
                int,
                Operation::Project {
                    aggregate: tagged,
                    field: 1,
                },
            )?;
            let zero = m.constant(Constant::I32(0));
            let zero = emit(m, f, b, int, Operation::Constant(zero))?;
            let condition = emit(
                m,
                f,
                b,
                boolean,
                Operation::Compare {
                    op: Comparison::Eq,
                    lhs: tag,
                    rhs: zero,
                },
            )?;
            let mut branches = vec![];
            for (variant, ty) in [a.as_ref(), c.as_ref()].iter().enumerate() {
                let bb = FunctionBuilder::new(m, f)
                    .map_err(|e| e.to_string())?
                    .block(&[ir], origin())
                    .map_err(|e| e.to_string())?;
                let v = m.functions[f.0].blocks[bb.index].parameters[0].id;
                let t = ty.ir(m);
                let tuple = m.intern_type(Type::Tuple(vec![t]));
                let fields = emit(
                    m,
                    f,
                    bb,
                    tuple,
                    Operation::VariantUnpack { value: v, variant },
                )?;
                let v = emit(
                    m,
                    f,
                    bb,
                    t,
                    Operation::Project {
                        aggregate: fields,
                        field: 0,
                    },
                )?;
                let function = drop_function(m, ty)?;
                let value = emit(
                    m,
                    f,
                    bb,
                    unit,
                    Operation::Call {
                        function,
                        arguments: vec![v],
                    },
                )?;
                FunctionBuilder::new(m, f)
                    .map_err(|e| e.to_string())?
                    .terminate(
                        bb,
                        Terminator::Return {
                            value,
                            end_regions: vec![],
                        },
                    )
                    .map_err(|e| e.to_string())?;
                branches.push(Edge {
                    block: bb,
                    arguments: vec![owner],
                    end_regions: vec![],
                });
            }
            FunctionBuilder::new(m, f)
                .map_err(|e| e.to_string())?
                .terminate(
                    b,
                    Terminator::CondBr {
                        condition,
                        yes: branches[0].clone(),
                        no: branches[1].clone(),
                    },
                )
                .map_err(|e| e.to_string())?;
            return Ok(f);
        }
    }
    let constant = m.constant(Constant::Unit);
    let value = emit(m, f, b, unit, Operation::Constant(constant))?;
    FunctionBuilder::new(m, f)
        .map_err(|e| e.to_string())?
        .terminate(
            b,
            Terminator::Return {
                value,
                end_regions: vec![],
            },
        )
        .map_err(|e| e.to_string())?;
    Ok(f)
}
fn build_cfg(c: &CfgCase) -> Result<Option<(Module, FunctionId)>> {
    if c.blocks.first().is_none_or(|b| !b.input.is_empty()) {
        return Ok(None);
    }
    let mut m = Module::default();
    let result = c.result.ir(&mut m);
    let f = m.function(
        &c.name,
        Signature {
            parameters: vec![],
            result,
        },
        Target::Cpu,
    );
    let mut ids = vec![];
    for b in &c.blocks {
        let ts = b.input.iter().map(|t| t.ir(&mut m)).collect::<Vec<_>>();
        let id = FunctionBuilder::new(&mut m, f)
            .map_err(|e| e.to_string())?
            .block(&ts, origin())
            .map_err(|e| e.to_string())?;
        ids.push(id);
    }
    for (i, b) in c.blocks.iter().enumerate() {
        let block = ids[i];
        let params = m.functions[f.0].blocks[i].parameters.clone();
        let mut stack = params
            .into_iter()
            .map(|v| v.id)
            .zip(b.input.clone())
            .collect::<Vec<_>>();
        let mut ignored_allocations = 0;
        if !apply_code(
            &mut m,
            f,
            block,
            &mut stack,
            &mut ignored_allocations,
            &b.code,
        )? {
            return Ok(None);
        }
        let edge = |n: &str| -> Result<Option<Edge>> {
            let n = number(n)?;
            // Emit representable bad targets/type transfers unchanged so the
            // real structural verifier decides them, including unused edges.
            let target = BlockId {
                function: f,
                index: n,
            };
            Ok(Some(Edge {
                block: target,
                arguments: stack.iter().map(|(v, _)| *v).collect(),
                end_regions: vec![],
            }))
        };
        let term = match b.term[0].as_str() {
            "ret" => {
                if stack.len() != 1 {
                    return Ok(None);
                }
                Terminator::Return {
                    value: stack[0].0,
                    end_regions: vec![],
                }
            }
            "trap" => Terminator::Trap {
                end_regions: vec![],
            },
            "br" => {
                let Some(e) = edge(&b.term[1])? else {
                    return Ok(None);
                };
                Terminator::Br(e)
            }
            "cond" => {
                if !matches!(stack.first(), Some((_, RType::Boolean))) {
                    return Ok(None);
                }
                let Some(yes) = edge(&b.term[1])? else {
                    return Ok(None);
                };
                let Some(no) = edge(&b.term[2])? else {
                    return Ok(None);
                };
                Terminator::CondBr {
                    condition: stack[0].0,
                    yes,
                    no,
                }
            }
            _ => return Err("unparsed CFG terminator".into()),
        };
        FunctionBuilder::new(&mut m, f)
            .map_err(|e| e.to_string())?
            .terminate(block, term)
            .map_err(|e| e.to_string())?;
    }
    // Transfer the complete result through a real direct call, then consume it
    // in a separate typed observation wrapper before exiting with 37.
    let int = m.intern_type(Type::I32);
    let entry = m.function(
        format!("{}_entry", c.name),
        Signature {
            parameters: vec![],
            result: int,
        },
        Target::Cpu,
    );
    let b = FunctionBuilder::new(&mut m, entry)
        .map_err(|e| e.to_string())?
        .block(&[], origin())
        .map_err(|e| e.to_string())?;
    let returned = emit(
        &mut m,
        entry,
        b,
        result,
        Operation::Call {
            function: f,
            arguments: vec![],
        },
    )?;
    let function = drop_function(&mut m, &c.result)?;
    let unit = m.intern_type(Type::Unit);
    emit(
        &mut m,
        entry,
        b,
        unit,
        Operation::Call {
            function,
            arguments: vec![returned],
        },
    )?;
    let constant = m.constant(Constant::I32(37));
    let value = emit(&mut m, entry, b, int, Operation::Constant(constant))?;
    FunctionBuilder::new(&mut m, entry)
        .map_err(|e| e.to_string())?
        .terminate(
            b,
            Terminator::Return {
                value,
                end_regions: vec![],
            },
        )
        .map_err(|e| e.to_string())?;
    Ok(Some((m, entry)))
}
fn rust_category(c: &CfgCase) -> Result<String> {
    let Some((m, _)) = build_cfg(c)? else {
        return Ok("structure".into());
    };
    if verify(&m).is_err() {
        return Ok("structure".into());
    }
    Ok(if verify_owned(&m).is_err() {
        "ownership"
    } else {
        "accept"
    }
    .into())
}
fn rows(cases: &[CfgCase], text: &str) -> Result<()> {
    if text
        .lines()
        .ne(cases.iter().map(|c| format!("{} {}", c.name, c.expected)))
    {
        return Err("CFG result rows mismatch".into());
    }
    Ok(())
}
pub(in super::super) fn compare(file: &Path, lean: &Path, directory: &Path) -> Result<()> {
    fs::create_dir(directory).map_err(|e| e.to_string())?;
    let cases = parse_cfg(&fs::read_to_string(file).map_err(|e| e.to_string())?)?;
    let out = Command::new(lean)
        .arg(file)
        .output()
        .map_err(|e| e.to_string())?;
    if !out.status.success() {
        return Err(format!(
            "CFG Lean process failed: {}",
            String::from_utf8_lossy(&out.stderr)
        ));
    }
    rows(
        &cases,
        &String::from_utf8(out.stdout).map_err(|e| e.to_string())?,
    )?;
    for c in &cases {
        let got = rust_category(c)?;
        if got != c.expected {
            return Err(format!("{} Rust CFG mismatch: {got}", c.name));
        }
        if got == "accept" {
            let Some((m, entry)) = build_cfg(c)? else {
                return Err("accepted CFG disappeared".into());
            };
            let checked = verify(&m).map_err(|e| e.to_string())?;
            let path = directory.join(&c.name);
            fs::write(
                &path,
                compile_core_ir_to_elf(&checked, entry).map_err(|e| e.to_string())?,
            )
            .map_err(|e| e.to_string())?;
            fs::set_permissions(&path, fs::Permissions::from_mode(0o755))
                .map_err(|e| e.to_string())?;
            if c.runtime == "normal" {
                // This corpus has only 32-byte plain Rc bodies and 16-byte
                // owning sum shells. This is a fixture-specific classifier.
                let tracer = Path::new(env!("CARGO_MANIFEST_DIR"))
                    .join("../../tests/testcases/owned-memory/trace-rc-counts.py");
                let out = Command::new("python3")
                    .arg("-B")
                    .arg(tracer)
                    .arg(&path)
                    .args(["32", "--copy-only", "--allow-other-allocations"])
                    .output()
                    .map_err(|e| e.to_string())?;
                if !out.status.success() {
                    return Err(format!(
                        "{} CFG count observer failed: {}",
                        c.name,
                        String::from_utf8_lossy(&out.stderr)
                    ));
                }
                let counts = String::from_utf8(out.stdout).map_err(|e| e.to_string())?;
                let n = c.allocations;
                let r = c.rc_objects;
                if counts
                    != format!(
                        "{{\"allocations\": {n}, \"exit\": 37, \"frees\": {n}, \"initializes\": {r}, \"releases\": {r}, \"retains\": 0}}\n"
                    )
                {
                    return Err(format!("{} CFG refcount mismatch: {counts}", c.name));
                }
                fs::write(directory.join(format!("{}.counts.json", c.name)), counts)
                    .map_err(|e| e.to_string())?;
            }
            for site in 0..=c.allocations {
                let tracer = Path::new(env!("CARGO_MANIFEST_DIR"))
                    .join("../../tests/testcases/owned-memory/trace.py");
                let out = Command::new("python3")
                    .arg("-B")
                    .arg(tracer)
                    .arg(&path)
                    .arg(site.to_string())
                    .arg("0")
                    .output()
                    .map_err(|e| e.to_string())?;
                if !out.status.success() {
                    return Err(format!(
                        "{} trace failed: {}",
                        c.name,
                        String::from_utf8_lossy(&out.stderr)
                    ));
                }
                let trace = String::from_utf8(out.stdout).map_err(|e| e.to_string())?;
                fs::write(
                    directory.join(format!("{}.site{site}.json", c.name)),
                    &trace,
                )
                .map_err(|e| e.to_string())?;
                let attempts = observer_number(&trace, "attempts")?;
                let allocations = observer_number(&trace, "allocations")?;
                if (site == 0 && (attempts != c.allocations || allocations != c.allocations))
                    || (site > 0 && (attempts != site || allocations != site - 1))
                {
                    return Err(format!(
                        "{} ENOMEM site {site} was not reached: {trace}",
                        c.name
                    ));
                }
                if site == 0 && c.runtime == "normal" {
                    let n = c.allocations;
                    if trace
                        != format!(
                            "{{\"allocations\": {n}, \"attempts\": {n}, \"exit\": 37, \"frees\": {n}, \"live\": 0}}\n"
                        )
                    {
                        return Err(format!("{} normal trace mismatch: {trace}", c.name));
                    }
                } else if !trace.contains("\"signal\": 4") {
                    return Err(format!(
                        "{} expected SIGILL at site {site}: {trace}",
                        c.name
                    ));
                }
            }
        }
        println!("{} {got}", c.name);
    }
    println!("{} resource CFG cases matched", cases.len());
    Ok(())
}

pub(in super::super) fn self_test(file: &Path, lean: &Path, directory: &Path) -> Result<()> {
    compare(file, lean, directory)?;
    let cases = parse_cfg(&fs::read_to_string(file).map_err(|e| e.to_string())?)?;
    let wrong = directory.join("unreached-site.txt");
    fs::write(&wrong,"ownership-resources-cfg 1\ncase unreached accept c 1 0 trap\nblock\ntrap\nendblock\nendcase\n").map_err(|e|e.to_string())?;
    if compare(&wrong, lean, &directory.join("unreached-site-output")).is_ok() {
        return Err("unreached ENOMEM site accepted".into());
    }
    let wrong_counts = directory.join("wrong-counts.txt");
    fs::write(&wrong_counts,"ownership-resources-cfg 1\ncase hidden_count accept c 1 0 normal\nblock\nfresh\ndrop\ncopy\nret\nendblock\nendcase\n").map_err(|e|e.to_string())?;
    if compare(&wrong_counts, lean, &directory.join("wrong-counts-output")).is_ok() {
        return Err("missing Rc initialization observation accepted".into());
    }
    correspondence_controls(
        file,
        lean,
        directory,
        "ownership-resources-cfg 1\ncase probe accept c 0 0 normal\nblock\ncopy\nret\nendblock\nendcase\n",
        |s| parse_cfg(s).is_ok(),
        |s| rows(&cases, s).is_ok(),
        compare,
    )
}
