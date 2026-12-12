//! Copy Rc signatures and count observations; payload data are independently asserted Booleans.
use super::resources::{emit, origin};
use super::*;
use neco_rs::compile_core_ir_to_elf;
use std::os::unix::fs::PermissionsExt;
struct Case {
    name: String,
    expected: String,
    ops: Vec<String>,
}
fn parse_copy(text: &str) -> Result<Vec<Case>> {
    let mut ls = text
        .lines()
        .map(str::trim)
        .filter(|l| !l.is_empty() && !l.starts_with('#'))
        .map(|l| l.split(' ').filter(|s| !s.is_empty()).collect::<Vec<_>>());
    if ls.next() != Some(vec!["ownership-rc-copy", "1"]) {
        return Err("unsupported Copy Rc version".into());
    }
    let mut out = vec![];
    let mut names = BTreeSet::new();
    while let Some(line) = ls.next() {
        let ["case", name, expected] = line.as_slice() else {
            return Err("expected Copy Rc case".into());
        };
        if name.is_empty()
            || !name
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-')
            || !names.insert(*name)
            || !["accept", "structure", "ownership"].contains(expected)
        {
            return Err("invalid Copy Rc case".into());
        }
        let mut ops = vec![];
        loop {
            let line = ls.next().ok_or("missing endcase")?;
            match line.as_slice() {
                ["endcase"] => break,
                [
                    op @ ("fresh" | "fresh-false" | "share" | "read" | "read-true" | "read-false"
                    | "release" | "swap"),
                ] => ops.push(op.to_string()),
                _ => return Err("unknown Copy Rc operation".into()),
            }
        }
        out.push(Case {
            name: name.to_string(),
            expected: expected.to_string(),
            ops,
        });
    }
    if out.is_empty() {
        return Err("empty Copy Rc corpus".into());
    }
    Ok(out)
}
fn build(c: &Case) -> Result<Option<(Module, FunctionId)>> {
    let mut m = Module::default();
    let boolean = m.intern_type(Type::Bool);
    let unit = m.intern_type(Type::Unit);
    let int = m.intern_type(Type::I32);
    let handle = m.intern_type(Type::Resource {
        kind: ResourceKind::Rc {
            name: "LeanCopyRc".into(),
        },
        arguments: vec![boolean],
    });
    let f = m.function(
        &c.name,
        Signature {
            parameters: vec![],
            result: int,
        },
        Target::Cpu,
    );
    let b = FunctionBuilder::new(&mut m, f)
        .map_err(|e| e.to_string())?
        .block(&[], origin())
        .map_err(|e| e.to_string())?;
    let mut stack = vec![];
    let mut reads = vec![];
    for op in &c.ops {
        match op.as_str() {
            "fresh" | "fresh-false" => {
                let constant = m.constant(Constant::Bool(op == "fresh"));
                let payload = emit(&mut m, f, b, boolean, Operation::Constant(constant))?;
                let i = m
                    .owned_rc_intrinsic(RcIntrinsic::New, handle)
                    .ok_or("new contract")?;
                stack.insert(
                    0,
                    emit(
                        &mut m,
                        f,
                        b,
                        handle,
                        Operation::Intrinsic {
                            intrinsic: i,
                            arguments: vec![payload],
                        },
                    )?,
                );
            }
            "swap" => {
                if stack.len() < 2 {
                    return Ok(None);
                }
                stack.swap(0, 1);
            }
            "share" | "read" | "read-true" | "read-false" => {
                if stack.is_empty() {
                    return Ok(None);
                }
                let value = stack.remove(0);
                let intrinsic = m
                    .owned_rc_intrinsic(
                        if op == "share" {
                            RcIntrinsic::Share
                        } else {
                            RcIntrinsic::Read
                        },
                        handle,
                    )
                    .ok_or("owner-return contract")?;
                let result = m.intrinsics[intrinsic.0].signature.result;
                let tuple = emit(
                    &mut m,
                    f,
                    b,
                    result,
                    Operation::Intrinsic {
                        intrinsic,
                        arguments: vec![value],
                    },
                )?;
                let original = emit(
                    &mut m,
                    f,
                    b,
                    handle,
                    Operation::Project {
                        aggregate: tuple,
                        field: 0,
                    },
                )?;
                let added = emit(
                    &mut m,
                    f,
                    b,
                    if op == "share" { handle } else { boolean },
                    Operation::Project {
                        aggregate: tuple,
                        field: 1,
                    },
                )?;
                stack.insert(0, original);
                if op == "share" {
                    stack.insert(0, added);
                } else {
                    reads.push((added, op != "read-false"));
                } // read's Copy result is erased only here.
            }
            "release" => {
                if stack.is_empty() {
                    return Ok(None);
                }
                let value = stack.remove(0);
                let intrinsic = m
                    .owned_rc_intrinsic(RcIntrinsic::Release, handle)
                    .ok_or("release contract")?;
                emit(
                    &mut m,
                    f,
                    b,
                    unit,
                    Operation::Intrinsic {
                        intrinsic,
                        arguments: vec![value],
                    },
                )?;
            }
            _ => return Err("unparsed Copy Rc op".into()),
        }
    }
    // Copy payloads are absent from the rights model, but native reads must
    // still return the independently asserted Boolean, including after shares.
    let mut current = b;
    for (condition, expected) in reads {
        let yes = FunctionBuilder::new(&mut m, f)
            .map_err(|e| e.to_string())?
            .block(&[], origin())
            .map_err(|e| e.to_string())?;
        let no = FunctionBuilder::new(&mut m, f)
            .map_err(|e| e.to_string())?
            .block(&[], origin())
            .map_err(|e| e.to_string())?;
        let constant = m.constant(Constant::I32(99));
        let value = emit(&mut m, f, no, int, Operation::Constant(constant))?;
        FunctionBuilder::new(&mut m, f)
            .map_err(|e| e.to_string())?
            .terminate(
                no,
                Terminator::Return {
                    value,
                    end_regions: vec![],
                },
            )
            .map_err(|e| e.to_string())?;
        FunctionBuilder::new(&mut m, f)
            .map_err(|e| e.to_string())?
            .terminate(
                current,
                Terminator::CondBr {
                    condition,
                    yes: Edge {
                        block: if expected { yes } else { no },
                        arguments: vec![],
                        end_regions: vec![],
                    },
                    no: Edge {
                        block: if expected { no } else { yes },
                        arguments: vec![],
                        end_regions: vec![],
                    },
                },
            )
            .map_err(|e| e.to_string())?;
        current = yes;
    }
    let constant = m.constant(Constant::I32(37));
    let value = emit(&mut m, f, current, int, Operation::Constant(constant))?;
    FunctionBuilder::new(&mut m, f)
        .map_err(|e| e.to_string())?
        .terminate(
            current,
            Terminator::Return {
                value,
                end_regions: vec![],
            },
        )
        .map_err(|e| e.to_string())?;
    Ok(Some((m, f)))
}
fn rows(cases: &[Case], text: &str) -> Result<()> {
    if text
        .lines()
        .ne(cases.iter().map(|c| format!("{} {}", c.name, c.expected)))
    {
        return Err("Copy Rc rows mismatch".into());
    }
    Ok(())
}
pub(super) fn compare(file: &Path, lean: &Path, directory: &Path) -> Result<()> {
    fs::create_dir(directory).map_err(|e| e.to_string())?;
    let cases = parse_copy(&fs::read_to_string(file).map_err(|e| e.to_string())?)?;
    let out = Command::new(lean)
        .arg(file)
        .output()
        .map_err(|e| e.to_string())?;
    if !out.status.success() {
        return Err(format!(
            "Copy Rc Lean failed: {}",
            String::from_utf8_lossy(&out.stderr)
        ));
    }
    rows(
        &cases,
        &String::from_utf8(out.stdout).map_err(|e| e.to_string())?,
    )?;
    for c in &cases {
        let Some((m, f)) = build(c)? else {
            if c.expected != "structure" {
                return Err(format!("{} unexpected stack shape", c.name));
            }
            println!("{} structure", c.name);
            continue;
        };
        let checked = verify(&m).map_err(|e| e.to_string())?;
        if verify_owned(&m).is_err() {
            if c.expected != "ownership" {
                return Err(format!("{} unexpected ownership error", c.name));
            }
            println!("{} ownership", c.name);
            continue;
        }
        if c.expected != "accept" {
            return Err(format!("{} unexpectedly accepted", c.name));
        }
        let path = directory.join(&c.name);
        fs::write(
            &path,
            compile_core_ir_to_elf(&checked, f).map_err(|e| e.to_string())?,
        )
        .map_err(|e| e.to_string())?;
        fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).map_err(|e| e.to_string())?;
        let n = c
            .ops
            .iter()
            .filter(|s| ["fresh", "fresh-false"].contains(&s.as_str()))
            .count();
        let retains = c.ops.iter().filter(|s| s.as_str() == "share").count();
        let releases = c.ops.iter().filter(|s| s.as_str() == "release").count();
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/owned-memory");
        let out = Command::new("python3")
            .arg("-B")
            .arg(root.join("trace-rc-counts.py"))
            .arg(&path)
            .args(["32", "--copy-only"])
            .output()
            .map_err(|e| e.to_string())?;
        if !out.status.success() {
            return Err(format!(
                "{} count observer failed: {}",
                c.name,
                String::from_utf8_lossy(&out.stderr)
            ));
        }
        let counts = String::from_utf8(out.stdout).map_err(|e| e.to_string())?;
        let expected = format!(
            "{{\"allocations\": {n}, \"exit\": 37, \"frees\": {n}, \"initializes\": {n}, \"releases\": {releases}, \"retains\": {retains}}}\n"
        );
        if counts != expected {
            return Err(format!("{} count trace mismatch: {counts}", c.name));
        }
        fs::write(directory.join(format!("{}.counts.json", c.name)), counts)
            .map_err(|e| e.to_string())?;
        for site in 0..=n {
            let out = Command::new("python3")
                .arg("-B")
                .arg(root.join("trace.py"))
                .arg(&path)
                .arg(site.to_string())
                .arg("0")
                .output()
                .map_err(|e| e.to_string())?;
            if !out.status.success() {
                return Err(format!(
                    "{} allocation observer failed: {}",
                    c.name,
                    String::from_utf8_lossy(&out.stderr)
                ));
            }
            let trace = String::from_utf8(out.stdout).map_err(|e| e.to_string())?;
            if (site == 0
                && (observer_number(&trace, "attempts")? != n
                    || observer_number(&trace, "allocations")? != n))
                || (site > 0
                    && (observer_number(&trace, "attempts")? != site
                        || observer_number(&trace, "allocations")? != site - 1))
            {
                return Err(format!(
                    "{} ENOMEM site {site} was not reached: {trace}",
                    c.name
                ));
            }
            if site == 0 {
                if trace
                    != format!(
                        "{{\"allocations\": {n}, \"attempts\": {n}, \"exit\": 37, \"frees\": {n}, \"live\": 0}}\n"
                    )
                {
                    return Err(format!("{} normal allocation mismatch: {trace}", c.name));
                }
            } else if !trace.contains("\"signal\": 4") {
                return Err(format!(
                    "{} ENOMEM site {site} did not trap: {trace}",
                    c.name
                ));
            }
            fs::write(directory.join(format!("{}.site{site}.json", c.name)), trace)
                .map_err(|e| e.to_string())?;
        }
        println!(
            "{} accept; {n} objects, {retains} retains, {releases} releases",
            c.name
        );
    }
    println!("{} Copy Rc cases matched", cases.len());
    Ok(())
}

pub(super) fn self_test(file: &Path, lean: &Path, directory: &Path) -> Result<()> {
    compare(file, lean, directory)?;
    let cases = parse_copy(&fs::read_to_string(file).map_err(|e| e.to_string())?)?;
    let mismatch = directory.join("wrong-read.txt");
    fs::write(
        &mismatch,
        "ownership-rc-copy 1\ncase wrong_read accept\nfresh-false\nread-true\nrelease\nendcase\n",
    )
    .map_err(|e| e.to_string())?;
    if compare(&mismatch, lean, &directory.join("wrong-read-output")).is_ok() {
        return Err("incorrect payload read assertion accepted".into());
    }
    correspondence_controls(
        file,
        lean,
        directory,
        "ownership-rc-copy 1\ncase probe accept\nfresh\nrelease\nendcase\n",
        |s| parse_copy(s).is_ok(),
        |s| rows(&cases, s).is_ok(),
        compare,
    )
}
