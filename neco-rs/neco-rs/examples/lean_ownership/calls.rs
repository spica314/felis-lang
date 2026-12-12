//! Multi-function fixture parser and comparisons; shares the actual IR emitter.
use super::*;

struct Case {
    name: String,
    expected: String,
    functions: Vec<Fixture>,
    calls: Vec<BTreeMap<usize, CallSpec>>,
}

fn parse_calls(text: &str) -> Result<Vec<Case>> {
    let mut lines = text
        .lines()
        .map(str::trim)
        .filter(|s| !s.is_empty() && !s.starts_with('#'));
    if lines.next().map(|line| {
        line.split(' ')
            .filter(|s| !s.is_empty())
            .collect::<Vec<_>>()
    }) != Some(vec!["ownership-calls", "1"])
    {
        return Err("unsupported call fixture version".into());
    }
    let mut cases = vec![];
    let mut names = BTreeSet::new();
    while let Some(line) = lines.next() {
        let words = line
            .split(' ')
            .filter(|s| !s.is_empty())
            .collect::<Vec<_>>();
        let ["case", name, expected] = words.as_slice() else {
            return Err("expected call case".into());
        };
        if !["accept", "structure", "ownership"].contains(expected)
            || !names.insert(name.to_string())
        {
            return Err("invalid or duplicate call case".into());
        }
        let mut functions = vec![];
        let mut calls = vec![];
        loop {
            let line = lines.next().ok_or("missing endcase")?;
            if line == "endcase" {
                break;
            }
            let header = line
                .split(' ')
                .filter(|s| !s.is_empty())
                .collect::<Vec<_>>();
            let ["fn", id, result] = header.as_slice() else {
                return Err("expected fn".into());
            };
            if number(id)? != functions.len() {
                return Err("function IDs must be contiguous from zero".into());
            }
            Ty::parse(result)?;
            let mut body = format!("ownership-fixtures 1\ncase {name}_{id} {expected} {result}\n");
            let mut sites = BTreeMap::new();
            loop {
                let line = lines.next().ok_or("missing endfn")?;
                if line == "endfn" {
                    break;
                }
                let words = line
                    .split(' ')
                    .filter(|s| !s.is_empty())
                    .collect::<Vec<_>>();
                if let ["call", dst, target, args @ ..] = words.as_slice() {
                    let (dst, ty) = dst.split_once(':').ok_or("expected call value:type")?;
                    let dst = number(dst)?;
                    let ty = Ty::parse(ty)?;
                    let site = CallSpec {
                        target: number(target)?,
                        args: args.iter().map(|a| number(a)).collect::<Result<_>>()?,
                    };
                    if sites.insert(dst, site).is_some() {
                        return Err("duplicate call destination".into());
                    }
                    body.push_str(&format!(
                        "{} {dst}\n",
                        match ty {
                            Ty::Unit => "unit",
                            Ty::Bool => "bool",
                            Ty::Owner => "new",
                        }
                    ));
                } else {
                    body.push_str(line);
                    body.push('\n');
                }
            }
            body.push_str("endcase\n");
            let mut parsed = parse(&body)?;
            if parsed.len() != 1 {
                return Err("nested case in function".into());
            }
            functions.push(parsed.remove(0));
            calls.push(sites);
        }
        cases.push(Case {
            name: name.to_string(),
            expected: expected.to_string(),
            functions,
            calls,
        });
    }
    if cases.is_empty() {
        return Err("empty corpus".into());
    }
    Ok(cases)
}

fn compare_rows(cases: &[Case], stdout: &str) -> Result<usize> {
    let rows = stdout.lines().collect::<Vec<_>>();
    if rows.len() != cases.len() {
        return Err("Lean call output count mismatch".into());
    }
    let mut counts = BTreeMap::new();
    for (c, row) in cases.iter().zip(rows) {
        let rust = rust_module_outcome(&c.functions, &c.calls)?;
        if row != format!("{} {}", c.name, c.expected) || rust != c.expected {
            return Err(format!(
                "{}: expected {}, Rust {rust}, Lean {row:?}",
                c.name, c.expected
            ));
        }
        *counts.entry(rust).or_insert(0) += 1;
    }
    println!("call outcomes: {counts:?}");
    Ok(cases.len())
}

pub(super) fn compare(file: &Path, lean: &Path) -> Result<usize> {
    let cases = parse_calls(&fs::read_to_string(file).map_err(|e| e.to_string())?)?;
    let output = Command::new(lean)
        .arg(file)
        .output()
        .map_err(|e| format!("Lean process: {e}"))?;
    if !output.status.success() {
        return Err(format!(
            "Lean calls failed: {}: {}",
            output.status,
            String::from_utf8_lossy(&output.stderr)
        ));
    }
    let count = compare_rows(
        &cases,
        &String::from_utf8(output.stdout).map_err(|e| e.to_string())?,
    )?;
    println!("{}: {count} calls matched", file.display());
    Ok(count)
}

pub(super) fn self_test(file: &Path, lean: &Path) -> Result<()> {
    compare(file, lean)?;
    let dir =
        std::env::temp_dir().join(format!("felis-lean-calls-self-test-{}", std::process::id()));
    fs::create_dir(&dir).map_err(|e| e.to_string())?;
    let result = (|| {
        let text = fs::read_to_string(file).map_err(|e| e.to_string())?;
        let cases = parse_calls(&text)?;
        let out = Command::new(lean)
            .arg(file)
            .output()
            .map_err(|e| e.to_string())?;
        if !out.status.success() {
            return Err("negative control baseline failed".into());
        }
        let actual = String::from_utf8(out.stdout).map_err(|e| e.to_string())?;
        let c = &cases[0];
        let wrong = if c.expected == "accept" {
            "ownership"
        } else {
            "accept"
        };
        let old = format!("{} {}", c.name, c.expected);
        if compare_rows(
            &cases,
            &actual.replacen(&old, &format!("{} {wrong}", c.name), 1),
        )
        .is_ok()
            || compare_rows(&cases, "").is_ok()
        {
            return Err("divergent/missing Lean output accepted".into());
        }
        let mismatch = dir.join("wrong.txt");
        fs::write(
            &mismatch,
            text.replacen(
                &format!("case {old}"),
                &format!("case {} {wrong}", c.name),
                1,
            ),
        )
        .map_err(|e| e.to_string())?;
        if compare(&mismatch, lean).is_ok() || compare(file, &dir.join("missing")).is_ok() {
            return Err("wrong expectation or missing process accepted".into());
        }
        let malformed = dir.join("malformed.txt");
        let bad_inputs = [
            text.replacen("ownership-calls 1", "ownership-calls 99", 1),
            "ownership-calls 1\ncase unknown accept\nfn 0 u\nblock 0\nexternal 0\nendblock\nendfn\nendcase\n".into(),
            "ownership-calls 1\ncase truncated accept\nfn 0 u\n".into(),
            "ownership-calls 1\n".into(),
        ];
        for bad in bad_inputs {
            if parse_calls(&bad).is_ok() {
                return Err("Rust accepted malformed calls".into());
            }
            fs::write(&malformed, bad).map_err(|e| e.to_string())?;
            let output = Command::new(lean)
                .arg(&malformed)
                .output()
                .map_err(|e| e.to_string())?;
            if output.status.success() {
                return Err("Lean accepted malformed calls".into());
            }
        }
        println!(
            "call negative controls: wrong expectation, divergent/missing rows, missing process, unsupported version/opcode, truncation, empty corpus detected"
        );
        Ok(())
    })();
    fs::remove_dir_all(&dir).map_err(|e| e.to_string())?;
    result
}
