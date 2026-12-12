//! Concrete typed heap snapshots and finite native callback correspondence.
//! This does not translate arbitrary source/CFGs into the Lean model.
use super::resources::{emit, origin};
use super::*;
use neco_rs::compile_core_ir_to_elf;
use std::os::unix::fs::PermissionsExt;

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Shape {
    Copy,
    Opaque,
    Rc(usize),
    Pair(Box<Shape>, Box<Shape>),
    Sum(Box<Shape>, Box<Shape>),
}
#[derive(Clone, Debug)]
enum Value {
    Copy,
    Opaque(usize),
    Rc(usize, usize, usize), // schema, right, object
    Pair(Box<Value>, Box<Value>),
    Left(Shape, Box<Value>),
    Right(Shape, Box<Value>),
}
impl Value {
    fn shape(&self) -> Shape {
        match self {
            Self::Copy => Shape::Copy,
            Self::Opaque(_) => Shape::Opaque,
            Self::Rc(s, _, _) => Shape::Rc(*s),
            Self::Pair(a, b) => Shape::Pair(Box::new(a.shape()), Box::new(b.shape())),
            Self::Left(other, a) => Shape::Sum(Box::new(a.shape()), Box::new(other.clone())),
            Self::Right(other, b) => Shape::Sum(Box::new(other.clone()), Box::new(b.shape())),
        }
    }
    fn handles(&self, out: &mut Vec<(usize, usize, usize)>) {
        match self {
            Self::Rc(s, r, o) => out.push((*s, *r, *o)),
            Self::Pair(a, b) => {
                a.handles(out);
                b.handles(out);
            }
            Self::Left(_, v) | Self::Right(_, v) => v.handles(out),
            Self::Copy | Self::Opaque(_) => {}
        }
    }
}
impl Shape {
    fn copyable(&self) -> bool {
        match self {
            Self::Copy => true,
            Self::Opaque | Self::Rc(_) => false,
            Self::Pair(a, b) | Self::Sum(a, b) => a.copyable() && b.copyable(),
        }
    }
    // Fixture-specific ABI sizing for Unit, binary products/sums and Rc handles.
    // This only selects candidates; the observer still requires both descriptor
    // code pointers, initialization, each count write and the final zero.
    fn words(&self) -> Result<usize> {
        match self {
            Self::Copy => Ok(0),
            Self::Opaque => Err("unmapped opaque size".into()),
            Self::Rc(_) => Ok(1),
            Self::Pair(a, b) => a
                .words()?
                .checked_add(b.words()?)
                .ok_or("payload size overflow".into()),
            Self::Sum(a, b) if self.copyable() => a
                .words()?
                .checked_add(b.words()?)
                .and_then(|n| n.checked_add(1))
                .ok_or("sum size overflow".into()),
            Self::Sum(_, _) => Ok(1),
        }
    }
}
struct Case {
    name: String,
    expected: String,
    schemas: Vec<Shape>,
    objects: Vec<Option<(usize, Value)>>,
    frames: Vec<Vec<Value>>,
    temporary: Vec<Value>,
    // Native counts are independent fixture expectations, not computed from IR.
    allocations: usize,
    initializes: usize,
    retains: usize,
    releases: usize,
    oom: Vec<String>,
}
struct Words<'a> {
    words: &'a [&'a str],
    at: usize,
}
impl<'a> Words<'a> {
    fn pop(&mut self) -> Result<&'a str> {
        let s = *self.words.get(self.at).ok_or("truncated heap tree")?;
        self.at += 1;
        Ok(s)
    }
    fn number(&mut self) -> Result<usize> {
        number(self.pop()?)
    }
    fn shape(&mut self) -> Result<Shape> {
        Ok(match self.pop()? {
            "c" => Shape::Copy,
            "o" => Shape::Opaque,
            "r" => Shape::Rc(self.number()?),
            "p" => Shape::Pair(Box::new(self.shape()?), Box::new(self.shape()?)),
            "s" => Shape::Sum(Box::new(self.shape()?), Box::new(self.shape()?)),
            _ => return Err("invalid heap type".into()),
        })
    }
    fn value(&mut self) -> Result<Value> {
        Ok(match self.pop()? {
            "c" => Value::Copy,
            "o" => Value::Opaque(self.number()?),
            "r" => Value::Rc(self.number()?, self.number()?, self.number()?),
            "p" => Value::Pair(Box::new(self.value()?), Box::new(self.value()?)),
            "l" => Value::Left(self.shape()?, Box::new(self.value()?)),
            "q" => Value::Right(self.shape()?, Box::new(self.value()?)),
            _ => return Err("invalid heap value".into()),
        })
    }
    fn finish(self) -> Result<()> {
        if self.at == self.words.len() {
            Ok(())
        } else {
            Err("trailing heap tree tokens".into())
        }
    }
}
struct Lines<'a> {
    lines: Vec<Vec<&'a str>>,
    at: usize,
}
impl<'a> Lines<'a> {
    fn pop(&mut self) -> Result<Vec<&'a str>> {
        let s = self
            .lines
            .get(self.at)
            .ok_or("truncated heap case")?
            .clone();
        self.at += 1;
        Ok(s)
    }
    fn exact(&mut self, expected: &[&str]) -> Result<()> {
        if self.pop()? == expected {
            Ok(())
        } else {
            Err(format!("expected {}", expected.join(" ")))
        }
    }
    fn values(&mut self, end: &str) -> Result<Vec<Value>> {
        let mut out = vec![];
        loop {
            let line = self.pop()?;
            if line == [end] {
                return Ok(out);
            }
            let ["value", words @ ..] = line.as_slice() else {
                return Err("expected heap value".into());
            };
            let mut words = Words { words, at: 0 };
            out.push(words.value()?);
            words.finish()?;
        }
    }
    fn naturals(&mut self, label: &str) -> Result<Vec<usize>> {
        let line = self.pop()?;
        let [first, words @ ..] = line.as_slice() else {
            return Err("missing heap ledger field".into());
        };
        if *first != label {
            return Err(format!("expected {label}"));
        }
        words.iter().map(|s| number(s)).collect()
    }
}
fn parse_heap(text: &str) -> Result<Vec<Case>> {
    let mut lines = Lines {
        lines: text
            .lines()
            .map(str::trim)
            .filter(|l| !l.is_empty() && !l.starts_with('#'))
            .map(|l| l.split(' ').filter(|s| !s.is_empty()).collect())
            .collect(),
        at: 0,
    };
    lines.exact(&["ownership-typed-heap", "1"])?;
    let mut out = vec![];
    let mut names = BTreeSet::new();
    while lines.at < lines.lines.len() {
        let line = lines.pop()?;
        let ["case", name, expected] = line.as_slice() else {
            return Err("expected heap case".into());
        };
        if name.is_empty()
            || !name
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-')
            || !names.insert(*name)
            || !["accept", "reject"].contains(expected)
        {
            return Err("invalid heap case".into());
        }
        lines.exact(&["schemas"])?;
        let mut schemas = vec![];
        loop {
            let line = lines.pop()?;
            if line == ["end-schemas"] {
                break;
            }
            let ["type", words @ ..] = line.as_slice() else {
                return Err("expected heap type".into());
            };
            let mut words = Words { words, at: 0 };
            schemas.push(words.shape()?);
            words.finish()?;
        }
        lines.exact(&["objects"])?;
        let mut objects = vec![];
        loop {
            let line = lines.pop()?;
            if line == ["end-objects"] {
                break;
            }
            if line == ["retired"] {
                objects.push(None);
                continue;
            }
            let ["object", schema, words @ ..] = line.as_slice() else {
                return Err("expected heap object".into());
            };
            let mut words = Words { words, at: 0 };
            objects.push(Some((number(schema)?, words.value()?)));
            words.finish()?;
        }
        lines.exact(&["frames"])?;
        let mut frames = vec![];
        loop {
            let line = lines.pop()?;
            if line == ["end-frames"] {
                break;
            }
            if line != ["frame"] {
                return Err("expected heap frame".into());
            }
            frames.push(lines.values("end-frame")?);
        }
        lines.exact(&["temporary"])?;
        let temporary = lines.values("end-temporary")?;
        lines.exact(&["handles"])?;
        loop {
            let line = lines.pop()?;
            match line.as_slice() {
                ["end-handles"] => break,
                ["handle", right, object] => {
                    number(right)?;
                    number(object)?;
                }
                _ => return Err("expected heap handle".into()),
            }
        }
        lines.naturals("dead-rights")?;
        if lines.naturals("next-right")?.len() != 1 {
            return Err("expected next-right natural".into());
        }
        lines.naturals("counts")?;
        lines.naturals("dead-objects")?;
        let hosts = lines.pop()?;
        let ["hosts", hosts @ ..] = hosts.as_slice() else {
            return Err("expected hosts".into());
        };
        for word in hosts {
            if *word != "-" {
                number(word)?;
            }
        }
        let native = lines.naturals("native")?;
        let [allocations, initializes, retains, releases] = native.as_slice() else {
            return Err("expected four native counts".into());
        };
        let oom_line = lines.pop()?;
        let ["oom", failures @ ..] = oom_line.as_slice() else {
            return Err("expected oom outcomes".into());
        };
        if failures.len() != *allocations
            || failures.iter().any(|o| !["sigill", "exit101"].contains(o))
        {
            return Err("invalid native ENOMEM expectations".into());
        }
        lines.exact(&["endcase"])?;
        out.push(Case {
            name: name.to_string(),
            expected: expected.to_string(),
            schemas,
            objects,
            frames,
            temporary,
            allocations: *allocations,
            initializes: *initializes,
            retains: *retains,
            releases: *releases,
            oom: failures.iter().map(|s| s.to_string()).collect(),
        });
    }
    if out.is_empty() {
        return Err("empty typed heap corpus".into());
    }
    Ok(out)
}

struct Native {
    m: Module,
    f: FunctionId,
    block: BlockId,
    wrappers: Vec<TypeId>,
    rcs: Vec<TypeId>,
    types: BTreeMap<Shape, TypeId>,
    rights: BTreeMap<usize, ValueId>,
}
impl Native {
    fn emit(&mut self, ty: TypeId, op: Operation) -> Result<ValueId> {
        emit(&mut self.m, self.f, self.block, ty, op)
    }
    fn shape(&mut self, shape: &Shape) -> Result<TypeId> {
        if let Some(t) = self.types.get(shape) {
            return Ok(*t);
        }
        let ty = match shape {
            Shape::Copy => Type::Unit,
            Shape::Opaque => return Err("opaque native destructor has no mapped primitive".into()),
            Shape::Rc(schema) => {
                return self
                    .rcs
                    .get(*schema)
                    .copied()
                    .ok_or("unknown native schema".into());
            }
            Shape::Pair(a, b) => Type::Tuple(vec![self.shape(a)?, self.shape(b)?]),
            Shape::Sum(a, b) => Type::Adt {
                name: format!("HeapSum{}", self.types.len()),
                arguments: vec![],
                variants: vec![
                    Variant {
                        name: "left".into(),
                        fields: vec![self.shape(a)?],
                    },
                    Variant {
                        name: "right".into(),
                        fields: vec![self.shape(b)?],
                    },
                ],
            },
        };
        let t = self.m.intern_type(ty);
        self.types.insert(shape.clone(), t);
        Ok(t)
    }
    fn value(&mut self, value: &Value) -> Result<ValueId> {
        let ty = self.shape(&value.shape())?;
        match value {
            Value::Copy => {
                let c = self.m.constant(Constant::Unit);
                self.emit(ty, Operation::Constant(c))
            }
            Value::Opaque(right) => Err(format!("unmapped opaque native owner {right}")),
            Value::Rc(_, right, _) => self
                .rights
                .remove(right)
                .ok_or(format!("missing native right {right}")),
            Value::Pair(a, b) => {
                let fields = vec![self.value(a)?, self.value(b)?];
                self.emit(ty, Operation::Aggregate(fields))
            }
            Value::Left(_, v) | Value::Right(_, v) => {
                let fields = vec![self.value(v)?];
                self.emit(
                    ty,
                    Operation::Variant {
                        variant: usize::from(matches!(value, Value::Right(..))),
                        fields,
                    },
                )
            }
        }
    }
    fn release(&mut self, ty: TypeId, value: ValueId) -> Result<()> {
        let callbacks = self
            .m
            .owned_payload_functions(ty)
            .map_err(|e| e.to_string())?;
        let unit = self.m.intern_type(Type::Unit);
        self.emit(
            unit,
            Operation::Call {
                function: callbacks.drop,
                arguments: vec![value],
            },
        )?;
        Ok(())
    }
    // Read each external Rc leaf once before releasing its returned owner.
    // The selected variant is a fixture value; actual callback CFGs still
    // dispatch their own tags when disposing cloned payloads.
    fn observe(&mut self, spec: &Value, value: ValueId) -> Result<()> {
        match spec {
            Value::Copy => Ok(()),
            Value::Opaque(_) => Err("unmapped opaque observer".into()),
            Value::Rc(schema, _, _) => {
                let wrapper = self.wrappers[*schema];
                let rc = self.rcs[*schema];
                let callbacks = self
                    .m
                    .owned_payload_functions(wrapper)
                    .map_err(|e| e.to_string())?;
                let pair = self.m.intern_type(Type::Tuple(vec![rc, wrapper]));
                let read = self.emit(
                    pair,
                    Operation::RcRead {
                        value,
                        clone: callbacks.clone,
                    },
                )?;
                let owner = self.emit(
                    rc,
                    Operation::Project {
                        aggregate: read,
                        field: 0,
                    },
                )?;
                let cloned = self.emit(
                    wrapper,
                    Operation::Project {
                        aggregate: read,
                        field: 1,
                    },
                )?;
                self.release(wrapper, cloned)?;
                self.release(rc, owner)
            }
            Value::Pair(a, b) => {
                let ta = self.shape(&a.shape())?;
                let tb = self.shape(&b.shape())?;
                let va = self.emit(
                    ta,
                    Operation::Project {
                        aggregate: value,
                        field: 0,
                    },
                )?;
                let vb = self.emit(
                    tb,
                    Operation::Project {
                        aggregate: value,
                        field: 1,
                    },
                )?;
                self.observe(a, va)?;
                self.observe(b, vb)
            }
            Value::Left(other, v) | Value::Right(other, v) => {
                let variant = usize::from(matches!(spec, Value::Right(..)));
                let tv = self.shape(&v.shape())?;
                let tuple = self.m.intern_type(Type::Tuple(vec![tv]));
                let fields = self.emit(tuple, Operation::VariantUnpack { value, variant })?;
                let child = self.emit(
                    tv,
                    Operation::Project {
                        aggregate: fields,
                        field: 0,
                    },
                )?;
                // The inactive shape was also constructed/verified, including
                // nominal schema references; it is never erased by its tag.
                self.shape(other)?;
                self.observe(v, child)
            }
        }
    }
}
fn build(c: &Case) -> Result<(Module, FunctionId)> {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let mut wrappers = vec![];
    for i in 0..c.schemas.len() {
        wrappers.push(TypeId(m.types.len()));
        m.types.push(Type::Struct {
            name: format!("ReservedHeapPayload{i}"),
            fields: vec![],
        }); // filled before verification
    }
    let rcs = wrappers
        .iter()
        .enumerate()
        .map(|(i, t)| {
            m.intern_type(Type::Resource {
                kind: ResourceKind::Rc {
                    name: format!("HeapSchema{i}"),
                },
                arguments: vec![*t],
            })
        })
        .collect();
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
    let mut n = Native {
        m,
        f,
        block,
        wrappers,
        rcs,
        types: BTreeMap::new(),
        rights: BTreeMap::new(),
    };
    for (i, shape) in c.schemas.iter().enumerate() {
        let field = n.shape(shape)?;
        n.m.types[n.wrappers[i].0] = Type::Struct {
            name: format!("HeapPayload{i}"),
            fields: vec![field],
        };
    }
    let mut incoming = vec![];
    for frame in &c.frames {
        for v in frame {
            v.handles(&mut incoming);
        }
    }
    for v in &c.temporary {
        v.handles(&mut incoming);
    }
    for (_, v) in c.objects.iter().flatten() {
        v.handles(&mut incoming);
    }
    for (object, entry) in c.objects.iter().enumerate() {
        let Some((schema, payload)) = entry else {
            continue;
        };
        let payload = n.value(payload)?;
        let wrapper = *n.wrappers.get(*schema).ok_or("unknown object schema")?;
        let rc = n.rcs[*schema];
        let payload = n.emit(wrapper, Operation::Aggregate(vec![payload]))?;
        let callbacks =
            n.m.owned_payload_functions(wrapper)
                .map_err(|e| e.to_string())?;
        let mut owner = n.emit(
            rc,
            Operation::RcNew {
                payload,
                clone: callbacks.clone,
                drop: callbacks.drop,
            },
        )?;
        let claims: Vec<_> = incoming.iter().filter(|(_, _, o)| *o == object).collect();
        if claims.is_empty() {
            return Err("native live object without a right".into());
        }
        for (index, (actual, right, _)) in claims.iter().enumerate() {
            if *actual != *schema {
                return Err("native schema mismatch".into());
            }
            let handle = if index + 1 == claims.len() {
                owner
            } else {
                let pair = n.m.intern_type(Type::Tuple(vec![rc, rc]));
                let shared = n.emit(pair, Operation::RcShare(owner))?;
                owner = n.emit(
                    rc,
                    Operation::Project {
                        aggregate: shared,
                        field: 0,
                    },
                )?;
                n.emit(
                    rc,
                    Operation::Project {
                        aggregate: shared,
                        field: 1,
                    },
                )?
            };
            if n.rights.insert(*right, handle).is_some() {
                return Err("duplicate native right".into());
            }
        }
    }
    // Saved frame values are observed after the active frame; they are never
    // handed to a payload callback as unmodeled extra operands.
    for frame in &c.frames {
        for spec in frame {
            let value = n.value(spec)?;
            n.observe(spec, value)?;
        }
    }
    for spec in &c.temporary {
        let value = n.value(spec)?;
        n.observe(spec, value)?;
    }
    if !n.rights.is_empty() {
        return Err("native builder left hidden rights".into());
    }
    let c = n.m.constant(Constant::I32(37));
    let value = n.emit(int, Operation::Constant(c))?;
    FunctionBuilder::new(&mut n.m, f)
        .map_err(|e| e.to_string())?
        .terminate(
            block,
            Terminator::Return {
                value,
                end_regions: vec![],
            },
        )
        .map_err(|e| e.to_string())?;
    Ok((n.m, f))
}
fn rows(cases: &[Case], text: &str) -> Result<()> {
    if text
        .lines()
        .ne(cases.iter().map(|c| format!("{} {}", c.name, c.expected)))
    {
        return Err("typed heap rows mismatch".into());
    }
    Ok(())
}
pub(super) fn compare(file: &Path, lean: &Path, directory: &Path) -> Result<()> {
    fs::create_dir(directory).map_err(|e| e.to_string())?;
    let cases = parse_heap(&fs::read_to_string(file).map_err(|e| e.to_string())?)?;
    let output = Command::new(lean)
        .arg(file)
        .output()
        .map_err(|e| e.to_string())?;
    if !output.status.success() {
        return Err(format!(
            "heap checker failed: {}",
            String::from_utf8_lossy(&output.stderr)
        ));
    }
    rows(
        &cases,
        &String::from_utf8(output.stdout).map_err(|e| e.to_string())?,
    )?;
    for c in &cases {
        if c.expected == "reject" {
            println!(
                "{} reject (snapshot checker; no Rust rejection claim)",
                c.name
            );
            continue;
        }
        let (m, f) = build(c)?;
        verify_owned(&m).map_err(|e| e.to_string())?;
        let verified = verify(&m).map_err(|e| e.to_string())?;
        let path = directory.join(&c.name);
        fs::write(
            &path,
            compile_core_ir_to_elf(&verified, f).map_err(|e| e.to_string())?,
        )
        .map_err(|e| e.to_string())?;
        fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).map_err(|e| e.to_string())?;
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/owned-memory");
        let sizes = c
            .schemas
            .iter()
            .map(|s| {
                s.words()?
                    .checked_add(3)
                    .and_then(|n| n.checked_mul(8))
                    .ok_or("Rc size overflow".to_string())
            })
            .collect::<Result<BTreeSet<_>>>()?
            .iter()
            .map(usize::to_string)
            .collect::<Vec<_>>()
            .join(",");
        let output = Command::new("python3")
            .arg("-B")
            .arg(root.join("trace-rc-counts.py"))
            .arg(&path)
            .arg(&sizes)
            .output()
            .map_err(|e| e.to_string())?;
        if !output.status.success() {
            return Err(format!(
                "{} count observer failed: {}",
                c.name,
                String::from_utf8_lossy(&output.stderr)
            ));
        }
        let trace = String::from_utf8(output.stdout).map_err(|e| e.to_string())?;
        let expected = format!(
            "{{\"allocations\": {}, \"exit\": 37, \"frees\": {}, \"initializes\": {}, \"releases\": {}, \"retains\": {}}}\n",
            c.allocations, c.allocations, c.initializes, c.releases, c.retains
        );
        if trace != expected {
            return Err(format!(
                "{} count mismatch: {trace}; expected {expected}",
                c.name
            ));
        }
        fs::write(directory.join(format!("{}.counts.json", c.name)), trace)
            .map_err(|e| e.to_string())?;
        for site in 0..=c.allocations {
            let output = Command::new("python3")
                .arg("-B")
                .arg(root.join("trace.py"))
                .arg(&path)
                .arg(site.to_string())
                .arg("0")
                .output()
                .map_err(|e| e.to_string())?;
            if !output.status.success() {
                return Err(format!(
                    "{} allocation observer failed: {}",
                    c.name,
                    String::from_utf8_lossy(&output.stderr)
                ));
            }
            let trace = String::from_utf8(output.stdout).map_err(|e| e.to_string())?;
            if site == 0 {
                let expected = format!(
                    "{{\"allocations\": {}, \"attempts\": {}, \"exit\": 37, \"frees\": {}, \"live\": 0}}\n",
                    c.allocations, c.allocations, c.allocations
                );
                if trace != expected {
                    return Err(format!("{} normal resource mismatch: {trace}", c.name));
                }
            } else if observer_number(&trace, "attempts")? != site
                || observer_number(&trace, "allocations")? != site - 1
                || !trace.contains(if c.oom[site - 1] == "sigill" {
                    "\"signal\": 4"
                } else {
                    "\"exit\": 101"
                })
            {
                return Err(format!(
                    "{} ENOMEM site {site} did not reach its declared fatal result: {trace}",
                    c.name
                ));
            }
            fs::write(directory.join(format!("{}.site{site}.json", c.name)), trace)
                .map_err(|e| e.to_string())?;
        }
        println!(
            "{} accept; native resources and callback counts matched",
            c.name
        );
    }
    println!("{} typed heap snapshots matched", cases.len());
    Ok(())
}
pub(super) fn self_test(file: &Path, lean: &Path, directory: &Path) -> Result<()> {
    compare(file, lean, directory)?;
    let cases = parse_heap(&fs::read_to_string(file).map_err(|e| e.to_string())?)?;
    let sample = include_str!("../../../../verification/lean/fixtures/typed-heap-probe.txt");
    // Exercise valid-but-wrong expectations through the real comparison path.
    for (name, text) in [
        (
            "wrong-accepted-result",
            sample.replace("case probe accept", "case probe reject"),
        ),
        (
            "missing-count-observation",
            sample.replace("native 1 1 0 1", "native 1 0 0 0"),
        ),
        (
            "wrong-oom-result",
            sample.replace("oom sigill", "oom exit101"),
        ),
    ] {
        let input = directory.join(format!("{name}.txt"));
        fs::write(&input, text).map_err(|e| e.to_string())?;
        if compare(&input, lean, &directory.join(format!("{name}-output"))).is_ok() {
            return Err(format!("accepted {name} negative control"));
        }
    }
    // Equal layouts do not authorize another nominal schema's clone callback.
    let c = cases
        .iter()
        .find(|c| c.name == "same_layout_distinct_schema")
        .ok_or("missing nominal callback negative control case")?;
    let (mut m, f) = build(c)?;
    let clones: Vec<_> = m.functions[f.0]
        .blocks
        .iter()
        .flat_map(|b| &b.instructions)
        .filter_map(|i| {
            if let Operation::RcRead { clone, .. } = i.operation {
                Some(clone)
            } else {
                None
            }
        })
        .collect();
    if clones.len() != 2 || clones[0] == clones[1] {
        return Err("nominal callback control lacks two identities".into());
    }
    let instruction = m.functions[f.0]
        .blocks
        .iter_mut()
        .flat_map(|b| &mut b.instructions)
        .find(|i| matches!(i.operation, Operation::RcRead { .. }))
        .ok_or("missing read control")?;
    let Operation::RcRead { value, .. } = instruction.operation else {
        unreachable!()
    };
    instruction.operation = Operation::RcRead {
        value,
        clone: clones[1],
    };
    if verify(&m).is_ok() {
        return Err("wrong nominal clone callback accepted by real verifier".into());
    }
    correspondence_controls(
        file,
        lean,
        directory,
        sample,
        |s| parse_heap(s).is_ok(),
        |s| rows(&cases, s).is_ok(),
        compare,
    )
}
