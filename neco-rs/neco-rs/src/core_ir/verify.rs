use super::*;
use std::collections::{BTreeMap, BTreeSet, VecDeque};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ErrorKind {
    Id,
    Type,
    Definition,
    Dominance,
    ControlFlow,
    Signature,
    Target,
    Intrinsic,
    Region,
    Builder,
    Ownership,
}
/// Internal compiler diagnostic, deliberately distinct from source type errors.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
    pub kind: ErrorKind,
    pub function: Option<FunctionId>,
    pub block: Option<BlockId>,
    pub instruction: Option<usize>,
    pub origin: Option<Origin>,
    pub message: String,
}
impl Diagnostic {
    fn new(kind: ErrorKind, message: impl Into<String>) -> Self {
        Self {
            kind,
            function: None,
            block: None,
            instruction: None,
            origin: None,
            message: message.into(),
        }
    }
    pub(super) fn builder(function: FunctionId, block: Option<BlockId>, message: &str) -> Self {
        Self {
            function: Some(function),
            block,
            ..Self::new(ErrorKind::Builder, message)
        }
    }
}
impl std::fmt::Display for Diagnostic {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "invalid core IR ({:?}, {:?}, {:?}, {:?}): {}",
            self.kind, self.function, self.block, self.instruction, self.message
        )
    }
}
impl std::error::Error for Diagnostic {}
type Result<T> = std::result::Result<T, Diagnostic>;
fn require(ok: bool, kind: ErrorKind, message: &str) -> Result<()> {
    if ok {
        Ok(())
    } else {
        Err(Diagnostic::new(kind, message))
    }
}
/// Immutable borrow prevents mutation while the verification token is in use.
///
/// ```compile_fail
/// use neco_rs::core_ir::{Module, VerifiedModule};
/// let module = Module::default();
/// let forged = VerifiedModule { module: &module };
/// ```
/// ```compile_fail
/// use neco_rs::core_ir::{Module, Type, verify};
/// let mut module = Module::default();
/// let verified = verify(&module).unwrap();
/// module.types.push(Type::I32);
/// println!("{}", verified.dump());
/// ```
#[derive(Debug)]
pub struct VerifiedModule<'a> {
    module: &'a Module,
}
impl<'a> VerifiedModule<'a> {
    pub fn module(&self) -> &'a Module {
        self.module
    }
}
pub fn verify(module: &Module) -> Result<VerifiedModule<'_>> {
    verify_types(module)?;
    for (i, intrinsic) in module.intrinsics.iter().enumerate() {
        require(
            !module.intrinsics[..i].iter().any(|other| {
                other.namespace == intrinsic.namespace && other.name == intrinsic.name
            }),
            ErrorKind::Intrinsic,
            "duplicate intrinsic name in namespace",
        )?;
        verify_intrinsic(module, intrinsic)?;
    }
    for (i, function) in module.functions.iter().enumerate() {
        let id = FunctionId(i);
        verify_function(module, id, function).map_err(|mut e| {
            e.function = Some(id);
            if e.origin.is_none() {
                e.origin = Some(function.origin.clone());
            }
            e
        })?;
    }
    Ok(VerifiedModule { module })
}
fn ty(m: &Module, id: TypeId) -> Result<&Type> {
    m.types
        .get(id.0)
        .ok_or_else(|| Diagnostic::new(ErrorKind::Id, format!("unknown type {id:?}")))
}
fn signature(m: &Module, s: &Signature) -> Result<()> {
    for t in s.parameters.iter().chain(std::iter::once(&s.result)) {
        ty(m, *t)?;
    }
    Ok(())
}
fn verify_types(m: &Module) -> Result<()> {
    let mut names = BTreeSet::new();
    for (i, t) in m.types.iter().enumerate() {
        require(
            !m.types[..i].contains(t),
            ErrorKind::Type,
            "duplicate structural type; use intern_type",
        )?;
        match t {
            Type::Tuple(fields) | Type::Struct { fields, .. } => {
                for field in fields {
                    ty(m, *field)?;
                }
                if let Type::Struct { name, .. } = t {
                    require(
                        !name.is_empty() && names.insert(name),
                        ErrorKind::Type,
                        "duplicate or empty nominal struct name",
                    )?;
                }
            }
            Type::Ref { pointee, .. } => {
                ty(m, *pointee)?;
            }
            Type::Resource { kind, arguments } => {
                for a in arguments {
                    ty(m, *a)?;
                }
                let valid = match kind {
                    ResourceKind::Array { .. }
                    | ResourceKind::ArrayVl
                    | ResourceKind::ArrayVlPtx => arguments.len() == 1,
                    ResourceKind::Adt { name } | ResourceKind::Rc { name } => !name.is_empty(),
                    _ => arguments.is_empty(),
                };
                require(valid, ErrorKind::Type, "resource type arguments/name")?;
            }
            _ => {}
        }
    }
    // Inline aggregate recursion has no finite value representation. References and
    // resource handles break the cycle; no recursive descent through those here.
    fn visit(m: &Module, i: usize, states: &mut [u8]) -> Result<()> {
        require(
            states[i] != 1,
            ErrorKind::Type,
            "recursive inline aggregate",
        )?;
        if states[i] == 2 {
            return Ok(());
        }
        states[i] = 1;
        if let Type::Tuple(fields) | Type::Struct { fields, .. } = &m.types[i] {
            for f in fields {
                visit(m, f.0, states)?;
            }
        }
        states[i] = 2;
        Ok(())
    }
    let mut states = vec![0; m.types.len()];
    for i in 0..m.types.len() {
        visit(m, i, &mut states)?;
    }
    Ok(())
}
fn type_target(m: &Module, id: TypeId, target: Target, seen: &mut BTreeSet<TypeId>) -> Result<()> {
    if !seen.insert(id) {
        return Ok(());
    }
    match ty(m, id)? {
        Type::Ref { pointee, space, .. } => {
            require(
                space.target() == target,
                ErrorKind::Target,
                "reference address space is incompatible with target",
            )?;
            type_target(m, *pointee, target, seen)?;
        }
        Type::Tuple(fields) | Type::Struct { fields, .. } => {
            for f in fields {
                type_target(m, *f, target, seen)?;
            }
        }
        Type::Resource { kind, arguments } => {
            require(
                target == Target::Cpu || matches!(kind, ResourceKind::ArrayVlPtx),
                ErrorKind::Target,
                "host resource in PTX",
            )?;
            for a in arguments {
                type_target(m, *a, target, seen)?;
            }
        }
        _ => {}
    }
    Ok(())
}
fn verify_intrinsic(m: &Module, d: &Intrinsic) -> Result<()> {
    signature(m, &d.signature)?;
    require(
        !d.name.is_empty() && !d.targets.is_empty(),
        ErrorKind::Intrinsic,
        "empty intrinsic declaration",
    )?;
    for target in &d.targets {
        require(
            match d.namespace {
                Namespace::Ptx => *target == Target::Ptx,
                Namespace::LinuxIo | Namespace::PathBuf | Namespace::Rc | Namespace::Cuda => {
                    *target == Target::Cpu
                }
                Namespace::Array => true,
            },
            ErrorKind::Target,
            "intrinsic namespace/target mismatch",
        )?;
        for t in d
            .signature
            .parameters
            .iter()
            .chain(std::iter::once(&d.signature.result))
        {
            type_target(m, *t, *target, &mut BTreeSet::new())?;
        }
    }
    for c in &d.constraints {
        match c {
            Constraint::Reference {
                parameter,
                access,
                space,
            } => {
                let t = d.signature.parameters.get(*parameter).ok_or_else(|| {
                    Diagnostic::new(ErrorKind::Intrinsic, "constraint parameter index")
                })?;
                require(
                    matches!(ty(m, *t)?, Type::Ref { access: a, space: s, .. } if a == access && s == space),
                    ErrorKind::Intrinsic,
                    "reference constraint mismatch",
                )?;
            }
            Constraint::ArrayElement { array, element } => {
                ty(m, *element)?;
                let t = d.signature.parameters.get(*array).ok_or_else(|| {
                    Diagnostic::new(ErrorKind::Intrinsic, "array constraint parameter index")
                })?;
                require(
                    matches!(ty(m, *t)?, Type::Resource { kind: ResourceKind::Array { .. } | ResourceKind::ArrayVl | ResourceKind::ArrayVlPtx, arguments } if arguments.as_slice() == [*element]),
                    ErrorKind::Intrinsic,
                    "array element constraint mismatch",
                )?;
            }
        }
    }
    Ok(())
}
#[derive(Clone, Copy)]
struct Definition {
    ty: TypeId,
    block: usize,
    position: Option<usize>,
}
type Definitions = BTreeMap<ValueId, Definition>;
fn block_index(f: &Function, id: FunctionId, b: BlockId) -> Result<usize> {
    require(
        b.function == id && b.index < f.blocks.len(),
        ErrorKind::Id,
        "unknown or foreign block",
    )?;
    Ok(b.index)
}
fn region_index(f: &Function, id: FunctionId, r: RegionId) -> Result<usize> {
    require(
        r.function == id && r.index < f.regions.len(),
        ErrorKind::Region,
        "unknown or foreign region",
    )?;
    Ok(r.index)
}
fn context(
    mut e: Diagnostic,
    id: FunctionId,
    b: usize,
    i: Option<usize>,
    origin: &Origin,
) -> Diagnostic {
    e.block = Some(BlockId {
        function: id,
        index: b,
    });
    e.instruction = i;
    e.origin = Some(origin.clone());
    e
}
fn verify_function(m: &Module, id: FunctionId, f: &Function) -> Result<()> {
    signature(m, &f.signature)?;
    for t in f
        .signature
        .parameters
        .iter()
        .chain(std::iter::once(&f.signature.result))
    {
        type_target(m, *t, f.target, &mut BTreeSet::new())?;
    }
    let entry = block_index(f, id, f.entry)?;
    require(
        f.blocks[entry]
            .parameters
            .iter()
            .map(|v| v.ty)
            .collect::<Vec<_>>()
            == f.signature.parameters,
        ErrorKind::Signature,
        "entry parameters differ from signature",
    )?;
    for r in &f.regions {
        ty(m, r.ty)?;
        require(
            f.target == Target::Cpu,
            ErrorKind::Target,
            "local regions are CPU-only",
        )?;
    }
    let mut defs = Definitions::new();
    let mut predecessors = vec![vec![]; f.blocks.len()];
    for (b, block) in f.blocks.iter().enumerate() {
        let result = (|| {
            for (v, position) in block.parameters.iter().map(|v| (v, None)).chain(
                block
                    .instructions
                    .iter()
                    .enumerate()
                    .map(|(i, ins)| (&ins.result, Some(i))),
            ) {
                let result = (|| {
                    type_target(m, v.ty, f.target, &mut BTreeSet::new())?;
                    require(
                        v.id.function == id,
                        ErrorKind::Id,
                        "foreign value definition",
                    )?;
                    require(
                        defs.insert(
                            v.id,
                            Definition {
                                ty: v.ty,
                                block: b,
                                position,
                            },
                        )
                        .is_none(),
                        ErrorKind::Definition,
                        "duplicate value definition",
                    )
                })();
                result.map_err(|e| {
                    context(
                        e,
                        id,
                        b,
                        position,
                        position.map_or(&block.origin, |i| &block.instructions[i].origin),
                    )
                })?;
            }
            let term = block
                .terminator
                .as_ref()
                .ok_or_else(|| Diagnostic::new(ErrorKind::ControlFlow, "missing terminator"))?;
            for edge in term.edges() {
                let dest = block_index(f, id, edge.block)?;
                require(dest != entry, ErrorKind::ControlFlow, "branch to entry")?;
                predecessors[dest].push(b);
            }
            Ok(())
        })();
        result.map_err(|e: Diagnostic| {
            if e.block.is_some() {
                e
            } else {
                context(e, id, b, None, &block.origin)
            }
        })?;
    }
    let mut reachable = BTreeSet::new();
    let mut pending = vec![entry];
    while let Some(b) = pending.pop() {
        if reachable.insert(b) {
            for edge in f.blocks[b].terminator.as_ref().unwrap().edges() {
                pending.push(edge.block.index);
            }
        }
    }
    if let Some(b) = (0..f.blocks.len()).find(|b| !reachable.contains(b)) {
        return Err(context(
            Diagnostic::new(ErrorKind::ControlFlow, "unreachable block"),
            id,
            b,
            None,
            &f.blocks[b].origin,
        ));
    }
    let mut dom = vec![reachable.clone(); f.blocks.len()];
    dom[entry] = BTreeSet::from([entry]);
    loop {
        let mut changed = false;
        for b in 0..f.blocks.len() {
            if b == entry {
                continue;
            }
            let mut set = reachable.clone();
            for p in &predecessors[b] {
                set = set.intersection(&dom[*p]).copied().collect();
            }
            set.insert(b);
            if set != dom[b] {
                dom[b] = set;
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
    for (b, block) in f.blocks.iter().enumerate() {
        let use_value = |v: ValueId, position: usize| -> Result<()> {
            let def = defs
                .get(&v)
                .ok_or_else(|| Diagnostic::new(ErrorKind::Id, "undefined or foreign value"))?;
            require(
                dom[b].contains(&def.block)
                    && (def.block != b || def.position.is_none_or(|p| p < position)),
                ErrorKind::Dominance,
                "value does not dominate use / use before definition",
            )
        };
        for (i, ins) in block.instructions.iter().enumerate() {
            (|| {
                for v in ins.operation.operands() {
                    use_value(v, i)?;
                }
                verify_operation(m, id, f, &defs, ins)
            })()
            .map_err(|e| context(e, id, b, Some(i), &ins.origin))?;
        }
        let term = block.terminator.as_ref().unwrap();
        (|| {
            for v in term.operands() {
                use_value(v, block.instructions.len())?;
            }
            for edge in term.edges() {
                check_arguments(
                    &defs,
                    &edge.arguments,
                    &f.blocks[edge.block.index]
                        .parameters
                        .iter()
                        .map(|v| v.ty)
                        .collect::<Vec<_>>(),
                )?;
            }
            match term {
                Terminator::CondBr { condition, .. } => require(
                    ty(m, defs[condition].ty)? == &Type::Bool,
                    ErrorKind::Type,
                    "branch condition is not bool",
                ),
                Terminator::Return { value, .. } => require(
                    defs[value].ty == f.signature.result,
                    ErrorKind::Signature,
                    "return type mismatch",
                ),
                Terminator::NonReturning {
                    intrinsic,
                    arguments,
                    ..
                } => {
                    check_intrinsic_call(m, f, &defs, *intrinsic, arguments, true)?;
                    Ok(())
                }
                _ => Ok(()),
            }
        })()
        .map_err(|e| context(e, id, b, None, &block.origin))?;
    }
    verify_regions(id, f)
}
fn check_arguments(defs: &Definitions, args: &[ValueId], types: &[TypeId]) -> Result<()> {
    require(
        args.len() == types.len()
            && args
                .iter()
                .zip(types)
                .all(|(v, t)| defs.get(v).is_some_and(|d| d.ty == *t)),
        ErrorKind::Signature,
        "argument count/type mismatch",
    )
}
fn check_intrinsic_call<'a>(
    m: &'a Module,
    f: &Function,
    defs: &Definitions,
    id: IntrinsicId,
    args: &[ValueId],
    non_returning: bool,
) -> Result<&'a Intrinsic> {
    let d = m
        .intrinsics
        .get(id.0)
        .ok_or_else(|| Diagnostic::new(ErrorKind::Intrinsic, "unregistered intrinsic"))?;
    require(
        d.targets.contains(&f.target),
        ErrorKind::Target,
        "intrinsic unavailable on target",
    )?;
    require(
        d.effects.non_returning == non_returning,
        ErrorKind::Intrinsic,
        "non-returning intrinsic must be a terminator",
    )?;
    check_arguments(defs, args, &d.signature.parameters)?;
    Ok(d)
}
fn verify_operation(
    m: &Module,
    id: FunctionId,
    f: &Function,
    defs: &Definitions,
    ins: &Instruction,
) -> Result<()> {
    let result = ins.result.ty;
    let result_ty = ty(m, result)?;
    let vt = |v: &ValueId| defs[v].ty;
    let same = |t| {
        require(
            result == t,
            ErrorKind::Type,
            "instruction result type mismatch",
        )
    };
    match &ins.operation {
        Operation::Constant(c) => {
            let c = m
                .constants
                .get(c.0)
                .ok_or_else(|| Diagnostic::new(ErrorKind::Id, "unknown constant"))?;
            require(
                result_ty == &c.ty(),
                ErrorKind::Type,
                "constant type mismatch",
            )
        }
        Operation::Binary { op, lhs, rhs } => {
            same(vt(lhs))?;
            require(
                vt(lhs) == vt(rhs) && op.allows(result_ty, f.target),
                ErrorKind::Type,
                "binary operation/type/target mismatch",
            )
        }
        Operation::Compare { lhs, rhs, .. } => require(
            result_ty == &Type::Bool
                && vt(lhs) == vt(rhs)
                && comparison_allowed(ty(m, vt(lhs))?, f.target),
            ErrorKind::Type,
            "comparison type/target mismatch",
        ),
        Operation::Sqrt(v) => require(
            result_ty == &Type::F32 && vt(v) == result,
            ErrorKind::Type,
            "sqrt requires f32",
        ),
        Operation::Convert(v) => require(
            conversion_allowed(ty(m, vt(v))?, result_ty, f.target),
            ErrorKind::Type,
            "unsupported conversion",
        ),
        Operation::Aggregate(args) => {
            let (Type::Tuple(fields) | Type::Struct { fields, .. }) = result_ty else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "aggregate requires tuple/struct",
                ));
            };
            check_arguments(defs, args, fields)
        }
        Operation::Project { aggregate, field } => {
            let (Type::Tuple(fields) | Type::Struct { fields, .. }) = ty(m, vt(aggregate))? else {
                return Err(Diagnostic::new(
                    ErrorKind::Type,
                    "projection requires tuple/struct",
                ));
            };
            let t = fields.get(*field).ok_or_else(|| {
                Diagnostic::new(ErrorKind::Type, "projection field out of bounds")
            })?;
            same(*t)
        }
        Operation::Call {
            function,
            arguments,
        } => {
            let callee = m
                .functions
                .get(function.0)
                .ok_or_else(|| Diagnostic::new(ErrorKind::Id, "unknown callee"))?;
            require(
                callee.target == f.target,
                ErrorKind::Target,
                "cross-target direct call",
            )?;
            check_arguments(defs, arguments, &callee.signature.parameters)?;
            same(callee.signature.result)
        }
        Operation::Intrinsic {
            intrinsic,
            arguments,
        } => same(
            check_intrinsic_call(m, f, defs, *intrinsic, arguments, false)?
                .signature
                .result,
        ),
        Operation::LocalAllocInit { region, initial } => {
            let r = region_index(f, id, *region)?;
            require(
                f.target == Target::Cpu
                    && vt(initial) == f.regions[r].ty
                    && matches!(result_ty, Type::Ref { pointee, space: AddressSpace::CpuLocal, .. } if *pointee == vt(initial)),
                ErrorKind::Region,
                "local allocation type/address space mismatch",
            )
        }
        Operation::Load(reference) => {
            let Type::Ref { pointee, .. } = ty(m, vt(reference))? else {
                return Err(Diagnostic::new(ErrorKind::Type, "load requires reference"));
            };
            same(*pointee)
        }
        Operation::Store { reference, value } => require(
            matches!(ty(m, vt(reference))?, Type::Ref { pointee, access: Access::ReadWrite, .. } if *pointee == vt(value))
                && result_ty == &Type::Unit,
            ErrorKind::Type,
            "store requires writable reference, matching value and unit result",
        ),
    }
}
fn verify_regions(id: FunctionId, f: &Function) -> Result<()> {
    let mut sites = BTreeMap::new();
    let mut references = BTreeMap::new();
    for (b, block) in f.blocks.iter().enumerate() {
        for (i, ins) in block.instructions.iter().enumerate() {
            if let Operation::LocalAllocInit { region, .. } = ins.operation {
                require(
                    sites.insert(region, (b, i)).is_none(),
                    ErrorKind::Region,
                    "multiple allocation sites for region",
                )
                .map_err(|e| context(e, id, b, Some(i), &ins.origin))?;
                references.insert(ins.result.id, region);
            }
        }
    }
    require(
        sites.len() == f.regions.len(),
        ErrorKind::Region,
        "region has no allocation site",
    )?;
    // Exact live sets must agree at joins. Ending the old dynamic instance on
    // a backedge permits executing the same allocation site in the next iteration.
    let mut incoming: Vec<Option<BTreeSet<RegionId>>> = vec![None; f.blocks.len()];
    incoming[f.entry.index] = Some(BTreeSet::new());
    let mut queue = VecDeque::from([f.entry.index]);
    while let Some(b) = queue.pop_front() {
        let block = &f.blocks[b];
        let mut live = incoming[b].clone().unwrap();
        let check_use = |operands: Vec<ValueId>, live: &BTreeSet<RegionId>| -> Result<()> {
            for v in operands {
                if let Some(r) = references.get(&v) {
                    require(
                        live.contains(r),
                        ErrorKind::Region,
                        "use after explicit region end",
                    )?;
                }
            }
            Ok(())
        };
        for (i, ins) in block.instructions.iter().enumerate() {
            (|| {
                check_use(ins.operation.operands(), &live)?;
                if let Operation::LocalAllocInit { region, .. } = ins.operation {
                    require(
                        live.insert(region),
                        ErrorKind::Region,
                        "region reallocated while still live",
                    )?;
                }
                Ok(())
            })()
            .map_err(|e| context(e, id, b, Some(i), &ins.origin))?;
        }
        let end = |regions: &[RegionId]| -> Result<BTreeSet<RegionId>> {
            let mut out = live.clone();
            for r in regions {
                region_index(f, id, *r)?;
                require(
                    out.remove(r),
                    ErrorKind::Region,
                    "ending inactive/duplicate region",
                )?;
            }
            Ok(out)
        };
        let term = block.terminator.as_ref().unwrap();
        (|| {
            check_use(term.operands(), &live)?;
            match term {
                Terminator::Return { end_regions, .. }
                | Terminator::NonReturning { end_regions, .. } => {
                    require(
                        end(end_regions)?.is_empty(),
                        ErrorKind::Region,
                        "live region at function exit",
                    )?;
                }
                _ => {
                    for edge in term.edges() {
                        let out = end(&edge.end_regions)?;
                        check_use(edge.arguments.clone(), &out)?;
                        let dest = edge.block.index;
                        if let Some(existing) = &incoming[dest] {
                            require(
                                existing == &out,
                                ErrorKind::Region,
                                "inconsistent live regions at join/backedge",
                            )?;
                        } else {
                            incoming[dest] = Some(out);
                            queue.push_back(dest);
                        }
                    }
                }
            }
            Ok(())
        })()
        .map_err(|e| context(e, id, b, None, &block.origin))?;
    }
    Ok(())
}
