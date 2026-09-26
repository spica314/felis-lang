//! Linear verification is an additional boundary, never implied by SSA validity.
use super::*;
use std::collections::{BTreeMap, BTreeSet};
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Ownership {
    Copy,
    Linear,
}
impl Module {
    pub fn ownership(&self, t: TypeId) -> Ownership {
        fn linear(m: &Module, t: TypeId, seen: &mut BTreeSet<TypeId>) -> bool {
            if !seen.insert(t) {
                return true;
            }
            let result = match m.types.get(t.0) {
                Some(Type::Resource { .. }) => true,
                Some(Type::Tuple(ts) | Type::Struct { fields: ts, .. }) => {
                    ts.iter().any(|t| linear(m, *t, seen))
                }
                Some(_) => false,
                None => true,
            };
            seen.remove(&t);
            result
        }
        if linear(self, t, &mut BTreeSet::new()) {
            Ownership::Linear
        } else {
            Ownership::Copy
        }
    }
    /// Every linear parameter is consumed; linear result ownership is transferred.
    pub fn intrinsic_ownership(&self, id: IntrinsicId) -> Option<(Vec<Ownership>, Ownership)> {
        let i = self.intrinsics.get(id.0)?;
        Some((
            i.signature
                .parameters
                .iter()
                .map(|t| self.ownership(*t))
                .collect(),
            self.ownership(i.signature.result),
        ))
    }
}
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ArrayIntrinsic {
    New,
    Get,
    Set,
    Len,
    Clone,
    Free,
    Resize,
}
impl ArrayIntrinsic {
    fn name(self) -> &'static str {
        match self {
            Self::New => "new",
            Self::Get => "get",
            Self::Set => "set",
            Self::Len => "len",
            Self::Clone => "clone",
            Self::Free => "free",
            Self::Resize => "resize",
        }
    }
    pub fn effects(self) -> Effects {
        Effects {
            reads_memory: matches!(self, Self::Get | Self::Len | Self::Clone | Self::Resize),
            writes_memory: matches!(self, Self::New | Self::Set | Self::Clone | Self::Resize),
            allocates: matches!(self, Self::New | Self::Clone | Self::Resize),
            frees: matches!(self, Self::Free | Self::Resize),
            may_trap: !matches!(self, Self::Len),
            ..Effects::default()
        }
    }
}
impl Module {
    pub fn owned_array_intrinsic(
        &mut self,
        op: ArrayIntrinsic,
        array: TypeId,
        index: TypeId,
    ) -> Option<IntrinsicId> {
        let Type::Resource { kind, arguments } = self.types.get(array.0)?.clone() else {
            return None;
        };
        if !matches!(kind, ResourceKind::Array { .. } | ResourceKind::ArrayVl)
            || arguments.len() != 1
        {
            return None;
        }
        let element = arguments[0];
        if !matches!(
            self.types.get(element.0)?,
            Type::I32 | Type::I64 | Type::U8 | Type::F32
        ) {
            return None;
        }
        if !matches!(self.types.get(index.0)?, Type::I32 | Type::I64) {
            return None;
        }
        if op == ArrayIntrinsic::Resize && kind != ResourceKind::ArrayVl {
            return None;
        }
        let int = self.intern_type(Type::I32);
        let unit = self.intern_type(Type::Unit);
        let (parameters, result) = match op {
            ArrayIntrinsic::New => (vec![int], array),
            ArrayIntrinsic::Get => (
                vec![array, index],
                self.intern_type(Type::Tuple(vec![array, element])),
            ),
            ArrayIntrinsic::Set => (vec![array, index, element], array),
            ArrayIntrinsic::Len => (vec![array], self.intern_type(Type::Tuple(vec![array, int]))),
            ArrayIntrinsic::Clone => (
                vec![array],
                self.intern_type(Type::Tuple(vec![array, array])),
            ),
            ArrayIntrinsic::Free => (vec![array], unit),
            ArrayIntrinsic::Resize => (vec![array, int], array),
        };
        let name = format!("owned.{}.t{}.i{}", op.name(), array.0, index.0);
        if let Some(i) = self
            .intrinsics
            .iter()
            .position(|i| i.namespace == Namespace::Array && i.name == name)
        {
            return Some(IntrinsicId(i));
        }
        Some(self.intrinsic(Intrinsic {
            namespace: Namespace::Array,
            name,
            signature: Signature { parameters, result },
            targets: vec![Target::Cpu],
            effects: op.effects(),
            constraints: vec![],
        }))
    }
}
#[derive(Debug)]
pub struct OwnedVerifiedModule<'a> {
    verified: VerifiedModule<'a>,
}
impl<'a> OwnedVerifiedModule<'a> {
    pub fn module(&self) -> &'a Module {
        self.verified.module()
    }
    pub fn dump(&self) -> String {
        self.verified.dump()
    }
}
fn error(message: impl Into<String>) -> Diagnostic {
    Diagnostic {
        kind: ErrorKind::Ownership,
        function: None,
        block: None,
        instruction: None,
        origin: None,
        message: message.into(),
    }
}
fn intrinsic_contract(m: &Module, i: &Intrinsic) -> Result<(), Diagnostic> {
    if i.namespace != Namespace::Array || !i.name.starts_with("owned.") {
        return Ok(());
    }
    let parts = i.name.split('.').collect::<Vec<_>>();
    let ["owned", op, array, index] = parts.as_slice() else {
        return Err(error("malformed owned intrinsic ID"));
    };
    let op = match *op {
        "new" => ArrayIntrinsic::New,
        "get" => ArrayIntrinsic::Get,
        "set" => ArrayIntrinsic::Set,
        "len" => ArrayIntrinsic::Len,
        "clone" => ArrayIntrinsic::Clone,
        "free" => ArrayIntrinsic::Free,
        "resize" => ArrayIntrinsic::Resize,
        _ => return Err(error("unknown owned intrinsic")),
    };
    let parse = |s: &str, p: char| {
        s.strip_prefix(p)
            .and_then(|s| s.parse::<usize>().ok())
            .map(TypeId)
            .ok_or_else(|| error("invalid owned intrinsic type ID"))
    };
    let mut expected = m.clone();
    expected.intrinsics.clear();
    let id = expected
        .owned_array_intrinsic(op, parse(array, 't')?, parse(index, 'i')?)
        .ok_or_else(|| error("invalid owned array contract"))?;
    let e = &expected.intrinsics[id.0];
    if i.signature != e.signature
        || i.effects != e.effects
        || i.targets != e.targets
        || i.constraints != e.constraints
    {
        return Err(error("owned intrinsic signature/effects mismatch"));
    }
    Ok(())
}
pub fn verify_owned(m: &Module) -> Result<OwnedVerifiedModule<'_>, Diagnostic> {
    let verified = verify(m)?;
    for t in &m.types {
        if let Type::Ref { pointee, .. } = t
            && m.ownership(*pointee) == Ownership::Linear
        {
            return Err(error("reference to an owned resource"));
        }
    }
    for i in &m.intrinsics {
        intrinsic_contract(m, i)?;
    }
    for (fi, f) in m.functions.iter().enumerate() {
        let types = f
            .blocks
            .iter()
            .flat_map(|b| {
                b.parameters
                    .iter()
                    .chain(b.instructions.iter().map(|i| &i.result))
            })
            .map(|v| (v.id, v.ty))
            .collect::<BTreeMap<_, _>>();
        let linear = |v: ValueId| m.ownership(types[&v]) == Ownership::Linear;
        let consume = |v: ValueId, live: &mut BTreeSet<ValueId>| -> Result<(), Diagnostic> {
            if linear(v) && !live.remove(&v) {
                return Err(error(format!(
                    "owner {v:?} consumed twice or not transferred to this block"
                )));
            }
            Ok(())
        };
        for (bi, b) in f.blocks.iter().enumerate() {
            let check = || -> Result<(), Diagnostic> {
                let mut live = b
                    .parameters
                    .iter()
                    .filter(|v| linear(v.id))
                    .map(|v| v.id)
                    .collect::<BTreeSet<_>>();
                let mut cursor = 0;
                while cursor < b.instructions.len() {
                    let ins = &b.instructions[cursor];
                    if let Operation::Project { aggregate, .. } = ins.operation
                        && linear(aggregate)
                    {
                        let fields = match &m.types[types[&aggregate].0] {
                            Type::Tuple(ts) | Type::Struct { fields: ts, .. } => ts,
                            _ => unreachable!("verified project"),
                        };
                        consume(aggregate, &mut live)?;
                        // A full, consecutive projection group is one atomic decomposition.
                        for (field, _) in fields.iter().enumerate() {
                            let i = b
                                .instructions
                                .get(cursor + field)
                                .ok_or_else(|| error("incomplete owned aggregate decomposition"))?;
                            if !matches!(i.operation,Operation::Project{aggregate:a,field:f} if a==aggregate && f==field)
                            {
                                return Err(error(
                                    "owned aggregate must be fully decomposed in field order",
                                ));
                            }
                            if linear(i.result.id) {
                                live.insert(i.result.id);
                            }
                        }
                        cursor += fields.len();
                        continue;
                    }
                    if matches!(
                        ins.operation,
                        Operation::LocalAllocInit { .. }
                            | Operation::Load(_)
                            | Operation::Store { .. }
                    ) && ins.operation.operands().iter().any(|v| linear(*v))
                    {
                        return Err(error("owned resource cannot enter reference storage"));
                    }
                    if let Operation::Intrinsic { intrinsic, .. } = ins.operation {
                        let d = &m.intrinsics[intrinsic.0];
                        if (d
                            .signature
                            .parameters
                            .iter()
                            .any(|t| m.ownership(*t) == Ownership::Linear)
                            || m.ownership(d.signature.result) == Ownership::Linear)
                            && !(d.namespace == Namespace::Array && d.name.starts_with("owned."))
                        {
                            return Err(error(
                                "legacy intrinsic cannot accept or produce an owner",
                            ));
                        }
                    }
                    for v in ins.operation.operands() {
                        consume(v, &mut live)?
                    }
                    if linear(ins.result.id) {
                        live.insert(ins.result.id);
                    }
                    cursor += 1;
                }
                let term = b.terminator.as_ref().unwrap();
                match term {
                    Terminator::NonReturning { arguments, .. } => {
                        for v in arguments {
                            consume(*v, &mut live)?
                        }
                    }
                    Terminator::Return { value, .. } => {
                        consume(*value, &mut live)?;
                        if !live.is_empty() {
                            return Err(error("unconsumed owners at return"));
                        }
                    }
                    _ => {
                        for e in term.edges() {
                            let mut edge = live.clone();
                            for v in &e.arguments {
                                consume(*v, &mut edge)?
                            }
                            if !edge.is_empty() {
                                return Err(error("unconsumed owners on CFG edge"));
                            }
                        }
                    }
                }
                Ok(())
            };
            check().map_err(|mut e| {
                e.function = Some(FunctionId(fi));
                e.block = Some(BlockId {
                    function: FunctionId(fi),
                    index: bi,
                });
                e.origin = Some(b.origin.clone());
                e
            })?;
        }
    }
    Ok(OwnedVerifiedModule { verified })
}
