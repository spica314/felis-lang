//! Explicit linear Rc handles, distinct from the legacy Rc namespace contracts.
use super::*;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RcIntrinsic {
    New,
    Share,
    Read,
    Release,
}
impl RcIntrinsic {
    fn name(self) -> &'static str {
        match self {
            Self::New => "new",
            Self::Share => "share",
            Self::Read => "read",
            Self::Release => "release",
        }
    }
    pub fn effects(self) -> Effects {
        Effects {
            reads_memory: self != Self::New,
            writes_memory: self != Self::Read,
            allocates: self == Self::New,
            frees: self == Self::Release,
            may_trap: true,
            ..Effects::default()
        }
    }
}
impl Module {
    /// Explicit Rc operations for reference-free Copy payloads. Linear payloads
    /// need recursive destruction and type-specific reads, which are not provided.
    pub fn owned_rc_intrinsic(&mut self, op: RcIntrinsic, handle: TypeId) -> Option<IntrinsicId> {
        let Type::Resource {
            kind: ResourceKind::Rc { name },
            arguments,
        } = self.types.get(handle.0)?
        else {
            return None;
        };
        if name.is_empty() || arguments.len() != 1 {
            return None;
        }
        let payload = arguments[0];
        if !super::intrinsics::copy_payload(self, payload) {
            return None;
        }
        let unit = self.intern_type(Type::Unit);
        let (parameters, result) = match op {
            RcIntrinsic::New => (vec![payload], handle),
            RcIntrinsic::Share => (
                vec![handle],
                self.intern_type(Type::Tuple(vec![handle, handle])),
            ),
            RcIntrinsic::Read => (
                vec![handle],
                self.intern_type(Type::Tuple(vec![handle, payload])),
            ),
            RcIntrinsic::Release => (vec![handle], unit),
        };
        let name = format!("owned.{}.t{}", op.name(), handle.0);
        if let Some(i) = self
            .intrinsics
            .iter()
            .position(|i| i.namespace == Namespace::Rc && i.name == name)
        {
            return Some(IntrinsicId(i));
        }
        Some(self.intrinsic(Intrinsic {
            namespace: Namespace::Rc,
            name,
            signature: Signature { parameters, result },
            targets: vec![Target::Cpu],
            effects: op.effects(),
            constraints: vec![],
        }))
    }
}
pub fn decode(i: &Intrinsic) -> Option<(RcIntrinsic, TypeId)> {
    if i.namespace != Namespace::Rc {
        return None;
    }
    let (op, handle) = i.name.strip_prefix("owned.")?.split_once(".t")?;
    let op = match op {
        "new" => RcIntrinsic::New,
        "share" => RcIntrinsic::Share,
        "read" => RcIntrinsic::Read,
        "release" => RcIntrinsic::Release,
        _ => return None,
    };
    Some((op, TypeId(handle.parse().ok()?)))
}
#[allow(
    clippy::result_large_err,
    reason = "Keep structured public Diagnostic errors consistent with the verifier API."
)]
pub(crate) fn verify_contract(m: &Module, i: &Intrinsic) -> std::result::Result<(), Diagnostic> {
    if i.namespace != Namespace::Rc || !i.name.starts_with("owned.") {
        return Ok(());
    }
    let invalid = || Diagnostic {
        kind: ErrorKind::Intrinsic,
        function: None,
        block: None,
        instruction: None,
        origin: None,
        message: "invalid owned Rc intrinsic contract".into(),
    };
    let (op, handle) = decode(i).ok_or_else(invalid)?;
    let mut expected = Module {
        types: m.types.clone(),
        ..Module::default()
    };
    let id = expected
        .owned_rc_intrinsic(op, handle)
        .ok_or_else(invalid)?;
    let e = &expected.intrinsics[id.0];
    if i.name != e.name
        || i.signature != e.signature
        || i.effects != e.effects
        || i.targets != e.targets
        || i.constraints != e.constraints
    {
        return Err(invalid());
    }
    Ok(())
}
