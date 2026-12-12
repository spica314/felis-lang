//! Concrete immutable Copy-handle contracts, separate from linear resources.
use super::*;
use std::collections::BTreeSet;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LeakBoxIntrinsic {
    New,
    Read,
}
impl LeakBoxIntrinsic {
    pub fn name(self) -> &'static str {
        match self {
            Self::New => "new",
            Self::Read => "read",
        }
    }
    pub fn effects(self) -> Effects {
        match self {
            Self::New => Effects {
                writes_memory: true,
                allocates: true,
                may_trap: true,
                ..Effects::default()
            },
            Self::Read => Effects {
                reads_memory: true,
                may_trap: true,
                ..Effects::default()
            },
        }
    }
}
/// References cannot outlive a LeakBox payload. Handles break value-layout cycles,
/// but their payloads still must not hide a reference or linear resource.
pub(crate) fn copy_payload(m: &Module, ty: TypeId) -> bool {
    fn check(m: &Module, ty: TypeId, seen: &mut BTreeSet<TypeId>) -> bool {
        if !seen.insert(ty) {
            return true;
        }
        match m.types.get(ty.0) {
            Some(Type::Tuple(fields) | Type::Struct { fields, .. }) => {
                fields.iter().all(|t| check(m, *t, seen))
            }
            Some(Type::Adt { variants, .. }) => {
                m.ownership(ty) == Ownership::Copy
                    && variants
                        .iter()
                        .all(|v| v.fields.iter().all(|t| check(m, *t, seen)))
            }
            Some(Type::LeakBox { payload }) => check(m, *payload, seen),
            Some(
                Type::FileDescriptor
                | Type::RcAlternative { .. }
                | Type::OwnedAdt { .. }
                | Type::ProcessAlias { .. }
                | Type::ProcessShape { .. }
                | Type::PayloadView { .. }
                | Type::Ref { .. }
                | Type::Resource { .. },
            )
            | None => false,
            Some(_) => true,
        }
    }
    check(m, ty, &mut BTreeSet::new())
}
impl Module {
    pub fn leak_box_intrinsic(
        &mut self,
        op: LeakBoxIntrinsic,
        handle: TypeId,
    ) -> Option<IntrinsicId> {
        let Type::LeakBox { payload } = *self.types.get(handle.0)? else {
            return None;
        };
        if !copy_payload(self, payload) {
            return None;
        }
        let (parameters, result) = match op {
            LeakBoxIntrinsic::New => (vec![payload], handle),
            LeakBoxIntrinsic::Read => (vec![handle], payload),
        };
        let name = format!("{}.t{}", op.name(), handle.0);
        if let Some(i) = self
            .intrinsics
            .iter()
            .position(|i| i.namespace == Namespace::LeakBox && i.name == name)
        {
            return Some(IntrinsicId(i));
        }
        Some(self.intrinsic(Intrinsic {
            namespace: Namespace::LeakBox,
            name,
            signature: Signature { parameters, result },
            targets: vec![Target::Cpu],
            effects: op.effects(),
            constraints: vec![],
        }))
    }
}
pub fn decode(i: &Intrinsic) -> Option<(LeakBoxIntrinsic, TypeId)> {
    if i.namespace != Namespace::LeakBox {
        return None;
    }
    let (op, id) = i.name.split_once(".t")?;
    let op = match op {
        "new" => LeakBoxIntrinsic::New,
        "read" => LeakBoxIntrinsic::Read,
        _ => return None,
    };
    Some((op, TypeId(id.parse().ok()?)))
}
#[allow(
    clippy::result_large_err,
    reason = "Keep structured public Diagnostic errors consistent with the verifier API."
)]
pub(crate) fn verify_contract(m: &Module, i: &Intrinsic) -> std::result::Result<(), Diagnostic> {
    if i.namespace != Namespace::LeakBox {
        return Ok(());
    }
    let invalid = || Diagnostic {
        kind: ErrorKind::Intrinsic,
        function: None,
        block: None,
        instruction: None,
        origin: None,
        message: "invalid LeakBox intrinsic contract".into(),
    };
    let (op, handle) = decode(i).ok_or_else(invalid)?;
    let mut expected = Module {
        types: m.types.clone(),
        ..Module::default()
    };
    let id = expected
        .leak_box_intrinsic(op, handle)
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
