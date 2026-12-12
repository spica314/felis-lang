//! Typed move-only CPU storage. Full/empty transfers trap on the wrong state;
//! the standard library constructs Option without inventing an empty value.
use super::*;
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SlotsIntrinsic {
    New,
    Len,
    Occupied,
    TakeFull,
    PutEmpty,
    FreeEmpty,
}
impl SlotsIntrinsic {
    fn name(self) -> &'static str {
        match self {
            Self::New => "new",
            Self::Len => "len",
            Self::Occupied => "occupied",
            Self::TakeFull => "take",
            Self::PutEmpty => "put",
            Self::FreeEmpty => "free",
        }
    }
}
impl Module {
    // A process-local identity source, private to the standard arena module.
    pub fn arena_identity_intrinsic(&mut self) -> IntrinsicId {
        if let Some(id) = self.intrinsics.iter().position(is_arena_identity) {
            return IntrinsicId(id);
        }
        let unit = self.intern_type(Type::Unit);
        let result = self.intern_type(Type::U64);
        self.intrinsic(Intrinsic {
            namespace: Namespace::OwnedSlots,
            name: "arena.identity".into(),
            signature: Signature {
                parameters: vec![unit],
                result,
            },
            targets: vec![Target::Cpu],
            constraints: vec![],
            effects: Effects {
                reads_memory: true,
                writes_memory: true,
                may_trap: true,
                ..Default::default()
            },
        })
    }
    pub fn slots_intrinsic(&mut self, op: SlotsIntrinsic, owner: TypeId) -> Option<IntrinsicId> {
        let Type::Resource {
            kind: ResourceKind::OwnedSlots,
            arguments,
        } = self.types.get(owner.0)?
        else {
            return None;
        };
        let [element] = arguments.as_slice() else {
            return None;
        };
        let element = *element;
        // References, frontend evidence and device capabilities have no storage ABI.
        fn allowed(m: &Module, t: TypeId, seen: &mut std::collections::BTreeSet<TypeId>) -> bool {
            if !seen.insert(t) {
                return true;
            }
            match m.types.get(t.0) {
                Some(
                    Type::Ref { .. }
                    | Type::PayloadView { .. }
                    | Type::ProcessAlias { .. }
                    | Type::ProcessShape { .. }
                    | Type::RcAlternative { .. }
                    | Type::OwnedAdt { .. },
                )
                | None => false,
                Some(Type::Tuple(xs) | Type::Struct { fields: xs, .. }) => {
                    xs.iter().all(|t| allowed(m, *t, seen))
                }
                Some(Type::Adt { variants, .. }) => variants
                    .iter()
                    .all(|v| v.fields.iter().all(|t| allowed(m, *t, seen))),
                Some(Type::Resource {
                    kind:
                        ResourceKind::Array { .. }
                        | ResourceKind::ArrayVl
                        | ResourceKind::OwnedSlots
                        | ResourceKind::Rc { .. },
                    arguments,
                }) => arguments.iter().all(|t| allowed(m, *t, seen)),
                Some(Type::Resource { .. }) => false,
                Some(Type::LeakBox { payload }) => allowed(m, *payload, seen),
                Some(_) => true,
            }
        }
        if !allowed(self, element, &mut Default::default()) {
            return None;
        }
        fn finite_layout(
            m: &Module,
            t: TypeId,
            active: &mut std::collections::BTreeSet<TypeId>,
        ) -> bool {
            if !active.insert(t) {
                return false;
            }
            let valid = match &m.types[t.0] {
                Type::Tuple(xs) | Type::Struct { fields: xs, .. } => {
                    xs.iter().all(|t| finite_layout(m, *t, active))
                }
                Type::Adt { variants, .. } if m.ownership(t) == Ownership::Copy => variants
                    .iter()
                    .all(|v| v.fields.iter().all(|t| finite_layout(m, *t, active))),
                _ => true, // linear ADT shells and resource descriptors break layout cycles
            };
            active.remove(&t);
            valid
        }
        if !finite_layout(self, element, &mut Default::default()) {
            return None;
        }
        let int = self.intern_type(Type::I32);
        let bool_ = self.intern_type(Type::Bool);
        let unit = self.intern_type(Type::Unit);
        let (parameters, result) = match op {
            SlotsIntrinsic::New => (vec![int], owner),
            SlotsIntrinsic::Len => (vec![owner], self.intern_type(Type::Tuple(vec![owner, int]))),
            SlotsIntrinsic::Occupied => (
                vec![owner, int],
                self.intern_type(Type::Tuple(vec![owner, bool_])),
            ),
            SlotsIntrinsic::TakeFull => (
                vec![owner, int],
                self.intern_type(Type::Tuple(vec![owner, element])),
            ),
            SlotsIntrinsic::PutEmpty => (vec![owner, int, element], owner),
            SlotsIntrinsic::FreeEmpty => (vec![owner], unit),
        };
        let name = format!("owned.slots.{}.t{}", op.name(), owner.0);
        if let Some(i) = self
            .intrinsics
            .iter()
            .position(|i| i.namespace == Namespace::OwnedSlots && i.name == name)
        {
            return Some(IntrinsicId(i));
        }
        Some(self.intrinsic(Intrinsic {
            namespace: Namespace::OwnedSlots,
            name,
            signature: Signature { parameters, result },
            targets: vec![Target::Cpu],
            constraints: vec![],
            effects: Effects {
                reads_memory: op != SlotsIntrinsic::New,
                writes_memory: !matches!(op, SlotsIntrinsic::Len | SlotsIntrinsic::Occupied),
                allocates: matches!(op, SlotsIntrinsic::New | SlotsIntrinsic::PutEmpty),
                may_trap: true,
                ..Default::default()
            },
        }))
    }
}
pub fn is_arena_identity(i: &Intrinsic) -> bool {
    i.namespace == Namespace::OwnedSlots && i.name == "arena.identity"
}
pub fn decode_slots_intrinsic(i: &Intrinsic) -> Option<(SlotsIntrinsic, TypeId)> {
    if i.namespace != Namespace::OwnedSlots {
        return None;
    }
    let rest = i.name.strip_prefix("owned.slots.")?;
    let (op, id) = rest.split_once(".t")?;
    let op = match op {
        "new" => SlotsIntrinsic::New,
        "len" => SlotsIntrinsic::Len,
        "occupied" => SlotsIntrinsic::Occupied,
        "take" => SlotsIntrinsic::TakeFull,
        "put" => SlotsIntrinsic::PutEmpty,
        "free" => SlotsIntrinsic::FreeEmpty,
        _ => return None,
    };
    Some((op, TypeId(id.parse().ok()?)))
}
#[allow(
    clippy::result_large_err,
    reason = "Keep structured public Diagnostic errors consistent with the verifier API."
)]
pub(super) fn verify_contract(m: &Module, i: &Intrinsic) -> std::result::Result<(), Diagnostic> {
    if i.namespace != Namespace::OwnedSlots {
        return Ok(());
    }
    let invalid = || Diagnostic {
        kind: ErrorKind::Intrinsic,
        function: None,
        block: None,
        instruction: None,
        origin: None,
        message: "invalid OwnedSlots intrinsic contract".into(),
    };
    if is_arena_identity(i) {
        let mut expected = Module {
            types: m.types.clone(),
            ..Default::default()
        };
        let id = expected.arena_identity_intrinsic();
        let e = &expected.intrinsics[id.0];
        return if i.signature == e.signature
            && i.effects == e.effects
            && i.targets == e.targets
            && i.constraints == e.constraints
        {
            Ok(())
        } else {
            Err(invalid())
        };
    }
    let (op, owner) = decode_slots_intrinsic(i).ok_or_else(invalid)?;
    let mut expected = Module {
        types: m.types.clone(),
        ..Default::default()
    };
    let id = expected.slots_intrinsic(op, owner).ok_or_else(invalid)?;
    let e = &expected.intrinsics[id.0];
    if i.signature != e.signature
        || i.effects != e.effects
        || i.targets != e.targets
        || i.constraints != e.constraints
        || i.name != e.name
    {
        return Err(invalid());
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn arena_identity_contract_rejects_forgery() {
        let mut m = Module::default();
        let id = m.arena_identity_intrinsic();
        assert_eq!(m.arena_identity_intrinsic(), id);
        verify(&m).unwrap();
        verify_owned(&m).unwrap();
        for n in 0..6 {
            let mut bad = m.clone();
            let d = &mut bad.intrinsics[id.0];
            match n {
                0 => d.signature.parameters.clear(),
                1 => d.signature.result = d.signature.parameters[0],
                2 => d.effects.writes_memory = false,
                3 => d.effects.may_trap = false,
                4 => d.targets = vec![Target::Ptx],
                _ => d.name = "arena.identity.forged".into(),
            }
            assert!(verify(&bad).is_err());
            assert!(verify_owned(&bad).is_err());
        }
    }
    #[test]
    fn slots_contracts_reject_forgery_and_infinite_product_layout() {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let owner = m.intern_type(Type::Resource {
            kind: ResourceKind::OwnedSlots,
            arguments: vec![int],
        });
        let id = m.slots_intrinsic(SlotsIntrinsic::PutEmpty, owner).unwrap();
        verify(&m).unwrap();
        verify_owned(&m).unwrap();
        for mutation in 0..4 {
            let mut bad = m.clone();
            let d = &mut bad.intrinsics[id.0];
            match mutation {
                0 => d.signature.parameters[2] = owner,
                1 => d.targets = vec![Target::Ptx],
                2 => d.effects.allocates = false,
                _ => d.name = "owned.slots.unknown.t0".into(),
            }
            assert!(verify(&bad).is_err());
            assert!(verify_owned(&bad).is_err());
        }
        let recursive = TypeId(m.types.len());
        m.types.push(Type::Struct {
            name: "Infinite".into(),
            fields: vec![recursive],
        });
        let invalid = m.intern_type(Type::Resource {
            kind: ResourceKind::OwnedSlots,
            arguments: vec![recursive],
        });
        assert!(m.slots_intrinsic(SlotsIntrinsic::New, invalid).is_none());
    }
}
