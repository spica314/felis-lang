use super::*;

impl Module {
    /// Actual product fields, preserving process descriptor/owner layouts.
    pub fn product_fields(&self, ty: TypeId) -> Option<&[TypeId]> {
        match self.types.get(ty.0)? {
            Type::ProcessAlias { payload } => self.product_fields(*payload),
            Type::Tuple(fields)
            | Type::Struct { fields, .. }
            | Type::ProcessShape { fields, .. } => Some(fields),
            Type::Unit => Some(&[]),
            _ => None,
        }
    }

    /// The source type of an explicit process descriptor. This never creates a unique owner.
    pub fn process_payload(&self, ty: TypeId) -> TypeId {
        match self.types.get(ty.0) {
            Some(
                Type::ProcessAlias { payload }
                | Type::ProcessShape { payload, .. }
                | Type::RcAlternative { payload, .. },
            ) => *payload,
            _ => ty,
        }
    }

    /// Source classification only; this never casts a descriptor to an owner.
    pub fn source_identity(&self, ty: TypeId) -> TypeId {
        fn visit(m: &Module, ty: TypeId, seen: &mut std::collections::BTreeSet<TypeId>) -> TypeId {
            let ty = m.process_payload(ty);
            if !seen.insert(ty) {
                return ty;
            }
            let normalized = match m.types.get(ty.0) {
                Some(Type::OwnedAdt { payload, .. }) => Some(*payload),
                Some(Type::Resource {
                    kind: ResourceKind::Rc { name },
                    arguments,
                }) => {
                    let args: Vec<_> = arguments.iter().map(|t| visit(m, *t, seen)).collect();
                    m.types.iter().position(|t| matches!(t,Type::Resource { kind: ResourceKind::Rc { name: n },arguments: a } if n == name && *a == args)).map(TypeId)
                }
                Some(Type::Tuple(fields)) => {
                    let fields: Vec<_> = fields.iter().map(|t| visit(m, *t, seen)).collect();
                    m.types
                        .iter()
                        .position(|t| matches!(t,Type::Tuple(original) if *original == fields))
                        .map(TypeId)
                }
                _ => None,
            };
            seen.remove(&ty);
            normalized.unwrap_or(ty)
        }
        visit(self, ty, &mut Default::default())
    }

    /// Only owning Rc roots with the same source identity and data-leaf ABI
    /// can use homogeneous storage; concrete callbacks remain in the object.
    pub fn rc_storage_compatible(&self, actual: TypeId, stored: TypeId) -> bool {
        #[derive(PartialEq, Eq)]
        enum Leaf {
            Scalar(TypeId),
            Tag,
            Pointer,
        }
        fn leaves(m: &Module, t: TypeId, out: &mut Vec<Leaf>) -> Option<()> {
            match m.types.get(t.0)? {
                Type::ProcessAlias { payload } => leaves(m, *payload, out)?,
                Type::Unit => {}
                Type::Tuple(fields)
                | Type::Struct { fields, .. }
                | Type::ProcessShape { fields, .. } => {
                    for field in fields {
                        leaves(m, *field, out)?;
                    }
                }
                Type::Adt { variants, .. } | Type::OwnedAdt { variants, .. }
                    if m.ownership(t) == Ownership::Copy =>
                {
                    out.push(Leaf::Tag); // tag
                    for variant in variants {
                        for field in &variant.fields {
                            leaves(m, *field, out)?;
                        }
                    }
                }
                Type::Adt { .. }
                | Type::OwnedAdt { .. }
                | Type::Resource {
                    kind: ResourceKind::Rc { .. },
                    ..
                }
                | Type::LeakBox { .. } => out.push(Leaf::Pointer), // pointer
                Type::Resource {
                    kind: ResourceKind::Array { .. } | ResourceKind::ArrayVl,
                    ..
                }
                | Type::StaticBytes => {
                    out.push(Leaf::Pointer);
                    out.push(Leaf::Tag); // length
                }
                Type::I32
                | Type::I64
                | Type::U32
                | Type::U64
                | Type::F32
                | Type::U8
                | Type::Bool => out.push(Leaf::Scalar(t)),
                _ => return None,
            }
            Some(())
        }
        let payload = |t: TypeId| match self.types.get(t.0) {
            Some(Type::Resource {
                kind: ResourceKind::Rc { .. },
                arguments,
            }) if arguments.len() == 1 => Some(arguments[0]),
            _ => None,
        };
        let (Some(a), Some(b)) = (payload(actual), payload(stored)) else {
            return false;
        };
        let mut al = vec![];
        let mut bl = vec![];
        self.source_identity(actual) == stored
            && self.ownership(actual) == Ownership::Linear
            && self.ownership(stored) == Ownership::Linear
            && leaves(self, a, &mut al).is_some()
            && leaves(self, b, &mut bl).is_some()
            && al == bl
    }

    /// Ordinary Rc remains Linear and retains its actual payload graph.
    pub fn rc_payload_graph(&mut self, original: TypeId, payload: TypeId) -> Option<TypeId> {
        let Type::Resource {
            kind: kind @ ResourceKind::Rc { .. },
            arguments,
        } = self.types.get(original.0)?.clone()
        else {
            return None;
        };
        if arguments.len() != 1
            || self.source_identity(payload) != self.source_identity(arguments[0])
        {
            return None;
        }
        Some(self.intern_type(Type::Resource {
            kind,
            arguments: vec![payload],
        }))
    }

    pub fn adt_payload_graph(
        &mut self,
        original: TypeId,
        variant: usize,
        fields: Vec<TypeId>,
    ) -> Option<TypeId> {
        let Type::Adt { mut variants, .. } = self.types.get(original.0)?.clone() else {
            return None;
        };
        let selected = variants.get_mut(variant)?;
        if selected.fields.len() != fields.len()
            || !selected
                .fields
                .iter()
                .zip(&fields)
                .all(|(a, b)| self.source_identity(*a) == self.source_identity(*b))
        {
            return None;
        }
        if selected.fields == fields {
            return Some(original);
        }
        selected.fields = fields;
        Some(self.intern_type(Type::OwnedAdt {
            payload: original,
            variants,
        }))
    }

    /// Check the monotone owner-to-descriptor transition inside an owning graph.
    pub fn payload_widening(&self, actual: TypeId, expected: TypeId) -> bool {
        fn visit(
            m: &Module,
            a: TypeId,
            b: TypeId,
            seen: &mut std::collections::BTreeSet<(TypeId, TypeId)>,
        ) -> bool {
            if a == b {
                return true;
            }
            if !seen.insert((a, b)) {
                return true;
            }
            let valid = match (m.types.get(a.0), m.types.get(b.0)) {
                (
                    Some(Type::RcAlternative { handles: a, .. }),
                    Some(Type::RcAlternative { handles: b, .. }),
                ) => a.len() == b.len() && a.iter().zip(b).all(|(a, b)| visit(m, *a, *b, seen)),
                (
                    Some(Type::ProcessAlias { payload: a }),
                    Some(Type::ProcessAlias { payload: b }),
                ) => visit(m, *a, *b, seen),
                (Some(_), Some(Type::ProcessAlias { payload })) if *payload == a => {
                    m.process_alias_supported(a)
                }
                (
                    Some(Type::Resource {
                        kind: ResourceKind::Rc { name: an },
                        arguments: aa,
                    }),
                    Some(Type::Resource {
                        kind: ResourceKind::Rc { name: bn },
                        arguments: ba,
                    }),
                ) => an == bn && aa.len() == 1 && ba.len() == 1 && visit(m, aa[0], ba[0], seen),
                (
                    Some(
                        Type::Tuple(af)
                        | Type::Struct { fields: af, .. }
                        | Type::ProcessShape { fields: af, .. },
                    ),
                    Some(Type::ProcessShape { fields: bf, .. }),
                ) => {
                    m.source_identity(a) == m.source_identity(b)
                        && af.len() == bf.len()
                        && af.iter().zip(bf).all(|(a, b)| visit(m, *a, *b, seen))
                }
                (
                    Some(Type::Adt { variants: av, .. } | Type::OwnedAdt { variants: av, .. }),
                    Some(Type::OwnedAdt { variants: bv, .. }),
                ) => {
                    m.source_identity(a) == m.source_identity(b)
                        && av.len() == bv.len()
                        && av.iter().zip(bv).all(|(a, b)| {
                            a.name == b.name
                                && a.fields.len() == b.fields.len()
                                && a.fields
                                    .iter()
                                    .zip(&b.fields)
                                    .all(|(a, b)| visit(m, *a, *b, seen))
                        })
                }
                _ => false,
            };
            seen.remove(&(a, b));
            valid
        }
        visit(self, actual, expected, &mut Default::default())
    }
}
