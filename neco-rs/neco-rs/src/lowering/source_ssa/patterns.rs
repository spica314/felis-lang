use super::*;

impl Emitter<'_> {
    pub(super) fn product_slots(
        &self,
        ty: c::TypeId,
        count: usize,
        names: &[String],
    ) -> Result<Vec<Option<usize>>> {
        product_pattern_slots(
            self.module,
            self.declarations,
            self.nominals,
            ty,
            count,
            names,
        )
    }
    fn pattern_tests(
        &self,
        pattern: &ResolvedPattern,
        ty: c::TypeId,
        path: Vec<c::VariantProjection>,
        tests: &mut Vec<(Vec<c::VariantProjection>, usize)>,
    ) -> Result<()> {
        if let ResolvedPattern::Product { fields, names } = pattern {
            let types = self.fields(ty)?;
            let slots = self.product_slots(ty, fields.len(), names)?;
            for (p, slot) in fields.iter().zip(slots) {
                let Some(index) = slot else {
                    continue;
                };
                let t = types[index];
                let mut next = path.clone();
                next.push(c::VariantProjection {
                    variant: None,
                    field: index,
                });
                self.pattern_tests(p, t, next, tests)?;
            }
            return Ok(());
        }
        let ResolvedPattern::Constructor {
            variant, fields, ..
        } = pattern
        else {
            return Ok(());
        };
        let ty = self.module.process_payload(ty);
        tests.push((path.clone(), *variant));
        let nominal = self
            .nominals
            .get(&self.module.source_identity(ty))
            .copied()
            .ok_or_else(|| error("pattern nominal identity missing"))?;
        let (c::Type::Adt { variants, .. } | c::Type::OwnedAdt { variants, .. }) =
            &self.module.types[ty.0]
        else {
            return Err(error("constructor pattern type"));
        };
        for (pattern, slot) in fields
            .iter()
            .zip(self.declarations.pattern_slots(nominal, *variant)?)
        {
            if let Some(field) = slot {
                let mut next = path.clone();
                next.push(c::VariantProjection {
                    variant: Some(*variant),
                    field: *field,
                });
                self.pattern_tests(pattern, variants[*variant].fields[*field], next, tests)?;
            }
        }
        Ok(())
    }
    fn inspect_tag(&mut self, root: V, path: Vec<c::VariantProjection>) -> Result<V> {
        let ty = self.value(root).ty;
        let int = self.module.intern_type(c::Type::I32);
        let tuple = self.module.intern_type(c::Type::Tuple(vec![ty, int]));
        let tagged = self.emit(tuple, &[root], |v| c::Operation::VariantTagAt {
            value: v[0],
            path,
        })?;
        let fields = self.unpack(tagged)?;
        self.state.values[root.runtime()?.0] = self.value(fields[0]);
        self.state.live.remove(&fields[0]);
        if self.module.ownership(ty) == c::Ownership::Linear {
            self.state.live.insert(root);
        }
        Ok(fields[1])
    }
    pub(super) fn match_(&mut self, id: N, children: &[N], env: &mut Env) -> Result<Option<V>> {
        let Some(mut scrutinee) = self.binding_value(children[0], env)? else {
            return Ok(None);
        };
        let patterns = self
            .prepared
            .checked
            .patterns(id)
            .ok_or_else(|| error("match patterns missing"))?
            .to_vec();
        if let Some(index) = self.prepared.checked.selected_match(id) {
            let mut scoped = env.clone();
            self.pattern_bind(&patterns[index], scrutinee, &mut scoped)?;
            return self.node(children[index + 1], &mut scoped);
        }
        let frontend_match = match scrutinee {
            V::Metadata(_) | V::Evidence(_) | V::Aggregate(_) => true,
            V::Runtime(_) => !matches!(
                self.module.types[self.module.process_payload(self.value(scrutinee).ty).0],
                c::Type::Adt { .. } | c::Type::OwnedAdt { .. }
            ),
            V::Deferred(_) => true,
            V::Variant(_) => true,
        };
        if !self.prepared.checked.has_match_guards(id)
            && frontend_match
            && matches!(
                patterns.first(),
                Some(ResolvedPattern::Wildcard | ResolvedPattern::Binding(_))
            )
        {
            let pattern = &patterns[0];
            let mut scoped = env.clone();
            self.pattern_bind(pattern, scrutinee, &mut scoped)?;
            return self.node(children[1], &mut scoped);
        }
        let before_match = self.state.clone();
        let mut join = None;
        let guards = self.prepared.checked.match_guards(id).to_vec();
        for (index, (pattern, child)) in patterns.iter().zip(children.iter().skip(1)).enumerate() {
            if self.current.is_none() {
                break;
            }
            let before_pattern = self.state.clone();
            let mut tests = vec![];
            if !self.candidate_tests(pattern, scrutinee, &mut tests)? {
                continue;
            }
            let mut failure = None;
            for (root, path, variant) in tests {
                let tag = self.inspect_tag(root, path)?;
                let expected = self.constant(c::Constant::I32(variant as i32))?;
                let bool_ = self.module.intern_type(c::Type::Bool);
                let condition = self.emit(bool_, &[tag, expected], |v| c::Operation::Compare {
                    op: c::Comparison::Eq,
                    lhs: v[0],
                    rhs: v[1],
                })?;
                let (yes, no, before) = self.split(condition)?;
                let carried: Vec<_> = before.live.iter().copied().collect();
                self.enter(no, &before, &carried);
                self.join_edge(&mut failure, scrutinee)?;
                self.enter(yes, &before, &carried);
            }
            if let Some(Some(guard)) = guards.get(index) {
                let mut guard_env = env.clone();
                self.guard_pattern_bind(pattern, scrutinee, *guard, &mut guard_env)?;
                let condition = self
                    .node(*guard, &mut guard_env)?
                    .ok_or_else(|| error("checked guard must complete"))?;
                let (yes, no, before) = self.split(condition)?;
                let carried: Vec<_> = before.live.iter().copied().collect();
                self.enter(no, &before, &carried);
                self.join_edge(&mut failure, scrutinee)?;
                self.enter(yes, &before, &carried);
            }
            let mut scoped = env.clone();
            self.pattern_bind(pattern, scrutinee, &mut scoped)?;
            if let Some(value) = self.node(*child, &mut scoped)? {
                self.join_edge(&mut join, value)?;
            }
            if let Some(failure) = failure {
                scrutinee = self.enter_join(failure, &before_pattern)?;
            } else {
                break;
            }
        }
        if self.current.is_some() {
            self.terminate(c::Terminator::Trap {
                end_regions: vec![],
            })?;
        }
        join.map(|join| self.enter_join(join, &before_match))
            .transpose()
    }
    fn guard_pattern_bind(
        &mut self,
        pattern: &ResolvedPattern,
        value: V,
        guard: N,
        env: &mut Env,
    ) -> Result<()> {
        // Frontend aggregates already retain separate runtime owners. Walking
        // their checked fields neither unpacks a runtime owner nor clones it.
        match (pattern, value) {
            (ResolvedPattern::Product { fields, .. }, V::Aggregate(i)) => {
                let values = self.aggregates[i.0].1.clone();
                for (p, v) in fields.iter().zip(values) {
                    self.guard_pattern_bind(p, v, guard, env)?;
                }
                Ok(())
            }
            (
                ResolvedPattern::Constructor {
                    variant, fields, ..
                },
                V::Variant(i),
            ) => {
                let (ty, actual, values) = self.variants[i.0].clone();
                if actual != *variant {
                    return Err(error("guard constructor mismatch"));
                }
                let slots = self
                    .declarations
                    .pattern_slots(self.nominals[&ty], *variant)?
                    .to_vec();
                for (p, slot) in fields.iter().zip(slots) {
                    if let Some(slot) = slot {
                        self.guard_pattern_bind(p, values[slot], guard, env)?;
                    }
                }
                Ok(())
            }
            (ResolvedPattern::Wildcard, _) => Ok(()),
            (ResolvedPattern::Binding(n), _)
                if !self.prepared.checked.guard_copy_binding(guard, n) =>
            {
                env.remove(n);
                Ok(())
            }
            (
                ResolvedPattern::Binding(_),
                V::Metadata(_) | V::Evidence(_) | V::Aggregate(_) | V::Variant(_) | V::Deferred(_),
            ) => self.pattern_bind(pattern, value, env),
            _ => {
                let shape = self.runtime_shapes.get(&value).cloned();
                self.guard_projection_bind(
                    pattern,
                    value,
                    GuardProjection {
                        ty: self.value(value).ty,
                        path: vec![],
                        shape,
                    },
                    guard,
                    env,
                )
            }
        }
    }
    fn guard_projection_bind(
        &mut self,
        pattern: &ResolvedPattern,
        root: V,
        projection: GuardProjection,
        guard: N,
        env: &mut Env,
    ) -> Result<()> {
        let GuardProjection { ty, path, shape } = projection;
        match pattern {
            ResolvedPattern::Wildcard => Ok(()),
            ResolvedPattern::Binding(n) => {
                if !self.prepared.checked.guard_copy_binding(guard, n) {
                    env.remove(n);
                    return Ok(());
                }
                if self.module.ownership(ty) != c::Ownership::Copy {
                    return Err(error("checked guard projection must be Copy"));
                }
                let root_ty = self.value(root).ty;
                let tuple = self.module.intern_type(c::Type::Tuple(vec![root_ty, ty]));
                let result = self.emit(tuple, &[root], |v| c::Operation::CopyAt {
                    value: v[0],
                    path,
                })?;
                let values = self.unpack(result)?;
                self.state.values[root.runtime()?.0] = self.value(values[0]);
                self.state.live.remove(&values[0]);
                if self.module.ownership(root_ty) == c::Ownership::Linear {
                    self.state.live.insert(root);
                }
                let value = if let Some(shape) = shape {
                    self.restore_source_value(values[1], &shape)?
                } else {
                    values[1]
                };
                self.bind(&BindingPattern::Name(n.clone()), value, env)
            }
            ResolvedPattern::Product { fields, names } => {
                let types = self.fields(ty)?;
                let slots = self.product_slots(ty, fields.len(), names)?;
                let shapes = match shape.map(|s| s.unfolded()) {
                    Some(SourceShape::Aggregate(_, fs)) => Some(fs),
                    _ => None,
                };
                for (index, (p, slot)) in fields.iter().zip(slots).enumerate() {
                    let child_shape = shapes.as_ref().and_then(|fs| fs.get(index)).cloned();
                    if let Some(slot) = slot {
                        let mut next = path.clone();
                        next.push(c::VariantProjection {
                            variant: None,
                            field: slot,
                        });
                        self.guard_projection_bind(
                            p,
                            root,
                            GuardProjection {
                                ty: types[slot],
                                path: next,
                                shape: child_shape,
                            },
                            guard,
                            env,
                        )?;
                    } else if let ResolvedPattern::Binding(n) = p
                        && self.prepared.checked.guard_copy_binding(guard, n)
                    {
                        let value = match child_shape {
                            Some(SourceShape::Metadata(v)) => self.metadata_value(v),
                            Some(SourceShape::Evidence(v)) => self.evidence_value(v),
                            _ => self
                                .evidence_value(crate::lowering::return_provenance::Origin::Opaque),
                        };
                        self.bind(&BindingPattern::Name(n.clone()), value, env)?;
                    }
                }
                Ok(())
            }
            ResolvedPattern::Constructor {
                variant, fields, ..
            } => {
                let ty = self.module.process_payload(ty);
                let nominal = self.nominals[&self.module.source_identity(ty)];
                let slots = self.declarations.pattern_slots(nominal, *variant)?.to_vec();
                let types = match &self.module.types[ty.0] {
                    c::Type::Adt { variants, .. } | c::Type::OwnedAdt { variants, .. } => {
                        variants[*variant].fields.clone()
                    }
                    _ => return Err(error("guard projection requires ADT")),
                };
                let shapes = match shape.map(|s| s.unfolded()) {
                    Some(SourceShape::Variants(_, vs)) => vs.get(variant).cloned(),
                    _ => None,
                };
                for (p, slot) in fields.iter().zip(slots) {
                    if let Some(slot) = slot {
                        let mut next = path.clone();
                        next.push(c::VariantProjection {
                            variant: Some(*variant),
                            field: slot,
                        });
                        let child_shape = shapes.as_ref().and_then(|fs| fs.get(slot)).cloned();
                        self.guard_projection_bind(
                            p,
                            root,
                            GuardProjection {
                                ty: types[slot],
                                path: next,
                                shape: child_shape,
                            },
                            guard,
                            env,
                        )?;
                    }
                }
                Ok(())
            }
        }
    }
    // Source aggregates can contain erased metadata alongside runtime fields.
    // Inspect each real runtime root without materializing a metadata operand
    // or decomposing an owner before the candidate succeeds.
    fn candidate_tests(
        &self,
        pattern: &ResolvedPattern,
        value: V,
        tests: &mut Vec<(V, Vec<c::VariantProjection>, usize)>,
    ) -> Result<bool> {
        match (pattern, value) {
            (ResolvedPattern::Wildcard | ResolvedPattern::Binding(_), _) => Ok(true),
            (ResolvedPattern::Product { fields, .. }, V::Aggregate(i)) => {
                let values = &self.aggregates[i.0].1;
                if fields.len() != values.len() {
                    return Err(error("source product pattern arity"));
                }
                for (p, v) in fields.iter().zip(values) {
                    if !self.candidate_tests(p, *v, tests)? {
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            (
                ResolvedPattern::Constructor {
                    variant, fields, ..
                },
                V::Variant(i),
            ) => {
                let (ty, actual, values) = &self.variants[i.0];
                if actual != variant {
                    return Ok(false);
                }
                let nominal = self.nominals[ty];
                for (p, slot) in fields
                    .iter()
                    .zip(self.declarations.pattern_slots(nominal, *variant)?)
                {
                    if let Some(slot) = slot
                        && !self.candidate_tests(p, values[*slot], tests)?
                    {
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            (_, V::Runtime(_)) => {
                let mut paths = vec![];
                let pattern = if let Some(shape) = self.runtime_shapes.get(&value) {
                    self.pattern_for_runtime(pattern, shape)?
                } else {
                    pattern.clone()
                };
                self.pattern_tests(&pattern, self.value(value).ty, vec![], &mut paths)?;
                tests.extend(paths.into_iter().map(|(path, tag)| (value, path, tag)));
                Ok(true)
            }
            _ => Err(error(
                "pattern inspection requires proven runtime or frontend value",
            )),
        }
    }
    fn pattern_for_runtime(
        &self,
        pattern: &ResolvedPattern,
        shape: &SourceShape,
    ) -> Result<ResolvedPattern> {
        let shape = shape.unfolded();
        Ok(match (pattern, &shape) {
            (ResolvedPattern::Product { fields, .. }, SourceShape::Aggregate(_, shapes)) => {
                if fields.len() != shapes.len() {
                    return Err(error("product pattern source proof arity"));
                }
                let mut runtime = vec![];
                for (p, s) in fields.iter().zip(shapes) {
                    if matches!(
                        s.unfolded(),
                        SourceShape::Metadata(_) | SourceShape::Evidence(_)
                    ) {
                        if !matches!(p, ResolvedPattern::Wildcard | ResolvedPattern::Binding(_)) {
                            return Err(error("metadata field cannot have runtime pattern tests"));
                        }
                    } else {
                        runtime.push(self.pattern_for_runtime(p, s)?);
                    }
                }
                ResolvedPattern::Product {
                    fields: runtime,
                    names: vec![],
                }
            }
            _ => pattern.clone(),
        })
    }
    fn pattern_bind(&mut self, pattern: &ResolvedPattern, value: V, env: &mut Env) -> Result<()> {
        let value = if matches!(pattern, ResolvedPattern::Product { .. })
            && matches!(value, V::Runtime(_))
        {
            if let Some(shape @ SourceShape::Aggregate(..)) =
                self.runtime_shapes.get(&value).map(SourceShape::unfolded)
            {
                self.restore_source_value(value, &shape)?
            } else {
                value
            }
        } else {
            value
        };
        match pattern {
            ResolvedPattern::Product { fields, names } => {
                let slots = if matches!(value, V::Aggregate(_)) {
                    (0..fields.len()).map(Some).collect()
                } else {
                    self.product_slots(self.value(value).ty, fields.len(), names)?
                };
                let values = self.unpack(value)?;
                for (p, slot) in fields.iter().zip(slots) {
                    let v = match slot {
                        Some(slot) => *values
                            .get(slot)
                            .ok_or_else(|| error("product pattern bind arity"))?,
                        // An erased parameter with no proven value stays opaque.
                        // It is never reconstructed from its runtime layout.
                        None => {
                            self.evidence_value(crate::lowering::return_provenance::Origin::Opaque)
                        }
                    };
                    self.pattern_bind(p, v, env)?;
                }
                Ok(())
            }
            ResolvedPattern::Wildcard => self.bind(&BindingPattern::Wildcard, value, env),
            ResolvedPattern::Binding(n) => self.bind(&BindingPattern::Name(n.clone()), value, env),
            ResolvedPattern::Constructor {
                variant, fields, ..
            } => {
                if let V::Variant(index) = value {
                    let (ty, actual, values) = self.variants[index.0].clone();
                    if actual != *variant {
                        return Err(error("metadata constructor pattern mismatch"));
                    }
                    let nominal = self.nominals[&ty];
                    for (pattern, slot) in fields
                        .iter()
                        .zip(self.declarations.pattern_slots(nominal, *variant)?.to_vec())
                    {
                        if let Some(slot) = slot {
                            self.pattern_bind(pattern, values[slot], env)?;
                        }
                    }
                    return Ok(());
                }
                let ty = self.module.process_payload(self.value(value).ty);
                let nominal = self
                    .nominals
                    .get(&self.module.source_identity(ty))
                    .copied()
                    .ok_or_else(|| error("pattern nominal identity missing"))?;
                let slots = self.declarations.pattern_slots(nominal, *variant)?.to_vec();
                let types = match &self.module.types[ty.0] {
                    c::Type::Adt { variants, .. } | c::Type::OwnedAdt { variants, .. } => {
                        variants[*variant].fields.clone()
                    }
                    _ => return Err(error("constructor pattern type")),
                };
                let tuple = self.module.intern_type(c::Type::Tuple(types));
                let payload = self.emit(tuple, &[value], |v| c::Operation::VariantUnpack {
                    value: v[0],
                    variant: *variant,
                })?;
                let mut values = self.unpack(payload)?;
                if let Some(SourceShape::Variants(_, variants)) =
                    self.runtime_shapes.get(&value).map(SourceShape::unfolded)
                {
                    let shapes = variants
                        .get(variant)
                        .ok_or_else(|| error("unproven metadata variant payload"))?;
                    if shapes.len() != values.len() {
                        return Err(error("metadata variant payload arity"));
                    }
                    values = values
                        .into_iter()
                        .zip(shapes)
                        .map(|(value, shape)| self.restore_source_value(value, shape))
                        .collect::<Result<Vec<_>>>()?;
                }
                for (pattern, slot) in fields.iter().zip(slots) {
                    if let Some(index) = slot {
                        self.pattern_bind(pattern, values[index], env)?;
                    }
                }
                Ok(())
            }
        }
    }
}

pub(super) fn product_pattern_slots(
    module: &c::Module,
    declarations: &crate::lowering::source_types::TypeDeclarations,
    nominals: &HashMap<c::TypeId, crate::lowering::source_types::NominalId>,
    ty: c::TypeId,
    count: usize,
    names: &[String],
) -> Result<Vec<Option<usize>>> {
    if names.is_empty() {
        if module
            .product_fields(ty)
            .ok_or_else(|| error("product pattern requires aggregate"))?
            .len()
            != count
        {
            return Err(error(
                "product pattern runtime arity requires source evidence",
            ));
        }
        return Ok((0..count).map(Some).collect());
    }
    let nominal = nominals
        .get(&module.source_identity(module.process_payload(ty)))
        .ok_or_else(|| error("product pattern nominal identity"))?;
    let source = declarations.struct_fields(*nominal)?;
    if source.len() != count {
        return Err(error("product pattern source field arity"));
    }
    let mut index = 0;
    Ok(source
        .iter()
        .map(|(_, ty)| {
            if matches!(
                ty,
                crate::lowering::source_types::SourceType::Type
                    | crate::lowering::source_types::SourceType::Kind(_)
            ) {
                None
            } else {
                let slot = index;
                index += 1;
                Some(slot)
            }
        })
        .collect())
}
