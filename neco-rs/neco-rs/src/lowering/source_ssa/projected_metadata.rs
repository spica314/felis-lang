//! Typed field evidence is a frontend graph. It has no runtime Type/kind value
//! and cannot turn an alias into an owner; the runtime ABI is solved separately.
use super::super::return_provenance::{Field, Origin};
use super::*;
impl Emitter<'_> {
    pub(super) fn validate_input_shapes(&mut self, key: &Key, values: &[V]) -> Result<()> {
        let expected = self.prepared_functions[key].input_shapes.clone();
        for (index, expected) in expected.into_iter().enumerate() {
            let Some(expected) =
                expected.filter(|s| s.contains_metadata() || matches!(s, SourceShape::Array(_, _)))
            else {
                continue;
            };
            let actual = self.source_shape(
                *values
                    .get(index)
                    .ok_or_else(|| error("missing contextual metadata input"))?,
            )?;
            if join_metadata_shapes(&actual, &expected).as_ref() != Some(&expected) {
                return Err(error(
                    "contextual metadata input differs from checked evidence",
                ));
            }
        }
        let target = self.prepared_functions[key];
        for (index, name) in target.captures.iter().enumerate() {
            let Some(expected) = target.capture_shapes.get(name) else {
                continue;
            };
            if !expected.contains_metadata() && !matches!(expected, SourceShape::Array(_, _)) {
                continue;
            }
            let Some(value) = values.get(target.parameter_names.len() + index) else {
                continue;
            };
            let actual = self.source_shape(*value)?;
            if join_metadata_shapes(&actual, expected).as_ref() != Some(expected) {
                return Err(error(
                    "capture snapshot differs from initialized binding evidence",
                ));
            }
        }
        Ok(())
    }
    pub(super) fn set_shape_field(
        &self,
        shape: &mut SourceShape,
        path: &[String],
        value: ConcreteType,
    ) -> Result<()> {
        let Some((name, rest)) = path.split_first() else {
            *shape = SourceShape::Metadata(value);
            return Ok(());
        };
        let SourceShape::Aggregate(ty, fields) = shape else {
            return Err(error("dependent field shape requires a struct"));
        };
        let nominal = self
            .nominals
            .get(&self.module.source_identity(*ty))
            .ok_or_else(|| error("dependent field nominal identity"))?;
        let index = self.declarations.struct_field_index(*nominal, name)?;
        self.set_shape_field(
            fields
                .get_mut(index)
                .ok_or_else(|| error("dependent field shape index"))?,
            rest,
            value,
        )
    }
    pub(super) fn validate_dependent_inputs(&mut self, key: &Key, values: &[V]) -> Result<()> {
        let dependencies = self.prepared_functions[key].policy.dependent_inputs.clone();
        for DependentInput {
            parameter,
            fields,
            expected,
        } in dependencies
        {
            let mut value = *values
                .get(parameter)
                .ok_or_else(|| error("dependent field argument index"))?;
            for field in fields {
                let nominal = *self
                    .nominals
                    .get(&self.source_value_type(value))
                    .ok_or_else(|| {
                        error("dependent field argument requires frontend struct evidence")
                    })?;
                let index = self.declarations.struct_field_index(nominal, &field)?;
                value = self.struct_field_value(value, nominal, index)?;
            }
            let V::Metadata(index) = value else {
                return Err(error(
                    "dependent field argument requires concrete frontend evidence",
                ));
            };
            if self.metadata[index.0] != expected {
                return Err(error(
                    "dependent field argument differs from checked frontend value provenance",
                ));
            }
        }
        Ok(())
    }
    pub(super) fn evidence_value(&mut self, origin: Origin) -> V {
        let index = self.evidence.len();
        self.evidence.push(origin);
        V::Evidence(EvidenceId(index))
    }
    fn shape_projection(&self, mut shape: SourceShape, path: &[Field]) -> Result<SourceShape> {
        for field in path {
            shape = shape.unfolded();
            if *field == Field::RcPayload {
                let SourceShape::Rc(_, payload) = shape else {
                    return Err(error("Rc payload projection requires frontend evidence"));
                };
                shape = *payload;
                continue;
            }
            let SourceShape::Aggregate(ty, fields) = shape else {
                return Err(error("field metadata evidence requires an aggregate shape"));
            };
            let index = match field {
                Field::RcPayload => unreachable!(),
                Field::Index(i) => *i,
                Field::Name(n) => self.declarations.struct_field_index(
                    *self
                        .nominals
                        .get(&self.module.source_identity(ty))
                        .ok_or_else(|| error("field evidence nominal identity"))?,
                    n,
                )?,
            };
            shape = fields
                .get(index)
                .cloned()
                .ok_or_else(|| error("field metadata evidence index"))?;
        }
        Ok(shape)
    }
    pub(super) fn origin_shape(
        &mut self,
        origin: &Origin,
        source: &ConcreteType,
        runtime: c::TypeId,
        inputs: Option<&[SourceShape]>,
    ) -> Result<SourceShape> {
        match origin {
            Origin::Fixed(ty) if matches!(source, ConcreteType::Type | ConcreteType::Kind(_)) => {
                Ok(SourceShape::Metadata(ty.clone()))
            }
            Origin::Parameters(indices) if inputs.is_some() => {
                let inputs = inputs.unwrap();
                let mut result = None;
                for index in indices {
                    let shape = inputs
                        .get(*index)
                        .ok_or_else(|| error("metadata parameter evidence index"))?
                        .clone();
                    result=Some(match result { Some(previous) => join_metadata_shapes(&previous,&shape).ok_or_else(|| error("recursive metadata results have different frontend value graph shapes"))?,None=>shape });
                }
                result.ok_or_else(|| error("empty metadata return evidence"))
            }
            Origin::Projected(places) if inputs.is_some() => {
                let inputs = inputs.unwrap();
                let mut result = None;
                for (index, path) in places {
                    let shape = self.shape_projection(
                        inputs
                            .get(*index)
                            .ok_or_else(|| error("metadata projection parameter"))?
                            .clone(),
                        path,
                    )?;
                    result=Some(match result { Some(previous) => join_metadata_shapes(&previous,&shape).ok_or_else(|| error("recursive metadata results have different frontend value graph shapes"))?,None=>shape });
                }
                result.ok_or_else(|| error("empty metadata projection evidence"))
            }
            Origin::Struct(origins) => {
                let ConcreteType::Nominal(id, _) = source else {
                    return Err(error("struct metadata evidence source type"));
                };
                let fields = self.declarations.struct_fields(*id)?;
                let types = self.fields(self.module.process_payload(runtime))?;
                let mut types = types.into_iter();
                let mut shapes = vec![];
                for (name, ty) in fields {
                    let ty = self.declarations.resolve(&ty)?;
                    let runtime = if matches!(ty, ConcreteType::Type | ConcreteType::Kind(_)) {
                        runtime
                    } else {
                        types
                            .next()
                            .ok_or_else(|| error("metadata evidence erased field layout"))?
                    };
                    shapes.push(
                        self.origin_shape(
                            origins
                                .get(&name)
                                .ok_or_else(|| error("missing metadata field evidence"))?,
                            &ty,
                            runtime,
                            inputs,
                        )?,
                    );
                }
                Ok(SourceShape::Aggregate(
                    self.module.source_identity(runtime),
                    shapes,
                ))
            }
            Origin::Rc(origin) => {
                if !self.declarations.contains_metadata(source)? {
                    return Ok(SourceShape::Runtime(self.module.source_identity(runtime)));
                }
                let ConcreteType::Rc(payload) = source else {
                    return Err(error("Rc metadata evidence source type"));
                };
                let handle = self.module.process_payload(runtime);
                let c::Type::Resource {
                    kind: c::ResourceKind::Rc { .. },
                    arguments,
                } = &self.module.types[handle.0]
                else {
                    return Err(error("Rc metadata evidence runtime type"));
                };
                let payload_runtime = *arguments
                    .first()
                    .ok_or_else(|| error("Rc metadata payload layout"))?;
                let shape = self.origin_shape(origin, payload, payload_runtime, inputs)?;
                Ok(SourceShape::Rc(handle, Box::new(shape)))
            }
            Origin::Tuple(origins) => {
                let ConcreteType::Tuple(fields) = source else {
                    return Err(error("tuple metadata evidence source type"));
                };
                if origins.len() != fields.len() {
                    return Err(error("tuple metadata evidence arity"));
                }
                let types = self.fields(self.module.process_payload(runtime))?;
                let mut types = types.into_iter();
                let mut shapes = vec![];
                for (origin, ty) in origins.iter().zip(fields) {
                    let runtime = if matches!(ty, ConcreteType::Type | ConcreteType::Kind(_)) {
                        runtime
                    } else {
                        types
                            .next()
                            .ok_or_else(|| error("tuple metadata evidence erased layout"))?
                    };
                    shapes.push(self.origin_shape(origin, ty, runtime, inputs)?);
                }
                Ok(SourceShape::Aggregate(
                    self.module.source_identity(runtime),
                    shapes,
                ))
            }
            _ if matches!(source, ConcreteType::Type | ConcreteType::Kind(_))
                && inputs.is_none() =>
            {
                Ok(SourceShape::Evidence(origin.clone()))
            }
            Origin::Parameters(_) | Origin::Projected(_) if inputs.is_none() => {
                if self.declarations.contains_metadata(source)? {
                    Ok(SourceShape::Parameter(
                        self.module.source_identity(runtime),
                        origin.clone(),
                    ))
                } else {
                    Ok(SourceShape::Runtime(self.module.source_identity(runtime)))
                }
            }
            _ if !self.declarations.contains_metadata(source)? => {
                Ok(SourceShape::Runtime(self.module.source_identity(runtime)))
            }
            _ => Err(error(
                "normal return metadata field requires proven frontend value graph",
            )),
        }
    }
}
