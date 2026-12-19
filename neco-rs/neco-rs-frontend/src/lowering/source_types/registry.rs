//! Build the compilation-local nominal declaration registry.
use super::super::{checked_source, declarations, source_syntax, ungroup};
use super::*;

fn kind_arity(kind: &Term) -> Result<usize> {
    let kind = frontend_kind(kind)?;
    let mut result = &kind;
    while let FrontendKind::Arrow(_, next) = result {
        result = next;
    }
    if *result != FrontendKind::Universe(0) {
        return Err(type_error("nominal kind must end in Type[0]"));
    }
    Ok(kind.arity())
}

impl TypeDeclarations {
    pub fn collect(symbols: &SymbolTable<'_>) -> Result<Self> {
        // Use the existing declaration validators, including duplicates and kind
        // annotations, rather than broadening accepted source syntax.
        let constructors = declarations::collect_constructors(symbols)?;
        let structs = declarations::collect_structs(symbols)?;
        let mut aliases = declarations::collect_builtin_aliases(symbols)?;
        for (identity, builtin) in symbols.builtin_identities() {
            aliases.insert(
                identity.qualified(),
                if builtin.builtin_name == "never" {
                    "@builtin:never".into()
                } else {
                    builtin.builtin_name.clone()
                },
            );
        }
        let mut result = Self {
            diagnostic_sources: symbols.diagnostic_sources.clone(),
            aliases,
            ..Self::default()
        };
        for (identity, declaration) in symbols.nominal_declarations() {
            let (parameters, legacy_rc, body, pattern_slots, implicit_pattern_prefixes) =
                match declaration {
                    DeclarationRef::Struct(d) => {
                        let signature = &structs[&symbols.nominal_key(&identity)];
                        (
                            kind_arity(&d.ty)?,
                            signature.is_rc,
                            NominalBody::Struct(
                                signature
                                    .fields
                                    .iter()
                                    .map(|f| (f.name.clone(), f.ty.clone()))
                                    .collect(),
                            ),
                            vec![],
                            vec![],
                        )
                    }
                    DeclarationRef::Type(d) => {
                        let mut variants = Vec::new();
                        let mut pattern_slots = Vec::new();
                        let mut implicit_pattern_prefixes = Vec::new();
                        for c in &d.constructors {
                            let signature = &constructors[&declarations::constructor_key(
                                &symbols.nominal_key(&identity),
                                &c.name.name,
                            )];
                            let mut parameters = Vec::new();
                            let mut fields = Vec::new();
                            let mut slots = Vec::new();
                            for p in &signature.parameters {
                                if source_syntax::is_frontend_type_parameter(&p.ty) {
                                    parameters.push(p.name.clone());
                                    slots.push(None);
                                } else {
                                    slots.push(Some(fields.len()));
                                    fields.push(p.ty.clone());
                                }
                            }
                            // Only leading, named Type[0] parameters repeated unchanged
                            // in the family result can be inferred from a scrutinee.
                            // Runtime payloads and nonuniform/existential binders stay explicit.
                            let prefix = signature
                                .parameters
                                .iter()
                                .take_while(|p| {
                                    p.name.is_some()
                                        && matches!(
                                            frontend_kind(&p.ty),
                                            Ok(FrontendKind::Universe(0))
                                        )
                                })
                                .count();
                            let mut result = ungroup(&c.ty);
                            while let Term::Arrow(a) = result {
                                result = ungroup(&a.result);
                            }
                            let uniform = match result {
                                Term::Application { arguments, .. } => {
                                    prefix == kind_arity(&d.ty)?
                                        && arguments.len() == prefix
                                        && arguments.iter().zip(&signature.parameters).all(
                                            |(arg, p)| {
                                                matches!(ungroup(arg), Term::Path(path)
                                                    if path.token_keyword_package.is_none()
                                                        && path.segments.len() == 1
                                                        && Some(&path.segments[0].lexeme) == p.name.as_ref())
                                            },
                                        )
                                }
                                _ => false,
                            };
                            implicit_pattern_prefixes.push(if uniform { prefix } else { 0 });
                            variants.push(NominalVariant {
                                name: c.name.name.clone(),
                                span: signature.span,
                                parameters,
                                fields,
                            });
                            pattern_slots.push(slots);
                        }
                        (
                            kind_arity(&d.ty)?,
                            d.modifier.as_deref() == Some("rc"),
                            NominalBody::Adt(variants),
                            pattern_slots,
                            implicit_pattern_prefixes,
                        )
                    }
                    _ => unreachable!("nominal iterator"),
                };
            let id = NominalId {
                registry: result.registry,
                index: result.declarations.len(),
            };
            if result
                .names
                .insert(symbols.nominal_key(&identity), id)
                .is_some()
            {
                return Err(type_error(format!(
                    "duplicate nominal declaration `{}`",
                    identity.name
                )));
            }
            result.names.insert(identity.qualified(), id);
            result.declarations.push(NominalDeclaration {
                constructor_kind: match declaration {
                    DeclarationRef::Struct(d) => frontend_kind(&d.ty).ok(),
                    DeclarationRef::Type(d) => frontend_kind(&d.ty).ok(),
                    _ => None,
                },
                runtime_name: symbols.nominal_key(&identity),
                identity,
                parameters,
                legacy_rc,
                body,
                pattern_slots,
                implicit_pattern_prefixes,
            });
        }
        Ok(result)
    }
}

impl TypeDeclarations {
    pub fn nominal_identity(&self, identity: &DeclarationIdentity) -> Result<NominalId> {
        let id = *self
            .names
            .get(&identity.qualified())
            .ok_or_else(|| type_error("unknown nominal identity"))?;
        if self.identity(id)? != identity {
            return Err(type_error("foreign nominal declaration"));
        }
        Ok(id)
    }
    pub fn identity(&self, id: NominalId) -> Result<&DeclarationIdentity> {
        if id.registry != self.registry {
            return Err(type_error("foreign nominal ID"));
        }
        Ok(&self
            .declarations
            .get(id.index)
            .ok_or_else(|| type_error("unknown nominal ID"))?
            .identity)
    }
    pub fn struct_field_index(&self, id: NominalId, name: &str) -> Result<usize> {
        self.identity(id)?;
        let NominalBody::Struct(fields) = &self.declarations[id.index].body else {
            return Err(type_error("field requires a struct"));
        };
        fields
            .iter()
            .position(|(n, _)| n == name)
            .ok_or_else(|| type_error("unknown struct field"))
    }
    /// Source fields retain metadata even though the runtime nominal layout
    /// erases those fields. Field indices are always source indices here.
    pub fn struct_fields(&self, id: NominalId) -> Result<Vec<(String, SourceType)>> {
        let identity = self.identity(id)?;
        let NominalBody::Struct(fields) = &self.declarations[id.index].body else {
            return Err(type_error("field requires a struct"));
        };
        fields
            .iter()
            .map(|(n, t)| Ok((n.clone(), self.parse_member_type(t, identity, None)?)))
            .collect()
    }
    pub fn contains_metadata(&self, ty: &ConcreteType) -> Result<bool> {
        fn visit(
            d: &TypeDeclarations,
            ty: &ConcreteType,
            seen: &mut std::collections::HashSet<ConcreteType>,
        ) -> Result<bool> {
            if !seen.insert(ty.clone()) {
                return Ok(false);
            }
            match ty {
                ConcreteType::Type | ConcreteType::Kind(_) => return Ok(true),
                ConcreteType::OwnedSlots(payload)
                | ConcreteType::Rc(payload)
                | ConcreteType::Array(payload, _) => {
                    return visit(d, payload, seen);
                }
                ConcreteType::Tuple(fields) => {
                    for field in fields {
                        if visit(d, field, seen)? {
                            return Ok(true);
                        }
                    }
                }
                ConcreteType::Nominal(id, arguments) => {
                    let identity = d.identity(*id)?;
                    match &d.declarations[id.index].body {
                        NominalBody::Struct(_) => {
                            for (_, field) in d.struct_fields(*id)? {
                                if visit(d, &d.resolve(&field)?, seen)? {
                                    return Ok(true);
                                }
                            }
                        }
                        NominalBody::Adt(variants) => {
                            for variant in variants {
                                let substitutions = variant
                                    .parameters
                                    .iter()
                                    .filter_map(Clone::clone)
                                    .zip(arguments.iter().cloned())
                                    .collect();
                                for field in &variant.fields {
                                    let ty = d.resolve_with(
                                        &d.parse_member_type(field, identity, variant.span)?,
                                        &substitutions,
                                    )?;
                                    if visit(d, &ty, seen)? {
                                        return Ok(true);
                                    }
                                }
                            }
                        }
                    }
                }
                _ => (),
            }
            Ok(false)
        }
        visit(self, ty, &mut std::collections::HashSet::new())
    }
    #[cfg(test)]
    pub fn variant_index(&self, id: NominalId, name: &str) -> Result<usize> {
        self.identity(id)?;
        let NominalBody::Adt(variants) = &self.declarations[id.index].body else {
            return Err(type_error("variant requires an ADT"));
        };
        variants
            .iter()
            .position(|variant| variant.name == name)
            .ok_or_else(|| type_error("unknown ADT variant"))
    }
    pub fn variant_fields(
        &self,
        id: NominalId,
        arguments: &[ConcreteType],
        variant: usize,
    ) -> Result<Vec<ConcreteType>> {
        let identity = self.identity(id)?;
        let NominalBody::Adt(variants) = &self.declarations[id.index].body else {
            return Err(type_error("variant requires an ADT"));
        };
        let variant = variants
            .get(variant)
            .ok_or_else(|| type_error("unknown constructor variant"))?;
        if variant.parameters.len() != arguments.len() {
            return Err(type_error("variant type argument arity"));
        }
        let substitutions = variant
            .parameters
            .iter()
            .filter_map(Clone::clone)
            .zip(arguments.iter().cloned())
            .collect();
        variant
            .fields
            .iter()
            .map(|t| {
                self.resolve_with(
                    &self.parse_member_type(t, identity, variant.span)?,
                    &substitutions,
                )
            })
            .collect()
    }
    /// Source pattern positions include compile-time Type binders. Only Some
    /// indices correspond to runtime fields in the core variant tuple.
    pub fn pattern_slots(&self, id: NominalId, variant: usize) -> Result<&[Option<usize>]> {
        self.identity(id)?;
        self.declarations[id.index]
            .pattern_slots
            .get(variant)
            .map(Vec::as_slice)
            .ok_or_else(|| type_error("unknown constructor variant"))
    }
    /// Canonical runtime pattern, retaining a slot for each erased uniform
    /// parameter. No runtime field or value is inferred or introduced.
    pub fn normalize_pattern(
        &self,
        pattern: &neco_rs_parser::Pattern,
    ) -> Result<neco_rs_parser::Pattern> {
        use neco_rs_parser::Pattern as P;
        Ok(match pattern {
            P::Constructor { path, subpatterns } => {
                let key = path
                    .segments
                    .iter()
                    .map(|s| s.lexeme.as_str())
                    .collect::<Vec<_>>()
                    .join("::");
                let (identity, variant) = self.constructor_identity(&key)?;
                let id = self
                    .names
                    .get(&identity.qualified())
                    .ok_or_else(|| type_error("unknown pattern identity"))?;
                let declaration = &self.declarations[id.index];
                let arity = declaration.pattern_slots[variant].len();
                let prefix = declaration.implicit_pattern_prefixes[variant];
                let mut fields = Vec::new();
                if prefix > 0 && subpatterns.len() == arity - prefix {
                    fields.resize(prefix, P::Wildcard);
                } else if subpatterns.len() != arity {
                    return Err(type_error("constructor pattern arity"));
                }
                fields.extend(
                    subpatterns
                        .iter()
                        .map(|p| self.normalize_pattern(p))
                        .collect::<Result<Vec<_>>>()?,
                );
                P::Constructor {
                    path: path.clone(),
                    subpatterns: fields,
                }
            }
            P::Tuple(fields) => P::Tuple(
                fields
                    .iter()
                    .map(|p| self.normalize_pattern(p))
                    .collect::<Result<_>>()?,
            ),
            P::Struct { path, fields } => P::Struct {
                path: path.clone(),
                fields: fields
                    .iter()
                    .map(|(n, p)| Ok((n.clone(), self.normalize_pattern(p)?)))
                    .collect::<Result<_>>()?,
            },
            _ => pattern.clone(),
        })
    }
    pub fn resolve_pattern(
        &self,
        pattern: &neco_rs_parser::Pattern,
    ) -> Result<checked_source::ResolvedPattern> {
        use checked_source::ResolvedPattern as P;
        let pattern = self.normalize_pattern(pattern)?;
        Ok(match &pattern {
            neco_rs_parser::Pattern::Tuple(fields) => P::Product {
                fields: fields
                    .iter()
                    .map(|p| self.resolve_pattern(p))
                    .collect::<Result<_>>()?,
                names: vec![],
            },
            neco_rs_parser::Pattern::Struct { path, fields } => {
                let key = path
                    .segments
                    .iter()
                    .map(|s| s.lexeme.as_str())
                    .collect::<Vec<_>>()
                    .join("::");
                let id = self
                    .names
                    .get(&key)
                    .ok_or_else(|| type_error("unknown struct pattern"))?;
                let NominalBody::Struct(signature) = &self.declarations[id.index].body else {
                    return Err(type_error("struct pattern requires struct"));
                };
                P::Product {
                    fields: signature
                        .iter()
                        .map(|(name, _)| {
                            self.resolve_pattern(
                                &fields
                                    .iter()
                                    .find(|(n, _)| n == name)
                                    .ok_or_else(|| type_error("missing struct pattern field"))?
                                    .1,
                            )
                        })
                        .collect::<Result<_>>()?,
                    names: signature.iter().map(|(n, _)| n.clone()).collect(),
                }
            }
            neco_rs_parser::Pattern::Wildcard => P::Wildcard,
            neco_rs_parser::Pattern::Bind(name) => P::Binding(name.clone()),
            neco_rs_parser::Pattern::Constructor { path, subpatterns } => {
                let key = path
                    .segments
                    .iter()
                    .map(|s| s.lexeme.as_str())
                    .collect::<Vec<_>>()
                    .join("::");
                let (declaration, variant) = self.constructor_identity(&key)?;
                P::Constructor {
                    declaration,
                    variant,
                    fields: subpatterns
                        .iter()
                        .map(|p| self.resolve_pattern(p))
                        .collect::<Result<_>>()?,
                }
            }
        })
    }
    pub fn constructor_identity(&self, key: &str) -> Result<(DeclarationIdentity, usize)> {
        let (name, variant) = key
            .rsplit_once("::")
            .ok_or_else(|| type_error("invalid constructor key"))?;
        let id = self
            .names
            .get(name)
            .ok_or_else(|| type_error("unknown constructor type"))?;
        let declaration = &self.declarations[id.index];
        let NominalBody::Adt(variants) = &declaration.body else {
            return Err(type_error("constructor requires an ADT"));
        };
        let index = variants
            .iter()
            .position(|v| v.name == variant)
            .ok_or_else(|| type_error("unknown constructor variant"))?;
        Ok((declaration.identity.clone(), index))
    }
}
