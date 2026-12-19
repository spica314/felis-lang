//! Source type resolution with declaration-aware diagnostics.
use super::super::ungroup;
use super::*;

fn kind_display(kind: &FrontendKind) -> String {
    super::super::ownership::type_display::render_kind(kind)
}

fn type_argument_site<'a>(
    site: Option<(&'a DeclarationIdentity, &'a Term)>,
    index: usize,
) -> Option<(&'a DeclarationIdentity, &'a Term)> {
    let (identity, term) = site?;
    let Term::Application { arguments, .. } = ungroup(term) else {
        return None;
    };
    arguments.get(index).map(|term| (identity, term))
}

impl TypeDeclarations {
    pub(super) fn apply_constructor(
        &self,
        constructor: &ConcreteType,
        args: &[ConcreteType],
    ) -> Result<ConcreteType> {
        self.apply_constructor_at(constructor, args, None)
    }
    fn argument_error(
        &self,
        message: &str,
        site: Option<(&DeclarationIdentity, &Term)>,
        expected: Option<String>,
        actual: Option<String>,
        related: Option<&DeclarationIdentity>,
    ) -> Error {
        let error = type_error(message);
        match site {
            Some((identity, term)) => self.diagnostic_sources.error(
                error,
                Some((identity, term.source_span())),
                expected,
                actual,
                related,
            ),
            None => error,
        }
    }
    fn apply_constructor_at(
        &self,
        constructor: &ConcreteType,
        args: &[ConcreteType],
        site: Option<(&DeclarationIdentity, &Term)>,
    ) -> Result<ConcreteType> {
        match (constructor, args) {
            (ConcreteType::Constructor(TypeConstructor::Rc), [payload]) => {
                if self.value_kind(payload)? != FrontendKind::Universe(0) {
                    return Err(type_error("Rc payload kind mismatch"));
                }
                Ok(ConcreteType::Rc(Box::new(payload.clone())))
            }
            (ConcreteType::Constructor(TypeConstructor::LeakBox), [payload]) => {
                if self.value_kind(payload)? != FrontendKind::Universe(0) {
                    return Err(type_error("LeakBox payload kind mismatch"));
                }
                Ok(ConcreteType::LeakBox(Box::new(payload.clone())))
            }
            (ConcreteType::Constructor(TypeConstructor::Nominal(identity, _)), arguments) => {
                let id = self.nominal_identity(identity)?;
                let declaration = &self.declarations[id.index];
                let mut kind = declaration
                    .constructor_kind
                    .as_ref()
                    .ok_or_else(|| type_error("unsupported nominal constructor kind"))?;
                for (index, argument) in arguments.iter().enumerate() {
                    let argument_site = type_argument_site(site, index);
                    let FrontendKind::Arrow(domain, result) = kind else {
                        return Err(self.argument_error(
                            "nominal constructor kind/arity mismatch",
                            site,
                            Some(format!("{} type arguments", declaration.parameters)),
                            Some(format!("{} type arguments", arguments.len())),
                            Some(&declaration.identity),
                        ));
                    };
                    let actual = match argument {
                        ConcreteType::Constructor(id) => self.constructor_kind(id)?,
                        ConcreteType::Type => FrontendKind::Universe(1),
                        ConcreteType::Kind(FrontendKind::Universe(level)) => {
                            FrontendKind::successor(*level)?
                        }
                        ConcreteType::Kind(_) => {
                            return Err(self.argument_error(
                                "kind annotation is not a type argument",
                                argument_site,
                                Some(kind_display(domain)),
                                None,
                                Some(&declaration.identity),
                            ));
                        }
                        _ => FrontendKind::Universe(0),
                    };
                    if actual != **domain {
                        return Err(self.argument_error(
                            "nominal constructor argument kind mismatch",
                            argument_site,
                            Some(kind_display(domain)),
                            Some(kind_display(&actual)),
                            Some(&declaration.identity),
                        ));
                    }
                    kind = result;
                }
                if *kind != FrontendKind::Universe(0) {
                    return Err(self.argument_error(
                        "nominal constructor result kind mismatch",
                        site,
                        Some("Type[0]".into()),
                        Some(kind_display(kind)),
                        Some(&declaration.identity),
                    ));
                }
                Ok(ConcreteType::Nominal(id, arguments.to_vec()))
            }
            _ => Err(type_error(
                "type constructor application kind/arity mismatch",
            )),
        }
    }
    /// Resolve kind operands only in domains that declare a constructor kind.
    /// A bare Rc in an ordinary payload position remains an invalid type.
    pub(in crate::lowering) fn normalize_kinds(
        &self,
        source: &SourceType,
        bound: &std::collections::HashSet<String>,
    ) -> SourceType {
        self.normalize_kinds_with(source, bound, &HashMap::new())
    }
    pub(in crate::lowering) fn normalize_kinds_with(
        &self,
        source: &SourceType,
        bound: &std::collections::HashSet<String>,
        kinds: &HashMap<String, FrontendKind>,
    ) -> SourceType {
        match source {
            SourceType::Named(name, arguments) => {
                let mut kind = kinds.get(name).or_else(|| {
                    self.names
                        .get(name)
                        .filter(|_| !bound.contains(name))
                        .and_then(|id| self.declarations[id.index].constructor_kind.as_ref())
                });
                SourceType::Named(
                    name.clone(),
                    arguments
                        .iter()
                        .map(|argument| {
                            let domain = match kind {
                                Some(FrontendKind::Arrow(domain, result)) => {
                                    kind = Some(result);
                                    Some(domain.as_ref())
                                }
                                _ => None,
                            };
                            if matches!(domain, Some(FrontendKind::Arrow(_, _)))
                                && let SourceType::Named(name, args) = argument
                                && args.is_empty()
                                && !bound.contains(name)
                            {
                                let constructor = match name.as_str() {
                                    "Rc" => Some(TypeConstructor::Rc),
                                    "LeakBox" => Some(TypeConstructor::LeakBox),
                                    _ => self.type_constructor(name),
                                };
                                if let Some(constructor) = constructor {
                                    return SourceType::Constructor(constructor);
                                }
                            }
                            self.normalize_kinds_with(argument, bound, kinds)
                        })
                        .collect(),
                )
            }
            SourceType::Tuple(fields) => SourceType::Tuple(
                fields
                    .iter()
                    .map(|f| self.normalize_kinds_with(f, bound, kinds))
                    .collect(),
            ),
            SourceType::Array(element, length) => SourceType::Array(
                Box::new(self.normalize_kinds_with(element, bound, kinds)),
                *length,
            ),
            other => other.clone(),
        }
    }
    pub fn resolve(&self, source: &SourceType) -> Result<ConcreteType> {
        self.resolve_with(source, &HashMap::new())
    }
    /// Aliases denote complete closed types, not the partially applied nominal
    /// forms accepted temporarily while checking generic declarations.
    pub(in crate::lowering) fn validate_closed_alias(
        &self,
        ty: &ConcreteType,
        term: &Term,
        identity: &DeclarationIdentity,
    ) -> Result<()> {
        self.validate_closed_alias_at(ty, Some((identity, term)))
    }
    fn validate_closed_alias_at(
        &self,
        ty: &ConcreteType,
        site: Option<(&DeclarationIdentity, &Term)>,
    ) -> Result<()> {
        match ty {
            ConcreteType::Nominal(id, args) => {
                self.identity(*id)?;
                if args.len() != self.declarations[id.index].parameters {
                    let d = &self.declarations[id.index];
                    return Err(self.argument_error(
                        "type argument count in closed alias",
                        site,
                        Some(format!("{} type arguments", d.parameters)),
                        Some(format!("{} type arguments", args.len())),
                        Some(&d.identity),
                    ));
                }
                for (index, arg) in args.iter().enumerate() {
                    // Higher-kind arguments have already been checked against
                    // the nominal constructor domain by resolve_term.
                    if !matches!(arg, ConcreteType::Constructor(_)) {
                        self.validate_closed_alias_at(arg, type_argument_site(site, index))?;
                    }
                }
            }
            ConcreteType::Tuple(ts) => {
                for (index, t) in ts.iter().enumerate() {
                    let child = site.and_then(|(id, term)| match ungroup(term) {
                        Term::Tuple(fields) => fields.get(index).map(|t| (id, t)),
                        _ => None,
                    });
                    self.validate_closed_alias_at(t, child)?;
                }
            }
            ConcreteType::Array(t, _)
            | ConcreteType::Rc(t)
            | ConcreteType::LeakBox(t)
            | ConcreteType::OwnedSlots(t)
            | ConcreteType::DeviceOwner(t)
            | ConcreteType::SharedView(t)
            | ConcreteType::DeviceView(t) => {
                self.validate_closed_alias_at(t, type_argument_site(site, 0))?
            }
            ConcreteType::Constructor(_) | ConcreteType::Kind(FrontendKind::Arrow(_, _)) => {
                return Err(self.argument_error(
                    "alias requires a complete type, not a type constructor",
                    site,
                    Some("complete type".into()),
                    None,
                    None,
                ));
            }
            ConcreteType::Type
            | ConcreteType::Kind(FrontendKind::Universe(_))
            | ConcreteType::Never
            | ConcreteType::Unit
            | ConcreteType::Scalar(_) => (),
        }
        Ok(())
    }
    pub fn resolve_term(&self, term: &Term) -> Result<ConcreteType> {
        self.resolve(&parse_type(term, &self.aliases)?)
    }
    pub(super) fn parse_member_type(
        &self,
        term: &Term,
        identity: &DeclarationIdentity,
        constructor: Option<Span>,
    ) -> Result<SourceType> {
        parse_type_reporting(term, &self.aliases, &|error, site, expected, _| {
            self.member_type_error(error, identity, constructor, site, expected)
        })
    }

    /// The checker supplies its original alias table and normalized declaration
    /// key. Resolve the key only when the existing member type parse fails.
    pub(in crate::lowering) fn parse_checked_member_type(
        &self,
        term: &Term,
        aliases: &HashMap<String, String>,
        nominal: &str,
        constructor: Option<Span>,
    ) -> Result<SourceType> {
        parse_type_reporting(term, aliases, &|error, site, expected, _| {
            let Some(id) = self.names.get(nominal) else {
                return error;
            };
            self.member_type_error(
                error,
                &self.declarations[id.index].identity,
                constructor,
                site,
                expected,
            )
        })
    }

    fn member_type_error(
        &self,
        error: Error,
        identity: &DeclarationIdentity,
        constructor: Option<Span>,
        site: &Term,
        expected: &str,
    ) -> Error {
        let sources = &self.diagnostic_sources;
        let contract = constructor
            .and_then(|span| sources.label(identity, Some(span), "constructor declared here"));
        let error = sources.error(
            error,
            Some((identity, site.source_span())),
            Some(expected.into()),
            None,
            contract.is_none().then_some(identity),
        );
        match (error, contract) {
            (Error::Diagnostic(mut diagnostic), Some(label)) => {
                diagnostic.related.push(label);
                Error::Diagnostic(diagnostic)
            }
            (error, _) => error,
        }
    }

    pub(super) fn resolve_with(
        &self,
        source: &SourceType,
        substitutions: &HashMap<String, ConcreteType>,
    ) -> Result<ConcreteType> {
        self.resolve_with_at(source, substitutions, None)
    }
    /// Same resolver and evaluation order, with source metadata for a closed
    /// alias target. A missing child span stays unavailable.
    pub(in crate::lowering) fn resolve_alias_target(
        &self,
        term: &Term,
        identity: &DeclarationIdentity,
    ) -> Result<ConcreteType> {
        self.resolve_with_at(
            &parse_type_reporting(term, &self.aliases, &|error, site, expected, kind| {
                if matches!(kind, TypeParseSite::KindArrow) {
                    return error;
                }
                self.diagnostic_sources.error(
                    error,
                    Some((identity, site.source_span())),
                    Some(expected.into()),
                    None,
                    None,
                )
            })?,
            &HashMap::new(),
            Some((identity, term)),
        )
    }
    fn resolve_with_at(
        &self,
        source: &SourceType,
        substitutions: &HashMap<String, ConcreteType>,
        site: Option<(&DeclarationIdentity, &Term)>,
    ) -> Result<ConcreteType> {
        Ok(match source {
            SourceType::Kind(arity) => ConcreteType::Kind(arity.clone()),
            SourceType::Constructor(identity) => {
                self.validate_constructor(identity)?;
                ConcreteType::Constructor(identity.clone())
            }
            SourceType::Unit => ConcreteType::Unit,
            SourceType::Scalar(n) => ConcreteType::Scalar(n.clone()),
            SourceType::Tuple(ts) => ConcreteType::Tuple(
                ts.iter()
                    .enumerate()
                    .map(|(index, t)| {
                        let child = site.and_then(|(id, term)| match ungroup(term) {
                            Term::Tuple(fields) => fields.get(index).map(|t| (id, t)),
                            _ => None,
                        });
                        self.resolve_with_at(t, substitutions, child)
                    })
                    .collect::<Result<_>>()?,
            ),
            SourceType::Array(e, length) => ConcreteType::Array(
                Box::new(self.resolve_with_at(e, substitutions, type_argument_site(site, 0))?),
                *length,
            ),
            SourceType::Named(n, args) => {
                if args.is_empty()
                    && let Some(t) = substitutions.get(n)
                {
                    return Ok(t.clone());
                }
                let substitution_kind = substitutions.get(n).and_then(|ty| match ty {
                    ConcreteType::Constructor(id) => self.constructor_kind(id).ok(),
                    _ => None,
                });
                let mut kind = substitution_kind.as_ref().or_else(|| {
                    self.names
                        .get(n)
                        .and_then(|id| self.declarations[id.index].constructor_kind.as_ref())
                });
                let args = args
                    .iter()
                    .enumerate()
                    .map(|(index, argument)| {
                        let domain = match kind {
                            Some(FrontendKind::Arrow(domain, result)) => {
                                kind = Some(result);
                                Some(domain.as_ref())
                            }
                            _ => None,
                        };
                        if matches!(domain, Some(FrontendKind::Arrow(_, _)))
                            && let SourceType::Named(name, parameters) = argument
                            && parameters.is_empty()
                            && !substitutions.contains_key(name)
                        {
                            let constructor = match name.as_str() {
                                "Rc" => Some(TypeConstructor::Rc),
                                "LeakBox" => Some(TypeConstructor::LeakBox),
                                _ => self.type_constructor(name),
                            };
                            if let Some(constructor) = constructor {
                                return Ok(ConcreteType::Constructor(constructor));
                            }
                        }
                        self.resolve_with_at(
                            argument,
                            substitutions,
                            type_argument_site(site, index),
                        )
                    })
                    .collect::<Result<Vec<_>>>()?;
                if let Some(constructor) = substitutions.get(n) {
                    return self.apply_constructor_at(constructor, &args, site);
                }
                if matches!(
                    n.as_str(),
                    "Rc" | "LeakBox" | "ArrayVLPTX" | "DeviceView" | "SharedView" | "OwnedSlots"
                ) {
                    let [payload] = args.as_slice() else {
                        return Err(self.argument_error(
                            "handle requires one payload",
                            site,
                            Some("1 type arguments".into()),
                            Some(format!("{} type arguments", args.len())),
                            None,
                        ));
                    };
                    let actual = self.value_kind(payload)?;
                    if actual != FrontendKind::Universe(0) {
                        return Err(self.argument_error(
                            "handle payload requires Type[0] kind",
                            type_argument_site(site, 0),
                            Some("Type[0]".into()),
                            Some(kind_display(&actual)),
                            None,
                        ));
                    }
                    if n == "OwnedSlots" {
                        ConcreteType::OwnedSlots(Box::new(payload.clone()))
                    } else if n == "Rc" {
                        ConcreteType::Rc(Box::new(payload.clone()))
                    } else if n == "SharedView" {
                        ConcreteType::SharedView(Box::new(payload.clone()))
                    } else if n == "DeviceView" {
                        ConcreteType::DeviceView(Box::new(payload.clone()))
                    } else if n == "ArrayVLPTX" {
                        ConcreteType::DeviceOwner(Box::new(payload.clone()))
                    } else {
                        ConcreteType::LeakBox(Box::new(payload.clone()))
                    }
                } else {
                    let id = self.names.get(n).copied().ok_or_else(|| {
                        type_error(format!("unknown or unspecialized type `{n}`"))
                    })?;
                    let d = &self.declarations[id.index];
                    if args.len() != d.parameters
                        && !(args.is_empty() && matches!(d.body, NominalBody::Struct(_)))
                    {
                        return Err(self.argument_error(
                            &format!("type argument count for `{}`", d.identity.qualified()),
                            site,
                            Some(format!("{} type arguments", d.parameters)),
                            Some(format!("{} type arguments", args.len())),
                            Some(&d.identity),
                        ));
                    }
                    if !args.is_empty() {
                        self.apply_constructor_at(
                            &ConcreteType::Constructor(TypeConstructor::Nominal(
                                d.identity.clone(),
                                d.runtime_name.clone(),
                            )),
                            &args,
                            site,
                        )?
                    } else {
                        ConcreteType::Nominal(id, args)
                    }
                }
            }
            SourceType::Type => ConcreteType::Type,
            SourceType::Never => ConcreteType::Never,
        })
    }
}
