use super::*;

/// Embedding over symbolic substitutions, rather than coincidentally equal
/// concrete leaves. Constant resets can enlarge an actual type once and still
/// close a finite graph; only retained parameter provenance proves growth.
pub fn symbolic_has_parameter(ty: &SourceType) -> bool {
    match ty {
        SourceType::Named(name, args) => {
            name.starts_with("@parameter.")
                || name.starts_with("@function.parameter.")
                || args.iter().any(symbolic_has_parameter)
        }
        SourceType::Tuple(xs) => xs.iter().any(symbolic_has_parameter),
        SourceType::Array(x, _) => symbolic_has_parameter(x),
        _ => false,
    }
}

pub fn symbolic_embeds(old: &SourceType, new: &SourceType) -> bool {
    use SourceType as T;
    if old == new {
        return true;
    }
    let children: &[SourceType] = match new {
        T::Tuple(xs) | T::Named(_, xs) => xs,
        T::Array(x, _) => std::slice::from_ref(x),
        _ => &[],
    };
    if children.iter().any(|child| symbolic_embeds(old, child)) {
        return true;
    }
    match (old, new) {
        (T::Tuple(xs), T::Tuple(ys)) => {
            xs.len() == ys.len() && xs.iter().zip(ys).all(|(x, y)| symbolic_embeds(x, y))
        }
        (T::Named(a, xs), T::Named(b, ys)) => {
            a == b && xs.len() == ys.len() && xs.iter().zip(ys).all(|(x, y)| symbolic_embeds(x, y))
        }
        (T::Array(x, n), T::Array(y, m)) => n == m && symbolic_embeds(x, y),
        _ => false,
    }
}

impl TypeDeclarations {
    pub(in crate::lowering) fn constructor_kind(
        &self,
        constructor: &TypeConstructor,
    ) -> Result<FrontendKind> {
        match constructor {
            TypeConstructor::Rc | TypeConstructor::LeakBox => Ok(FrontendKind::unary()),
            TypeConstructor::Nominal(identity, _) => {
                let id = self.nominal_identity(identity)?;
                self.declarations[id.index]
                    .constructor_kind
                    .clone()
                    .filter(|kind| kind.arity() > 0)
                    .ok_or_else(|| type_error("unsupported nominal constructor kind"))
            }
        }
    }

    pub(super) fn validate_constructor(&self, constructor: &TypeConstructor) -> Result<()> {
        if let TypeConstructor::Nominal(identity, _) = constructor {
            let id = self.nominal_identity(identity)?;
            if !self.declarations[id.index]
                .constructor_kind
                .as_ref()
                .is_some_and(|kind| kind.arity() > 0)
            {
                return Err(type_error(
                    "nominal constructor requires a supported declared arrow kind",
                ));
            }
        }
        Ok(())
    }

    pub fn symbolic_type(
        &self,
        source: &SourceType,
        substitutions: &HashMap<String, SourceType>,
    ) -> Result<SourceType> {
        Ok(match source {
            SourceType::Named(name, args) => {
                if args.is_empty()
                    && let Some(value) = substitutions.get(name)
                {
                    return Ok(value.clone());
                }
                let name = match self.names.get(name) {
                    Some(id) => self.identity(*id)?.qualified(),
                    None => name.clone(),
                };
                SourceType::Named(
                    name,
                    args.iter()
                        .map(|t| self.symbolic_type(t, substitutions))
                        .collect::<Result<_>>()?,
                )
            }
            SourceType::Tuple(xs) => SourceType::Tuple(
                xs.iter()
                    .map(|t| self.symbolic_type(t, substitutions))
                    .collect::<Result<_>>()?,
            ),
            SourceType::Array(x, n) => {
                SourceType::Array(Box::new(self.symbolic_type(x, substitutions)?), *n)
            }
            other => other.clone(),
        })
    }

    pub fn symbolic_checked(
        &self,
        source: &ResolvedSourceType,
        substitutions: &HashMap<String, SourceType>,
    ) -> Result<SourceType> {
        use ResolvedSourceType as R;
        Ok(match source {
            R::Parameter(name, args) if args.is_empty() => substitutions
                .get(name)
                .cloned()
                .ok_or_else(|| type_error("missing symbolic parameter"))?,
            R::Parameter(name, args) => {
                let constructor = substitutions
                    .get(name)
                    .ok_or_else(|| type_error("missing symbolic constructor parameter"))?;
                let arguments = args
                    .iter()
                    .map(|t| self.symbolic_checked(t, substitutions))
                    .collect::<Result<Vec<_>>>()?;
                match constructor {
                    SourceType::Constructor(identity) => {
                        SourceType::Named(identity.name().into(), arguments)
                    }
                    SourceType::Named(name, empty) if empty.is_empty() => {
                        SourceType::Named(name.clone(), arguments)
                    }
                    _ => return Err(type_error("symbolic constructor kind/arity mismatch")),
                }
            }
            R::Nominal(id, args) => SourceType::Named(
                self.identity(*id)?.qualified(),
                args.iter()
                    .map(|t| self.symbolic_checked(t, substitutions))
                    .collect::<Result<_>>()?,
            ),
            R::Tuple(xs) => SourceType::Tuple(
                xs.iter()
                    .map(|t| self.symbolic_checked(t, substitutions))
                    .collect::<Result<_>>()?,
            ),
            R::Array(x, n) => {
                SourceType::Array(Box::new(self.symbolic_checked(x, substitutions)?), *n)
            }
            R::OwnedSlots(x) | R::Rc(x) | R::LeakBox(x) | R::DeviceOwner(x) => SourceType::Named(
                match source {
                    R::OwnedSlots(_) => "OwnedSlots",
                    R::Rc(_) => "Rc",
                    R::LeakBox(_) => "LeakBox",
                    _ => "ArrayVLPTX",
                }
                .into(),
                vec![self.symbolic_checked(x, substitutions)?],
            ),
            R::Kind(arity) => SourceType::Kind(arity.clone()),
            R::Constructor(identity) => SourceType::Constructor(identity.clone()),
            R::Type => SourceType::Type,
            R::Never => SourceType::Never,
            R::Unit => SourceType::Unit,
            R::Scalar(name) => SourceType::Scalar(name.clone()),
            _ => return Err(type_error("non-runtime symbolic argument")),
        })
    }
}
