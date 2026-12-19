use super::*;
use crate::core_ir::{Module, PayloadFunctions, ResourceKind, Type, TypeId, Variant};

/// Owns one module and its caches together. Cached TypeIds and FunctionIds
/// belong to that module. Failed resolution/layout/cleanup is transactional.
pub struct ConcreteTypes {
    pub(super) declarations: TypeDeclarations,
    module: Module,
    pub(super) types: HashMap<ConcreteType, TypeId>,
    pub(super) callbacks: HashMap<ConcreteType, PayloadFunctions>,
    pub(super) expanding: Vec<(ConcreteType, SourceType)>,
    next_expansion: usize,
}
impl ConcreteTypes {
    pub fn new(declarations: TypeDeclarations) -> Self {
        Self {
            declarations,
            module: Module::default(),
            types: HashMap::new(),
            callbacks: HashMap::new(),
            expanding: vec![],
            next_expansion: 0,
        }
    }
    pub fn nominal_types(&self) -> HashMap<TypeId, NominalId> {
        self.types
            .iter()
            .filter_map(|(t, id)| match t {
                ConcreteType::Nominal(n, _) => Some((*id, *n)),
                _ => None,
            })
            .collect()
    }
    pub fn type_id(&self, source: &ConcreteType) -> Option<TypeId> {
        self.types.get(source).copied()
    }
    pub fn process_result(&mut self, ty: TypeId) -> TypeId {
        self.module.process_result(ty)
    }
    pub fn module(&self) -> &Module {
        &self.module
    }
    /// Hand the prepared type/callback module to SSA generation. Consuming the
    /// interner prevents later mutation from invalidating its ID caches.
    pub fn into_module(self) -> Module {
        self.module
    }
    pub fn intern(&mut self, source: &ConcreteType) -> Result<TypeId> {
        if let Some(id) = self.types.get(source) {
            return Ok(*id);
        }
        // Failed nominal expansion may replace an in-progress placeholder in
        // place, so rollback must restore both the module and the type cache.
        let old_module = self.module.clone();
        let old_types = self.types.clone();
        let result = self.intern_inner(source).and_then(|ty| {
            crate::core_ir::verify(&self.module).map_err(|e| type_error(e.to_string()))?;
            Ok(ty)
        });
        if result.is_err() {
            self.module = old_module;
            self.types = old_types;
        }
        result
    }
    fn intern_inner(&mut self, source: &ConcreteType) -> Result<TypeId> {
        self.intern_symbolic(source, None)
    }
    fn intern_symbolic(
        &mut self,
        source: &ConcreteType,
        symbolic: Option<SourceType>,
    ) -> Result<TypeId> {
        let mut work = vec![(source, symbolic, false)];
        while let Some((ty, symbolic, ready)) = work.pop() {
            if self.types.contains_key(ty) {
                continue;
            }
            let children: &[ConcreteType] = match ty {
                ConcreteType::Tuple(xs) | ConcreteType::Nominal(_, xs) => xs,
                ConcreteType::Array(x, _)
                | ConcreteType::Rc(x)
                | ConcreteType::LeakBox(x)
                | ConcreteType::OwnedSlots(x)
                | ConcreteType::DeviceOwner(x)
                | ConcreteType::SharedView(x)
                | ConcreteType::DeviceView(x) => std::slice::from_ref(x),
                _ => &[],
            };
            if !ready && !children.is_empty() {
                let symbolic_children = match &symbolic {
                    Some(SourceType::Tuple(xs) | SourceType::Named(_, xs)) => xs.clone(),
                    Some(SourceType::Array(x, _)) => vec![*x.clone()],
                    _ => vec![],
                };
                work.push((ty, symbolic, true));
                work.extend(
                    children
                        .iter()
                        .enumerate()
                        .rev()
                        .filter(|(_, t)| {
                            !matches!(
                                t,
                                ConcreteType::Constructor(_)
                                    | ConcreteType::Type
                                    | ConcreteType::Kind(_)
                            )
                        })
                        .map(|(i, t)| (t, symbolic_children.get(i).cloned(), false)),
                );
            } else {
                self.intern_guarded(ty, symbolic)?;
            }
        }
        Ok(self.types[source])
    }
    fn intern_guarded(
        &mut self,
        source: &ConcreteType,
        symbolic: Option<SourceType>,
    ) -> Result<TypeId> {
        if let Some(id) = self.types.get(source) {
            return Ok(*id);
        }
        let ConcreteType::Nominal(id, args) = source else {
            return self.intern_expanded(source);
        };
        let mut symbolic = match symbolic {
            Some(value @ SourceType::Named(_, _)) => value,
            _ => {
                let root = self.next_expansion;
                self.next_expansion += 1;
                SourceType::Named(
                    self.declarations.identity(*id)?.qualified(),
                    args.iter()
                        .enumerate()
                        .map(|(i, _)| SourceType::Named(format!("@parameter.{root}.{i}"), vec![]))
                        .collect(),
                )
            }
        };
        if !self
            .expanding
            .iter()
            .any(|(old, _)| matches!(old,ConcreteType::Nominal(previous,_) if previous==id))
        {
            let root = self.next_expansion;
            self.next_expansion += 1;
            if let SourceType::Named(_, args) = &mut symbolic {
                for (i, arg) in args.iter_mut().enumerate() {
                    if !symbolic_has_parameter(arg) {
                        *arg = SourceType::Named(format!("@parameter.{root}.{i}"), vec![]);
                    }
                }
            }
        }
        let SourceType::Named(_, current) = &symbolic else {
            unreachable!()
        };
        if self.expanding.iter().any(|(old, prior)| {
            let (ConcreteType::Nominal(previous, _), SourceType::Named(_, prior)) = (old, prior)
            else {
                unreachable!()
            };
            previous == id
                && prior != current
                && prior.len() == current.len()
                && prior
                    .iter()
                    .zip(current)
                    .all(|(a, b)| symbolic_embeds(a, b))
        }) {
            return Err(type_error("non-finite concrete nominal expansion"));
        }
        self.expanding.push((source.clone(), symbolic));
        let result = self.intern_expanded(source);
        self.expanding.pop();
        result
    }
    fn intern_expanded(&mut self, source: &ConcreteType) -> Result<TypeId> {
        if let Some(id) = self.types.get(source) {
            return Ok(*id);
        }
        let core = match source {
            ConcreteType::Constructor(_) => {
                return Err(type_error("type constructor has no runtime operand"));
            }
            ConcreteType::Type | ConcreteType::Kind(_) => {
                return Err(type_error("compile-time Type has no runtime TypeId"));
            }
            ConcreteType::Never => Type::Never,
            ConcreteType::Unit => Type::Unit,
            ConcreteType::Scalar(n) => match n.as_str() {
                "bool" => Type::Bool,
                "i32" => Type::I32,
                "i64" => Type::I64,
                "u32" => Type::U32,
                "u64" => Type::U64,
                "u8" => Type::U8,
                "f32" => Type::F32,
                "StaticBytes" => Type::StaticBytes,
                "FileDescriptor" => Type::FileDescriptor,
                "StandardDescriptor" => Type::StandardDescriptor,
                _ => {
                    return Err(type_error(format!(
                        "artifact/IO scalar `{n}` has no connected core contract"
                    )));
                }
            },
            ConcreteType::Tuple(ts) => Type::Tuple(
                ts.iter()
                    .filter(|t| !matches!(t, ConcreteType::Type | ConcreteType::Kind(_)))
                    .map(|t| self.intern_inner(t))
                    .collect::<Result<_>>()?,
            ),
            ConcreteType::Array(e, n) => Type::Resource {
                kind: match n {
                    Some(n) if *n >= 0 => ResourceKind::Array {
                        length: *n as usize,
                    },
                    Some(_) => return Err(type_error("negative array length")),
                    None => ResourceKind::ArrayVl,
                },
                arguments: vec![self.intern_inner(e)?],
            },
            ConcreteType::Rc(payload) => Type::Resource {
                kind: ResourceKind::Rc { name: "Rc".into() },
                arguments: vec![self.intern_inner(payload)?],
            },
            ConcreteType::SharedView(element) => Type::Resource {
                kind: ResourceKind::SharedView,
                arguments: vec![self.intern(element)?],
            },
            ConcreteType::DeviceView(element) => Type::Resource {
                kind: ResourceKind::DeviceView,
                arguments: vec![self.intern(element)?],
            },
            ConcreteType::OwnedSlots(element) => {
                if self.declarations.contains_metadata(element)? {
                    return Err(type_error(
                        "OwnedSlots element metadata requires a proved storage evidence graph",
                    ));
                }
                Type::Resource {
                    kind: ResourceKind::OwnedSlots,
                    arguments: vec![self.intern_inner(element)?],
                }
            }
            ConcreteType::DeviceOwner(element) => {
                if !matches!(element.as_ref(), ConcreteType::Scalar(n) if matches!(n.as_str(), "i32" | "i64" | "u32" | "u64" | "f32" | "u8"))
                {
                    return Err(type_error("device owner requires a scalar element"));
                }
                Type::Resource {
                    kind: ResourceKind::ArrayVlPtx,
                    arguments: vec![self.intern_inner(element)?],
                }
            }
            ConcreteType::LeakBox(payload) => Type::LeakBox {
                payload: self.intern_inner(payload)?,
            },
            ConcreteType::Nominal(id, arguments) => {
                if id.registry != self.declarations.registry {
                    return Err(type_error("foreign nominal ID"));
                }
                let declaration = self
                    .declarations
                    .declarations
                    .get(id.index)
                    .cloned()
                    .ok_or_else(|| type_error("foreign nominal ID"))?;
                if arguments.len() != declaration.parameters
                    && !(arguments.is_empty() && matches!(declaration.body, NominalBody::Struct(_)))
                {
                    return Err(type_error("concrete type argument count"));
                }
                // Existing source accepts a bare struct with unused kind
                // parameters and concrete fields. Preserve that instance. An
                // actual argument-bearing specialization still needs a retained
                // parameter/field substitution contract; do not invent one.
                if !arguments.is_empty() && matches!(declaration.body, NominalBody::Struct(_)) {
                    return Err(type_error(
                        "generic struct specialization remains unconnected",
                    ));
                }
                let arguments = arguments
                    .iter()
                    .filter(|t| {
                        !matches!(
                            t,
                            ConcreteType::Constructor(_)
                                | ConcreteType::Type
                                | ConcreteType::Kind(_)
                        )
                    })
                    .map(|t| self.intern_inner(t))
                    .collect::<Result<Vec<_>>>()?;
                let mut nominal_name = declaration.identity.qualified();
                // Constructor identities distinguish nominal instances without
                // inventing a runtime operand for an erased kind argument.
                if let ConcreteType::Nominal(_, args) = source {
                    for (index, arg) in args.iter().enumerate() {
                        match arg {
                            ConcreteType::Type => {
                                nominal_name.push_str(&format!("@universe.{index}:0"))
                            }
                            ConcreteType::Kind(FrontendKind::Universe(level)) => {
                                nominal_name.push_str(&format!("@universe.{index}:{level}"))
                            }
                            _ => (),
                        }
                        if let ConcreteType::Constructor(constructor) = arg {
                            let identity = match constructor {
                                TypeConstructor::Nominal(id, _) => id.qualified(),
                                other => other.name().to_owned(),
                            };
                            nominal_name.push_str(&format!("@kind.{index}:{identity}"));
                        }
                    }
                }
                // Reserve this concrete instance before its fields. The temporary
                // unique name cannot alias Unit or an existing structural type.
                let id = TypeId(self.module.types.len());
                self.module.types.push(Type::Struct {
                    name: format!("@pending.{}", id.0),
                    fields: vec![],
                });
                self.types.insert(source.clone(), id);
                let value = match declaration.body {
                    NominalBody::Struct(fields) => Type::Struct {
                        name: nominal_name.clone(),
                        fields: fields
                            .iter()
                            .filter(|(_, f)| {
                                !crate::lowering::source_syntax::is_frontend_type_parameter(f)
                            })
                            .map(|(_, f)| {
                                let ty = self.declarations.resolve(
                                    &self.declarations.parse_member_type(
                                        f,
                                        &declaration.identity,
                                        None,
                                    )?,
                                )?;
                                self.intern_inner(&ty)
                            })
                            .collect::<Result<_>>()?,
                    },
                    NominalBody::Adt(variants) => Type::Adt {
                        name: nominal_name.clone(),
                        arguments,
                        variants: variants
                            .iter()
                            .map(|variant| {
                                let parameters = &variant.parameters;
                                let ConcreteType::Nominal(_, concrete_arguments) = source else {
                                    unreachable!()
                                };
                                if parameters.len() != concrete_arguments.len() {
                                    return Err(type_error("constructor type parameter count"));
                                }
                                let substitutions = parameters
                                    .iter()
                                    .map(|p| {
                                        p.clone().ok_or_else(|| {
                                            type_error("unnamed constructor type parameter")
                                        })
                                    })
                                    .collect::<Result<Vec<_>>>()?
                                    .into_iter()
                                    .zip(concrete_arguments.iter().cloned())
                                    .collect();
                                let SourceType::Named(_, symbolic_arguments) =
                                    &self.expanding.last().unwrap().1
                                else {
                                    unreachable!()
                                };
                                let symbolic_substitutions: HashMap<_, _> = parameters
                                    .iter()
                                    .map(|p| p.clone().unwrap())
                                    .zip(symbolic_arguments.iter().cloned())
                                    .collect();
                                let fields = variant
                                    .fields
                                    .iter()
                                    .map(|f| {
                                        let source = self.declarations.parse_member_type(
                                            f,
                                            &declaration.identity,
                                            variant.span,
                                        )?;
                                        let ty = self
                                            .declarations
                                            .resolve_with(&source, &substitutions)?;
                                        let symbolic = self
                                            .declarations
                                            .symbolic_type(&source, &symbolic_substitutions)?;
                                        self.intern_symbolic(&ty, Some(symbolic))
                                    })
                                    .collect::<Result<_>>()?;
                                Ok(Variant {
                                    name: variant.name.clone(),
                                    fields,
                                })
                            })
                            .collect::<Result<_>>()?,
                    },
                };
                if declaration.legacy_rc {
                    // A modifier wraps its nominal value in an owned Rc; it must
                    // not be confused with the ordinary ADT's shell lifetime.
                    let payload = TypeId(self.module.types.len());
                    self.module.types.push(match value {
                        Type::Struct { fields, .. } => Type::Struct {
                            name: format!("{nominal_name}::$payload"),
                            fields,
                        },
                        Type::Adt {
                            arguments,
                            variants,
                            ..
                        } => Type::Adt {
                            name: format!("{nominal_name}::$payload"),
                            arguments,
                            variants,
                        },
                        _ => unreachable!(),
                    });
                    self.module.types[id.0] = Type::Resource {
                        kind: ResourceKind::Rc { name: nominal_name },
                        arguments: vec![payload],
                    };
                } else {
                    self.module.types[id.0] = value;
                }
                return Ok(id);
            }
        };
        let id = self.module.intern_type(core);
        self.types.insert(source.clone(), id);
        Ok(id)
    }
    pub fn payload_functions(&mut self, source: &ConcreteType) -> Result<PayloadFunctions> {
        if let Some(functions) = self.callbacks.get(source) {
            return Ok(*functions);
        }
        let old_module = self.module.clone();
        let old_types = self.types.clone();
        let result = self
            .intern(source)
            .and_then(|ty| {
                self.module
                    .owned_payload_functions(ty)
                    .map_err(|e| type_error(e.to_string()))
            })
            .and_then(|functions| {
                crate::core_ir::verify_owned(&self.module)
                    .map_err(|e| type_error(e.to_string()))?;
                Ok(functions)
            });
        match result {
            Ok(functions) => {
                self.callbacks.insert(source.clone(), functions);
                Ok(functions)
            }
            Err(e) => {
                self.module = old_module;
                self.types = old_types;
                Err(e)
            }
        }
    }
}
