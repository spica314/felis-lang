use super::*;

fn type_values_are_reads(checked: &CheckedFunction) -> bool {
    checked
        .nodes()
        .iter()
        .enumerate()
        .all(|(i, node)| match checked.node_type(N(i)) {
            ResolvedSourceType::Kind(_) => false,
            ResolvedSourceType::Type => matches!(
                node.kind,
                CheckedNodeKind::Expression(Term::FieldAccess { .. } | Term::Path(_))
            ),
            _ => true,
        })
}

impl<'source> ValidatedSource<'source> {
    fn supports_symbolic_never_inputs(
        &self,
        p: &Prepared,
        interner: &ConcreteTypes,
    ) -> Result<bool> {
        // Ordinary runtime parameters can still have distinct contextual
        // specializations at the entry and back edge (e.g. array evidence).
        if p.key.purpose != Purpose::Value
            || p.signature.target != c::Target::Cpu
            || p.signature.io
            || p.signature.result != Some(ConcreteType::Never)
            || !p.policy.dependent_inputs.is_empty()
            || !p.calls.values().any(|key| {
                key.purpose == p.key.purpose
                    && key.declaration == p.key.declaration
                    && key.arguments == p.key.arguments
            })
            || !type_values_are_reads(&p.checked)
        {
            return Ok(false);
        }
        let declarations = self.type_declarations();
        for ty in &p.signature.parameters {
            if !declarations.contains_metadata(ty)? {
                continue;
            }
            let ConcreteType::Nominal(id, arguments) = ty else {
                return Ok(false);
            };
            if !arguments.is_empty()
                || !interner
                    .type_id(ty)
                    .is_some_and(|id| interner.module().ownership(id) == c::Ownership::Copy)
            {
                return Ok(false);
            }
            let Ok(fields) = declarations.struct_fields(*id) else {
                return Ok(false);
            };
            for (_, field) in fields {
                if !matches!(
                    declarations.resolve(&field)?,
                    ConcreteType::Type | ConcreteType::Scalar(_) | ConcreteType::Unit
                ) {
                    return Ok(false);
                }
            }
        }
        Ok(true)
    }

    /// Resolve reachable bodies and construct their signatures before artifact emission.
    pub(crate) fn lower_kernel_to_ssa(&self, entry: &str) -> Result<(c::Module, c::FunctionId)> {
        let SourceModule { module, entry, .. } = self.prepare_ssa(entry)?.finish(Vec::new())?;
        Ok((module, entry))
    }

    pub(crate) fn prepare_ssa(&self, entry: &str) -> Result<SsaPlan<'_, 'source>> {
        let mut phase = crate::CompilationPhases::new();
        let signature = self.specialize_signature(entry, &[])?;
        let target = signature.target;
        let mut root = Key {
            purpose: if target == c::Target::Cpu
                && signature.parameters.is_empty()
                && signature.result == Some(ConcreteType::Unit)
            {
                Purpose::Entry
            } else {
                Purpose::Value
            },
            declaration: signature.identity.clone(),
            arguments: vec![],
            context: Default::default(),
            bindings: Default::default(),
        };
        let imports: HashMap<_, _> = self
            .imported_values()
            .iter()
            .filter(|_| target == c::Target::Cpu)
            .map(|(name, identity)| (identity.clone(), name.clone()))
            .collect();
        let mut import_types = HashMap::new();
        let mut metadata_imports = HashMap::new();
        for (identity, name) in &imports {
            if target == c::Target::Ptx {
                continue;
            }
            let signature = self.specialize_signature(self.function_key(identity)?, &[])?;
            if let Some(result) = signature.result {
                import_types.insert(name.clone(), result);
            } else {
                metadata_imports.insert(
                    name.clone(),
                    self.resolve_metadata_result(
                        &Key {
                            purpose: Purpose::Value,
                            declaration: identity.clone(),
                            arguments: vec![],
                            context: Default::default(),
                            bindings: Default::default(),
                        },
                        &mut std::collections::HashSet::new(),
                    )?,
                );
            }
        }
        // Each ordered #use creates an actual binding instance. Initializer
        // contexts contain only previous bindings; later bindings are explicit
        // Unknown, so a missing snapshot cannot fall back to another initializer.
        let mut initialized = self
            .imported_values()
            .iter()
            .map(|(n, _)| {
                (
                    n.clone(),
                    crate::lowering::frontend_value::FrontendValue::Unknown,
                )
            })
            .collect::<BTreeMap<_, _>>();
        let mut initialized_bindings = BTreeMap::new();
        let mut import_initializers = vec![];
        if target == c::Target::Cpu {
            for (index, (name, identity)) in self.imported_values().iter().enumerate() {
                import_initializers.push(Key {
                    purpose: Purpose::Value,
                    declaration: identity.clone(),
                    arguments: vec![],
                    context: initialized.clone(),
                    bindings: initialized_bindings.clone(),
                });
                let value = self.initialized_frontend(name, &initialized);
                initialized.insert(name.clone(), value);
                initialized_bindings.insert(
                    name.clone(),
                    format!("#use:{index}:{}", identity.qualified()),
                );
            }
            root.context = initialized;
            root.bindings = initialized_bindings;
        }
        let root_symbols = root
            .arguments
            .iter()
            .enumerate()
            .map(|(i, _)| {
                crate::lowering::source_types::SourceType::Named(
                    format!("@function.parameter.{i}"),
                    vec![],
                )
            })
            .collect::<Vec<_>>();
        let mut pending = vec![(root.clone(), root_symbols, vec![])];
        for key in &import_initializers {
            pending.push((key.clone(), vec![], vec![]));
        }
        let mut next_symbolic_root = 0;
        let mut seen = std::collections::HashSet::new();
        let mut prepared = vec![];
        let mut interner = ConcreteTypes::new(self.type_declarations().clone());
        while let Some((key, mut symbolic_arguments, mut ancestors)) = pending.pop() {
            if !seen.insert(key.clone()) {
                continue;
            }
            if ancestors.iter().any(
                |(prior, _): &(Key, Vec<crate::lowering::source_types::SourceType>)| {
                    prior.declaration == key.declaration
                        && prior.purpose == key.purpose
                        && prior.context != key.context
                        && prior.context.keys().eq(key.context.keys())
                        && prior.context.iter().all(|(name, old)| {
                            prior.bindings.get(name) == key.bindings.get(name)
                                && old.embeds(&key.context[name])
                        })
                },
            ) {
                return Err(error(
                    "non-finite contextual frontend evidence specialization",
                ));
            }
            if !ancestors.iter().any(
                |(prior, _): &(Key, Vec<crate::lowering::source_types::SourceType>)| {
                    prior.declaration == key.declaration && prior.purpose == key.purpose
                },
            ) {
                let root = next_symbolic_root;
                next_symbolic_root += 1;
                for (i, arg) in symbolic_arguments.iter_mut().enumerate() {
                    if !crate::lowering::source_types::symbolic_has_parameter(arg) {
                        *arg = crate::lowering::source_types::SourceType::Named(
                            format!("@function.parameter.{root}.{i}"),
                            vec![],
                        );
                    }
                }
            }
            if ancestors.iter().any(
                |(prior, arguments): &(Key, Vec<crate::lowering::source_types::SourceType>)| {
                    prior.declaration == key.declaration
                        && prior.purpose == key.purpose
                        && arguments != &symbolic_arguments
                        && arguments.len() == symbolic_arguments.len()
                        && arguments
                            .iter()
                            .zip(&symbolic_arguments)
                            .all(|(a, b)| crate::lowering::source_types::symbolic_embeds(a, b))
                },
            ) {
                return Err(error("non-finite function specialization expansion"));
            }
            ancestors.push((key.clone(), symbolic_arguments.clone()));
            let name = self.function_key(&key.declaration)?;
            let mut signature = self.specialize_signature(name, &key.arguments)?;
            // The compiler-owned structural Copy wrapper is target-neutral;
            // this is not implicit specialization of ordinary CPU helpers.
            if key.declaration.name == "$clone$copy" {
                signature.target = target;
            }
            if signature.identity != key.declaration {
                return Err(error("function identity changed during specialization"));
            }
            if signature.target != target {
                return Err(error("cross-target function call"));
            }
            let checked = self.checked_function_in_context(name, &key.context)?;
            let declaration = self.function(name)?;
            if checked.identity != key.declaration {
                return Err(error(
                    "checked declaration identity changed during contextual preparation",
                ));
            }
            if key.purpose != Purpose::Statement
                && signature
                    .result
                    .as_ref()
                    .is_some_and(|t| !matches!(t, ConcreteType::Unit | ConcreteType::Never))
                && declaration
                    .body
                    .tail
                    .as_deref()
                    .is_some_and(crate::lowering::source_admission::unit_loop_tail)
            {
                return Err(error(format!(
                    "function `{name}` result: breakless loop has source unit result"
                )));
            }
            let substitutions: HashMap<_, _> =
                crate::lowering::source_types::frontend_parameter_names(declaration)
                    .into_iter()
                    .zip(key.arguments.iter().cloned())
                    .collect();
            let symbolic_substitutions: HashMap<_, _> =
                crate::lowering::source_types::frontend_parameter_names(declaration)
                    .into_iter()
                    .zip(symbolic_arguments)
                    .collect();
            for t in signature.parameters.iter().chain(
                signature
                    .result
                    .iter()
                    .filter(|_| key.purpose != Purpose::Statement),
            ) {
                interner.intern(t)?;
            }
            let mut executable = std::collections::HashSet::new();
            let root_node = checked.root();
            let root_body = &checked.nodes()[root_node.0];
            let CheckedNodeKind::Block(block) = &root_body.kind else {
                unreachable!()
            };
            let mut work = if key.purpose == Purpose::Statement {
                let mut roots = root_body.children[..block.statements.len()].to_vec();
                if block
                    .tail
                    .as_deref()
                    .is_some_and(|t| matches!(crate::lowering::ungroup(t), Term::If(_)))
                {
                    roots.push(*root_body.children.last().unwrap());
                }
                roots
            } else {
                vec![root_node]
            };
            while let Some(node) = work.pop() {
                if executable.insert(node) {
                    work.extend(checked.demanded_children(node, self.type_declarations()));
                }
            }
            let mut types = vec![];
            let mut metadata_nodes = std::collections::HashSet::new();
            let mut nonreturning_nodes = std::collections::HashSet::new();
            let mut calls = HashMap::new();
            let mut callbacks = HashMap::new();
            let mut captures = BTreeSet::new();
            for (i, _) in checked.nodes().iter().enumerate() {
                let id = N(i);
                if !executable.contains(&id) {
                    types.push(None);
                    continue;
                }
                let concrete = match checked.node_type(id) {
                    ResolvedSourceType::Type | ResolvedSourceType::Kind(_) => None,
                    t if nonreturning_product(t) => {
                        nonreturning_nodes.insert(id);
                        None
                    }
                    t => Some(
                        self.type_declarations()
                            .concretize_checked(t, &substitutions)?,
                    ),
                };
                let concrete = concrete.filter(|t| {
                    if concrete_nonreturning_product(t) {
                        nonreturning_nodes.insert(id);
                        false
                    } else {
                        true
                    }
                });
                if matches!(checked.nodes()[i].constant, Some(c::Constant::Bool(_)))
                    && let Some(path) = checked.nodes()[i].path()
                    && let Some(name) = path.segments.first().map(|s| &s.lexeme)
                    && matches!(import_types.get(name), Some(ConcreteType::Scalar(kind)) if kind == "bool")
                {
                    captures.insert(name.clone());
                }
                if let Some(ty) = &concrete
                    && self.type_declarations().contains_metadata(ty)?
                {
                    metadata_nodes.insert(id);
                }
                types.push(concrete.as_ref().map(|t| interner.intern(t)).transpose()?);
                let arguments = checked
                    .type_arguments(id)
                    .iter()
                    .map(|t| {
                        self.type_declarations()
                            .concretize_checked(t, &substitutions)
                    })
                    .collect::<neco_rs_frontend::Result<Vec<_>>>()?;
                match checked.call(id) {
                    Some(ResolvedCall::Function(declaration)) => {
                        // Arguments evaluate before the callee is entered. A
                        // non-returning operand needs no callee ABI/layout.
                        let mut terminal_argument = false;
                        for child in &checked.nodes()[i].children {
                            let ty = checked.node_type(*child);
                            terminal_argument |= nonreturning_product(ty)
                                || concrete_nonreturning_product(
                                    &self
                                        .type_declarations()
                                        .concretize_checked(ty, &substitutions)?,
                                );
                        }
                        if terminal_argument {
                            continue;
                        }
                        let (resolved_declaration, resolved_arguments) =
                            self.resolve_function_call(declaration, &arguments)?;
                        let abstract_name = declaration.name.clone();
                        let abstract_call = resolved_declaration != *declaration;
                        let declaration = &resolved_declaration;
                        let arguments = resolved_arguments;
                        if let Some(name) = imports.get(declaration)
                            && checked.nodes()[i].path().is_some()
                        {
                            captures.insert(name.clone());
                            continue;
                        }
                        let statement_call = checked.nodes().iter().any(|parent| {
                            matches!(
                                parent.kind,
                                CheckedNodeKind::Statement(Statement::Expression(_))
                            ) && parent.children.first() == Some(&id)
                        });
                        let effect = self
                            .function(self.function_key(declaration)?)?
                            .effect
                            .as_deref();
                        let result = self
                            .specialize_signature(self.function_key(declaration)?, &arguments)?
                            .result;
                        let never_result = result == Some(ConcreteType::Never);
                        let statement = statement_call && effect == Some("IO") && !never_result;
                        if statement_call
                            && effect.is_none()
                            && !matches!(result, Some(ConcreteType::Unit | ConcreteType::Never))
                        {
                            return Err(error(format!(
                                "pure function `{}` used as a statement must return unit",
                                declaration.name
                            )));
                        }
                        let call = Key {
                            purpose: if statement {
                                Purpose::Statement
                            } else {
                                Purpose::Value
                            },
                            declaration: declaration.clone(),
                            bindings: {
                                let mut bindings = key
                                    .bindings
                                    .iter()
                                    .filter(|(n, _)| !n.starts_with("$input:"))
                                    .map(|(n, v)| (n.clone(), v.clone()))
                                    .collect::<BTreeMap<_, _>>();
                                for index in 0..checked.nodes()[id.0].argument_snapshot.len() {
                                    if !matches!(
                                        checked.nodes()[id.0].argument_snapshot[index],
                                        crate::lowering::frontend_value::FrontendValue::Array(_)
                                            | crate::lowering::frontend_value::FrontendValue::Rc(_)
                                    ) {
                                        continue;
                                    }
                                    bindings.insert(
                                        format!("$input:{index}"),
                                        format!(
                                            "{}:call:{}:argument:{index}",
                                            checked.identity.qualified(),
                                            id.0
                                        ),
                                    );
                                }
                                bindings.extend(
                                    checked.nodes()[id.0]
                                        .capture_bindings
                                        .iter()
                                        .filter(|(n, _)| {
                                            import_types.contains_key(*n)
                                                || metadata_imports.contains_key(*n)
                                        })
                                        .map(|(n, b)| (n.clone(), b.clone())),
                                );
                                bindings
                            },
                            context: {
                                fn substitute(
                                    value: &crate::lowering::frontend_value::FrontendValue,
                                    bindings: &HashMap<
                                        String,
                                        crate::lowering::source_types::SourceType,
                                    >,
                                ) -> crate::lowering::frontend_value::FrontendValue
                                {
                                    use crate::lowering::frontend_value::FrontendValue as F;
                                    match value {
                                        F::Type(ty) => F::Type(
                                            crate::lowering::ownership::substitute(ty, bindings),
                                        ),
                                        F::Struct(fields) => F::Struct(
                                            fields
                                                .iter()
                                                .map(|(n, v)| (n.clone(), substitute(v, bindings)))
                                                .collect(),
                                        ),
                                        F::Tuple(fields) => F::Tuple(
                                            fields
                                                .iter()
                                                .map(|v| substitute(v, bindings))
                                                .collect(),
                                        ),
                                        F::Rc(payload) => {
                                            F::Rc(Box::new(substitute(payload, bindings)))
                                        }
                                        F::Variants(variants) => F::Variants(
                                            variants
                                                .iter()
                                                .map(|(n, fields)| {
                                                    (
                                                        n.clone(),
                                                        fields
                                                            .iter()
                                                            .map(|v| substitute(v, bindings))
                                                            .collect(),
                                                    )
                                                })
                                                .collect::<BTreeMap<_, _>>()
                                                .into(),
                                        ),
                                        F::Array(proof) => F::Array(match proof {
                                            StorageEvidence::Empty => StorageEvidence::Empty,
                                            StorageEvidence::Unknown => StorageEvidence::Unknown,
                                            StorageEvidence::Known(value) => {
                                                StorageEvidence::Known(Box::new(substitute(
                                                    value, bindings,
                                                )))
                                            }
                                        }),
                                        F::Unknown => F::Unknown,
                                        F::Bottom => F::Bottom,
                                    }
                                }
                                let bindings = substitutions
                                    .iter()
                                    .map(|(n, t)| {
                                        Ok((n.clone(), self.type_declarations().to_source(t)?))
                                    })
                                    .collect::<Result<_>>()?;
                                let mut context = key
                                    .context
                                    .iter()
                                    .filter(|(n, _)| !n.starts_with("$input:"))
                                    .map(|(n, v)| (n.clone(), v.clone()))
                                    .collect::<BTreeMap<_, _>>();
                                for (i, value) in
                                    checked.nodes()[id.0].argument_snapshot.iter().enumerate()
                                {
                                    if !matches!(
                                        value,
                                        crate::lowering::frontend_value::FrontendValue::Array(_)
                                            | crate::lowering::frontend_value::FrontendValue::Rc(_)
                                    ) {
                                        continue;
                                    }
                                    context.insert(
                                        format!("$input:{i}"),
                                        substitute(value, &bindings),
                                    );
                                }
                                context.extend(
                                    checked.nodes()[id.0]
                                        .capture_snapshot
                                        .iter()
                                        .filter(|(n, _)| {
                                            import_types.contains_key(*n)
                                                || metadata_imports.contains_key(*n)
                                        })
                                        .map(|(n, v)| (n.clone(), substitute(v, &bindings))),
                                );
                                context
                            },
                            arguments,
                        };
                        let symbolic = checked
                            .type_arguments(id)
                            .iter()
                            .map(|t| {
                                self.type_declarations()
                                    .symbolic_checked(t, &symbolic_substitutions)
                            })
                            .collect::<neco_rs_frontend::Result<_>>()?;
                        let symbolic: Vec<crate::lowering::source_types::SourceType> = symbolic;
                        let symbolic = if abstract_call {
                            self.resolve_symbolic_call_arguments(
                                &abstract_name,
                                &declaration.name,
                                &symbolic,
                            )?
                        } else {
                            symbolic
                        };
                        pending.push((call.clone(), symbolic, ancestors.clone()));
                        calls.insert(id, call);
                    }
                    Some(ResolvedCall::Builtin(b))
                        if matches!(
                            b.as_str(),
                            "rc_new" | "rc_read" | "rc_read_shared" | "rc_release"
                        ) || b.starts_with("rc_read:") =>
                    {
                        let payload = arguments
                            .first()
                            .ok_or_else(|| error("missing Rc payload"))?;
                        callbacks.insert(id, interner.payload_functions(payload)?);
                    }
                    _ => {}
                }
            }
            let parameter_metadata = signature
                .parameters
                .iter()
                .map(|t| self.type_declarations().contains_metadata(t))
                .collect::<neco_rs_frontend::Result<Vec<_>>>()?;
            // Copy struct parameters can use their erased runtime fields through
            // a modular ABI when no Type value is demanded in the checked body.
            // Metadata results and arbitrary aggregates still require handles.
            let runtime_metadata_parameters = parameter_metadata.iter().any(|v| *v)
                && matches!(signature.result, Some(ConcreteType::Scalar(_) | ConcreteType::Unit | ConcreteType::Never))
                && signature.parameters.iter().zip(&parameter_metadata).all(|(ty, metadata)| {
                    !*metadata || matches!(ty, ConcreteType::Nominal(id, _) if self.type_declarations().struct_fields(*id).is_ok()
                        && interner.type_id(ty).is_some_and(|id| interner.module().ownership(id) == c::Ownership::Copy))
                })
                && checked.nodes().iter().enumerate().all(|(i, _)| !matches!(checked.node_type(N(i)),ResolvedSourceType::Type | ResolvedSourceType::Kind(_)));
            let frontend_only = signature
                .result
                .as_ref()
                .map(|t| self.type_declarations().contains_metadata(t))
                .transpose()?
                .unwrap_or(false)
                || (parameter_metadata.iter().any(|v| *v) && !runtime_metadata_parameters);
            let source_context = prepared.len();
            prepared.push(Prepared {
                source_context,
                source_file: self.source_files().get(&key.declaration).copied(),
                storage_writers: vec![],
                capture_shapes: BTreeMap::new(),
                input_shapes: vec![],
                policy: PreparedPolicy {
                    dependent_inputs: {
                        let explicit = declaration
                            .parameters
                            .iter()
                            .filter(|p| {
                                crate::lowering::source_syntax::is_frontend_type_parameter(&p.ty)
                            })
                            .count();
                        crate::lowering::source_types::dependent_parameters(declaration)
                            .into_iter()
                            .enumerate()
                            .map(|(i, (_, index, fields))| {
                                let runtime_index = declaration
                                    .parameters
                                    .iter()
                                    .take(index)
                                    .filter(|p| {
                                        !crate::lowering::source_syntax::is_frontend_type_parameter(
                                            &p.ty,
                                        )
                                    })
                                    .count();
                                DependentInput {
                                    parameter: runtime_index,
                                    fields,
                                    expected: key.arguments[explicit + i].clone(),
                                }
                            })
                            .collect()
                    },
                    frontend_only: frontend_only || key.purpose == Purpose::Statement,
                    runtime_metadata_parameters,
                    symbolic_never_inputs: false,
                    strict_result: signature.result.as_ref() == Some(&ConcreteType::Unit)
                        || declaration.body.tail.as_deref().is_some_and(|t| {
                            matches!(
                                crate::lowering::ungroup(t),
                                Term::If(_) | Term::Loop(_) | Term::Match(_)
                            )
                        }),
                },
                result_evidence: ResultEvidence::default(),
                key,
                signature: signature.clone(),
                checked,
                types,
                nonreturning_nodes,
                metadata_nodes,
                calls,
                callbacks,
                captures,
                parameter_names: declaration
                    .parameters
                    .iter()
                    .filter(|p| !crate::lowering::source_syntax::is_frontend_type_parameter(&p.ty))
                    .map(|p| p.name.clone())
                    .collect(),
                frontend_argument_positions: declaration
                    .parameters
                    .iter()
                    .enumerate()
                    .filter(|(_, p)| {
                        crate::lowering::source_syntax::is_frontend_type_parameter(&p.ty)
                    })
                    .map(|(i, _)| i)
                    .collect(),
                type_parameter_names: crate::lowering::source_types::frontend_parameter_names(
                    declaration,
                )
                .into_iter()
                .collect(),
            });
        }
        // Capture requirements propagate through direct calls. Identity keys
        // are independent of the dynamic binding instance passed by the caller.
        let mut capture_map: HashMap<_, _> = prepared
            .iter()
            .map(|p| (p.key.clone(), p.captures.clone()))
            .collect();
        loop {
            let mut changed = false;
            for p in &prepared {
                let mut needed = capture_map[&p.key].clone();
                for key in p.calls.values() {
                    needed.extend(capture_map[key].iter().cloned());
                }
                if needed != capture_map[&p.key] {
                    capture_map.insert(p.key.clone(), needed);
                    changed = true;
                }
            }
            if !changed {
                break;
            }
        }
        for p in &mut prepared {
            p.input_shapes = p
                .signature
                .parameters
                .iter()
                .enumerate()
                .map(|(i, t)| {
                    p.key.context.get(&format!("$input:{i}")).and_then(|v| {
                        regular_returns::snapshot(v, t, self.type_declarations(), &interner)
                    })
                })
                .collect();
            p.captures = if p.key == root {
                BTreeSet::new()
            } else {
                capture_map[&p.key].clone()
            };
            p.policy.frontend_only |= p
                .captures
                .iter()
                .any(|name| metadata_imports.contains_key(name));
            p.captures.retain(|name| import_types.contains_key(name));
            for name in &p.captures {
                p.policy.frontend_only |= self
                    .type_declarations()
                    .contains_metadata(&import_types[name])?;
                let ty = interner.intern(&import_types[name])?;
                if interner.module().ownership(ty) != c::Ownership::Copy
                    && !interner.module().process_alias_supported(ty)
                {
                    return Err(error(
                        "global capture requires a process capability for this payload",
                    ));
                }
            }
        }
        // A context-grounded Type SCC has a static result and a real Unit
        // effect ABI. Its runtime capture fields still pass through the call.
        for p in &mut prepared {
            if p.signature.result.is_none()
                && p.key.purpose == Purpose::Value
                && self
                    .resolve_metadata_result(&p.key, &mut Default::default())
                    .is_ok()
                && p.captures.iter().all(|name| {
                    !self
                        .type_declarations()
                        .contains_metadata(&import_types[name])
                        .unwrap_or(true)
                        || p.key.context.contains_key(name)
                })
            {
                p.policy.frontend_only = false;
            }
        }
        // Finite return provenance is solved before signatures are registered.
        // Whole checked Copy aggregates and Rc parameters restore erased metadata;
        // actual runtime owner masks still determine the call and return ABI.
        phase.finish("ssa-prepare");
        let mut static_results = HashMap::new();
        for p in &prepared {
            if p.signature.result.is_none() && !p.policy.frontend_only {
                static_results.insert(
                    p.key.clone(),
                    self.resolve_metadata_result(&p.key, &mut Default::default())?,
                );
            }
        }
        let origins = metadata_flow::solve(
            &prepared,
            self.type_declarations(),
            &import_types,
            &static_results,
        )?;
        for p in &mut prepared {
            let Some(origin) = origins.get(&p.key) else {
                continue;
            };
            if p.key.purpose != Purpose::Value {
                continue;
            }
            let Some(result) = &p.signature.result else {
                continue;
            };
            if !self.type_declarations().contains_metadata(result)? {
                continue;
            }
            let parameters_supported = p
                .signature
                .parameters
                .iter()
                .map(|t| {
                    Ok(!self.type_declarations().contains_metadata(t)?
                        || matches!(t, ConcreteType::Rc(_) | ConcreteType::Array(_, _))
                        || matches!(t, ConcreteType::Nominal(_, _) | ConcreteType::Tuple(_)))
                })
                .collect::<Result<Vec<_>>>()?;
            let metadata_capture = p
                .captures
                .iter()
                .map(|name| {
                    self.type_declarations()
                        .contains_metadata(&import_types[name])
                })
                .collect::<neco_rs_frontend::Result<Vec<_>>>()?
                .into_iter()
                .any(|v| v);
            // A capture-dependent concrete Type argument needs contextual
            // rechecking, not a generic erased ABI with its original snapshot.
            let contextual_arguments = metadata_capture
                && p.checked
                    .nodes()
                    .iter()
                    .enumerate()
                    .any(|(i, _)| !p.checked.type_arguments(N(i)).is_empty())
                && p.checked.nodes().iter().enumerate().any(|(i, node)| {
                    matches!(
                        p.checked.node_type(N(i)),
                        ResolvedSourceType::Type | ResolvedSourceType::Kind(_)
                    ) && !matches!(node.kind, CheckedNodeKind::Expression(Term::Path(_)))
                });
            if parameters_supported.into_iter().all(|supported| supported)
                && !contextual_arguments
                && type_values_are_reads(&p.checked)
            {
                p.result_evidence.parameters = Some(origin.clone());
                p.policy.runtime_metadata_parameters = true;
                p.policy.frontend_only = false;
            }
        }
        for p in &mut prepared {
            for name in &p.captures {
                if let Some(shape) = p
                    .key
                    .context
                    .get(name)
                    .zip(import_types.get(name))
                    .and_then(|(v, t)| {
                        regular_returns::snapshot(v, t, self.type_declarations(), &interner)
                    })
                {
                    p.capture_shapes.insert(name.clone(), shape);
                }
            }
            if p.key.purpose == Purpose::Value
                && p.captures.iter().any(|name| {
                    self.type_declarations()
                        .contains_metadata(&import_types[name])
                        .unwrap_or(false)
                })
                && matches!(
                    p.signature.result,
                    Some(ConcreteType::Scalar(_) | ConcreteType::Unit)
                )
                && p.signature.parameters.iter().all(|ty| {
                    !self
                        .type_declarations()
                        .contains_metadata(ty)
                        .unwrap_or(true)
                })
                && p.captures.iter().all(|name| {
                    p.capture_shapes.contains_key(name)
                        && interner
                            .type_id(&import_types[name])
                            .is_some_and(|ty| interner.module().ownership(ty) == c::Ownership::Copy)
                })
            {
                // Copy capture fields use their validated contextual evidence;
                // a scalar result needs no frontend value in its return ABI.
                p.policy.frontend_only = false;
                p.policy.runtime_metadata_parameters = true;
            }
        }
        let regular_results = regular_returns::solve(
            &prepared,
            self.type_declarations(),
            &interner,
            &static_results,
            &import_types,
        );
        for p in &mut prepared {
            if p.key.purpose == Purpose::Value
                && let Some(shape) = regular_results.get(&p.key)
                && (shape_graph::recursive(shape)
                    || matches!(
                        shape,
                        SourceShape::Array(_, StorageEvidence::Known(_) | StorageEvidence::Empty)
                    ))
            {
                p.result_evidence.shape = Some(shape.clone());
                p.policy.runtime_metadata_parameters = true;
                p.policy.frontend_only = false;
            }
            if p.policy.frontend_only
                && capture_map[&p.key].is_empty()
                && self.supports_symbolic_never_inputs(p, &interner)?
            {
                // Each erased field is represented by a symbolic projection of
                // this activation's argument. The recursive edge carries only
                // the runtime fields; it never assumes a concrete Type value.
                p.policy.symbolic_never_inputs = true;
                p.policy.runtime_metadata_parameters = true;
                p.policy.frontend_only = false;
            }
        }
        loop {
            let blocked = prepared
                .iter()
                .filter(|p| p.policy.frontend_only)
                .map(|p| p.key.clone())
                .collect::<std::collections::HashSet<_>>();
            let mut changed = false;
            for p in &mut prepared {
                if p.policy.runtime_metadata_parameters
                    && !p.policy.frontend_only
                    && p.calls.iter().any(|(id, key)| {
                        blocked.contains(key)
                            && !p.checked.nodes()[id.0].path().is_some_and(|path| {
                                path.segments.len() == 1
                                    && p.captures.contains(&path.segments[0].lexeme)
                            })
                    })
                {
                    p.policy.frontend_only = true;
                    changed = true;
                }
            }
            if !changed {
                break;
            }
        }
        storage_writers::solve(&mut prepared, self.type_declarations());
        phase.finish("ssa-metadata-equations");
        let capture_map: HashMap<_, _> = prepared
            .iter()
            .map(|p| {
                (
                    p.key.clone(),
                    p.captures.iter().cloned().collect::<Vec<_>>(),
                )
            })
            .collect();
        // All types/callbacks are prepared before the interner is consumed.
        // The module owns every ID; none of these caches can cross modules.
        let literal_captures = import_types
            .iter()
            .filter_map(|(name, ty)| {
                (matches!(name.as_str(), "true" | "false")
                    && matches!(ty, ConcreteType::Scalar(kind) if kind == "bool"))
                .then_some(name.clone())
            })
            .collect::<BTreeSet<_>>();
        let mut signatures = vec![];
        for p in &prepared {
            if p.policy.frontend_only {
                signatures.push(None);
                continue;
            }
            signatures.push(Some(c::Signature {
                parameters: {
                    let mut parameters = p
                        .signature
                        .parameters
                        .iter()
                        .map(|t| interner.intern(t))
                        .collect::<neco_rs_frontend::Result<Vec<_>>>()?;
                    for name in &p.captures {
                        let ty = interner.intern(&import_types[name])?;
                        // Captures carry process descriptor capabilities, never a second unique owner.
                        let ty = interner.process_result(ty);
                        parameters.push(ty);
                    }
                    parameters
                },
                // A metadata-returning declaration has an effect-completion
                // ABI only. Its metadata stays in frontend handles below.
                result: interner
                    .intern(p.signature.result.as_ref().unwrap_or(&ConcreteType::Unit))?,
            }));
        }
        let mut process_imports = BTreeSet::new();
        for (name, source) in &import_types {
            let ty = interner.intern(source)?;
            if interner.module().process_alias_supported(ty) {
                process_imports.insert(name.clone());
            }
        }
        let nominals = interner.nominal_types();
        let mut module = interner.into_module();
        module.source_map = self.source_map().clone();
        // Legacy heap-shell syscalls exit 101 on failure; registered arrays trap.
        module.heap_syscall_failure = c::HeapSyscallFailure::Exit(101);
        for p in &prepared {
            module
                .source_contexts
                .insert(p.source_context, p.key.declaration.qualified());
            module
                .source_node_counts
                .insert(p.source_context, p.checked.nodes().len());
            for (index, node) in p.checked.nodes().iter().enumerate() {
                module
                    .source_type_argument_counts
                    .insert((p.source_context, index), node.type_argument_spans.len());
                for (argument, span) in node.type_argument_spans.iter().copied().enumerate() {
                    let origin = if let (Some(file), Some(span)) = (p.source_file, span) {
                        c::SourceOrigin::source(
                            module
                                .source_map
                                .parser_span(file, span)
                                .map_err(|e| error(e.to_string()))?,
                        )
                    } else {
                        c::SourceOrigin::generated(
                            "inferred or generated type argument without a source token",
                        )
                    };
                    module.source_origins.insert(
                        c::SourceSubject::CheckedTypeArgument(p.source_context, index, argument),
                        origin,
                    );
                }

                let origin = if let (Some(file), Some(span)) = (p.source_file, node.source_span) {
                    c::SourceOrigin::source(
                        module
                            .source_map
                            .parser_span(file, span)
                            .map_err(|e| error(e.to_string()))?,
                    )
                } else {
                    c::SourceOrigin::generated("checked node without retained range")
                };
                module.source_origins.insert(
                    c::SourceSubject::CheckedNode(p.source_context, index),
                    origin,
                );
            }
        }
        let mut functions = HashMap::new();
        for (p, signature) in prepared.iter().zip(signatures) {
            let Some(signature) = signature else {
                continue;
            };
            let id = module.function(
                format!(
                    "{}{}::<{:?}>",
                    p.key.declaration.qualified(),
                    if p.key.purpose == Purpose::Entry {
                        "@entry"
                    } else {
                        ""
                    },
                    p.key
                        .arguments
                        .iter()
                        .map(|t| self.type_declarations().to_source(t))
                        .collect::<neco_rs_frontend::Result<Vec<_>>>()?
                ),
                signature,
                target,
            );
            module.functions[id.0].origin = c::Origin::generated(format!(
                "source declaration {}",
                p.key.declaration.qualified()
            ));
            let root = p.checked.root();
            let origin = if let (Some(file), Some(span)) =
                (p.source_file, p.checked.nodes()[root.0].source_span)
            {
                c::SourceOrigin::source(
                    module
                        .source_map
                        .parser_span(file, span)
                        .map_err(|e| error(e.to_string()))?,
                )
            } else {
                c::SourceOrigin::generated("source declaration without retained body range")
            };
            module
                .source_origins
                .insert(c::SourceSubject::Function(id), origin.clone());
            module.functions[id.0].origin = origin.legacy(
                &module.source_map,
                format!("source declaration {}", p.key.declaration.qualified()),
            );
            functions.insert(p.key.clone(), id);
        }
        let mut metadata_results = HashMap::new();
        for p in &prepared {
            if p.signature.result.is_none() && !p.policy.frontend_only {
                metadata_results.insert(
                    p.key.clone(),
                    self.resolve_metadata_result(&p.key, &mut std::collections::HashSet::new())?,
                );
            }
        }
        Ok(SsaPlan {
            source: self,
            phase,
            target,
            root,
            module,
            prepared,
            functions,
            nominals,
            process_imports,
            literal_captures,
            capture_map,
            metadata_results,
            metadata_imports,
            import_types,
            import_initializers,
        })
    }
}

impl SsaPlan<'_, '_> {
    /// Emit the planned functions against compiled kernel artifacts, if any.
    pub(crate) fn finish(self, kernels: Vec<SourceKernel>) -> Result<SourceModule> {
        let SsaPlan {
            source,
            mut phase,
            target,
            root,
            mut module,
            prepared,
            functions,
            nominals,
            process_imports,
            literal_captures,
            capture_map,
            metadata_results,
            metadata_imports,
            import_types,
            import_initializers,
        } = self;
        let prepared_functions: HashMap<_, _> =
            prepared.iter().map(|p| (p.key.clone(), p)).collect();
        let mut data = c::StaticData::default();
        let mut static_bindings = HashMap::new();
        let mut kernel_data = HashMap::new();
        for kernel in &kernels {
            let bytes = kernel
                .bytes
                .strip_suffix(&[0])
                .ok_or_else(|| error("PTX artifact lacks NUL terminator"))?;
            let id = data
                .insert(bytes.to_vec())
                .ok_or_else(|| error("PTX artifact length exceeds i32"))?;
            static_bindings.insert(kernel.binding.clone(), id);
            let name = data
                .insert(kernel.identity.name.as_bytes().to_vec())
                .ok_or_else(|| error("kernel name length"))?;
            kernel_data.insert(kernel.identity.clone(), (id, name, kernel.mma_block_x));
        }
        phase.finish("ssa-module-setup");
        let mut process_functions = ProcessFunctions::default();
        for p in &prepared {
            if p.policy.frontend_only || p.signature.result.is_none() {
                continue;
            }
            let id = functions[&p.key];
            let signature = module.functions[id.0].signature.clone();
            // Ordinary owning parameters can produce payload graphs containing
            // process descriptors too, for example a reconstructed ADT in a
            // loop. Solve every owning result before emitting its return ABI.
            if target == c::Target::Cpu
                && module.ownership(signature.result) == c::Ownership::Linear
            {
                let result = process_flow::Flow::new(
                    &mut module,
                    &prepared_functions,
                    &functions,
                    &mut process_functions.equations,
                    source.type_declarations(),
                    &nominals,
                    &process_imports,
                )
                .solve(&p.key, &signature.parameters)?;
                module.functions[id.0].signature.result = result;
            }
        }

        phase.finish("ssa-owner-equations");
        let mut emission = prepared
            .iter()
            .filter(|p| !p.policy.frontend_only)
            .map(|p| (p.key.clone(), functions[&p.key]))
            .collect::<Vec<_>>();
        let mut cursor = 0;
        while cursor < emission.len() || !process_functions.pending.is_empty() {
            emission.append(&mut process_functions.pending);
            let (key, id) = &emission[cursor];
            let p = prepared_functions[key];
            let id = *id;
            cursor += 1;
            let declaration = source.function(source.function_key(&p.key.declaration)?)?;
            let mut emitter = Emitter::new(
                &mut module,
                id,
                p,
                &mut process_functions,
                &mut data,
                EmissionContext {
                    functions: &functions,
                    prepared_functions: &prepared_functions,
                    process_imports: &process_imports,
                    literal_captures: &literal_captures,
                    captures: &capture_map,
                    metadata_results: &metadata_results,
                    declarations: source.type_declarations(),
                    nominals: &nominals,
                    static_bindings: &static_bindings,
                    kernel_data: &kernel_data,
                },
            );
            let parameters = emitter.module.functions[id.0].signature.parameters.clone();
            let (entry_block, values) = emitter.block(&parameters);
            emitter.current = Some(entry_block);
            let mut env = HashMap::new();
            if p.key != root {
                // Standalone declaration bodies have compile-time metadata,
                // while entry initialization uses only prior binding instances.
                let mut names = metadata_imports.keys().collect::<Vec<_>>();
                names.sort();
                for name in names {
                    env.insert(
                        name.clone(),
                        emitter.metadata_value(metadata_imports[name].clone()),
                    );
                }
            }
            for (parameter, argument) in declaration
                .parameters
                .iter()
                .filter(|p| crate::lowering::source_syntax::is_frontend_type_parameter(&p.ty))
                .zip(&p.key.arguments)
            {
                env.insert(
                    parameter.name.clone(),
                    emitter.metadata_value(argument.clone()),
                );
            }
            for (index, (name, value)) in p
                .captures
                .iter()
                .zip(values.iter().skip(p.signature.parameters.len()))
                .enumerate()
            {
                let mut value = *value;
                let capture_runtime_type = emitter.value(value).ty;
                let contextual =
                    p.key.context.get(name).filter(|_| {
                        p.signature.result.is_none() || p.result_evidence.shape.is_some()
                    });
                if let Some(shape) = p.capture_shapes.get(name) {
                    value = emitter.restore_source_value(value, shape)?;
                } else if let Some(snapshot) = contextual {
                    let origin = snapshot.origin(emitter.declarations);
                    let shape = emitter.origin_shape(
                        &origin,
                        &import_types[name],
                        capture_runtime_type,
                        None,
                    )?;
                    value = emitter.restore_source_value(value, &shape)?;
                } else if (p.result_evidence.parameters.is_some()
                    || p.result_evidence.shape.is_some())
                    && emitter
                        .declarations
                        .contains_metadata(&import_types[name])?
                {
                    let origin = metadata_flow::parameter(
                        &import_types[name],
                        p.parameter_names.len() + index,
                        emitter.declarations,
                    );
                    let shape = emitter.origin_shape(
                        &origin,
                        &import_types[name],
                        capture_runtime_type,
                        None,
                    )?;
                    value = emitter.restore_source_value(value, &shape)?;
                }
                env.insert(name.clone(), value);
            }
            for (index, (parameter, value)) in declaration
                .parameters
                .iter()
                .filter(|p| !crate::lowering::source_syntax::is_frontend_type_parameter(&p.ty))
                .zip(values)
                .enumerate()
            {
                let mut value = value;
                if let Some(shape) = p.input_shapes.get(index).and_then(Option::as_ref) {
                    value = emitter.restore_source_value(value, shape)?;
                } else if (p.result_evidence.parameters.is_some()
                    || p.result_evidence.shape.is_some()
                    || p.policy.symbolic_never_inputs
                    || p.policy
                        .dependent_inputs
                        .iter()
                        .any(|input| input.parameter == index))
                    && emitter
                        .declarations
                        .contains_metadata(&p.signature.parameters[index])?
                {
                    let origin = metadata_flow::parameter(
                        &p.signature.parameters[index],
                        index,
                        emitter.declarations,
                    );
                    let mut shape = emitter.origin_shape(
                        &origin,
                        &p.signature.parameters[index],
                        emitter.value(value).ty,
                        None,
                    )?;
                    for input in &p.policy.dependent_inputs {
                        if input.parameter == index {
                            emitter.set_shape_field(
                                &mut shape,
                                &input.fields,
                                input.expected.clone(),
                            )?;
                        }
                    }
                    value = emitter.restore_source_value(value, &shape)?;
                }
                let value = if emitter.process_shadow_needed(emitter.prepared, &parameter.name) {
                    emitter.capture_value(value)?
                } else {
                    value
                };
                env.insert(parameter.name.clone(), value);
            }
            if p.key == root && target == c::Target::Cpu {
                for ((name, _), key) in source.imported_values().iter().zip(&import_initializers) {
                    let key = key.clone();
                    let initializer = prepared_functions[&key];
                    let before = emitter.prepared;
                    emitter.prepared = initializer;
                    emitter.inline_stack.push(key);
                    let result = emitter.binding_value(initializer.checked.root(), &mut env);
                    emitter.inline_stack.pop();
                    emitter.prepared = before;
                    let Some(value) = result? else {
                        break;
                    };
                    let value = emitter.process_binding(value)?;
                    env.insert(name.clone(), value);
                }
            }
            if let Some(value) = emitter.node(p.checked.root(), &mut env)? {
                if let Some(expected @ SourceShape::Array(_, _)) = &p.result_evidence.shape {
                    let actual = emitter.source_shape(value)?;
                    if join_metadata_shapes(&actual, expected).as_ref() != Some(expected) {
                        return Err(error(
                            "normal storage result disagrees with proved writer equations",
                        ));
                    }
                }
                if p.key.purpose == Purpose::Entry {
                    // Only the artifact entry ends the process on unit
                    // fallthrough. Ordinary calls to this same declaration
                    // keep their returning value/statement purpose.
                    let code = emitter.constant(c::Constant::I32(0))?;
                    let intrinsic = emitter
                        .module
                        .owned_io_intrinsic(c::IoIntrinsic::Exit, None)
                        .ok_or_else(|| error("entry exit contract"))?;
                    let code = emitter.consume(code)?;
                    emitter.terminate(c::Terminator::NonReturning {
                        intrinsic,
                        arguments: vec![code],
                        end_regions: vec![],
                    })?;
                    continue;
                }
                let value = if let V::Metadata(metadata) = value {
                    if p.signature.result.is_some()
                        || emitter.metadata[metadata.0] != metadata_results[&p.key]
                    {
                        return Err(error("metadata result disagrees with its specialization"));
                    }
                    // Completing effects is a real unit result; it is not an
                    // encoding of the frontend Type returned by the source.
                    let unit = emitter.unit()?;
                    emitter.value(unit).id
                } else {
                    let value = emitter.runtime_value(value)?;
                    let expected = emitter.module.functions[id.0].signature.result;
                    let value = emitter.coerce_process_value(value, expected)?;
                    emitter.value(value).id
                };
                emitter.terminate(c::Terminator::Return {
                    value,
                    end_regions: vec![],
                })?;
            }
        }
        let mut entry = functions[&root];
        if target == c::Target::Cpu
            && module.functions[entry.0].signature.parameters.is_empty()
            && module.types[module.functions[entry.0].signature.result.0] == c::Type::Unit
        {
            // Source entrypoints return unit. The typed artifact entry returns
            // the existing fallthrough exit 0; explicit IO exits remain terminal.
            let unit = module.intern_type(c::Type::Unit);
            let int = module.intern_type(c::Type::I32);
            let zero = module.constant(c::Constant::I32(0));
            let wrapper = module.function(
                format!("@source.entry.{}", root.declaration.qualified()),
                c::Signature {
                    parameters: vec![],
                    result: int,
                },
                c::Target::Cpu,
            );
            let mut builder =
                c::FunctionBuilder::new(&mut module, wrapper).map_err(|e| error(e.to_string()))?;
            let block = builder
                .block(&[], c::Origin::generated("source entry"))
                .map_err(|e| error(e.to_string()))?;
            builder
                .append(
                    block,
                    unit,
                    c::Operation::Call {
                        function: entry,
                        arguments: vec![],
                    },
                    c::Origin::generated("source entry call"),
                )
                .map_err(|e| error(e.to_string()))?;
            let value = builder
                .append(
                    block,
                    int,
                    c::Operation::Constant(zero),
                    c::Origin::generated("source fallthrough exit"),
                )
                .map_err(|e| error(e.to_string()))?;
            builder
                .terminate(
                    block,
                    c::Terminator::Return {
                        value,
                        end_regions: vec![],
                    },
                )
                .map_err(|e| error(e.to_string()))?;
            entry = wrapper;
        }
        phase.finish("ssa-emission");
        c::verify(&module).map_err(|e| error(e.to_string()))?;
        phase.finish("ssa-verify-types");
        c::verify_owned(&module).map_err(|e| error(e.to_string()))?;
        phase.finish("ssa-verify-ownership");
        module.complete_generated_source_metadata();
        for (&function, &payload) in &module.payload_callback_types {
            let ty = module.source_identity(payload);
            let span = nominals
                .get(&ty)
                .and_then(|id| source.type_declarations().identity(*id).ok())
                .and_then(|id| source.type_positions().get(id))
                .copied();
            let origin = c::SourceOrigin {
                span,
                generated_reason: Some(format!("type-specialized payload callback t{}", payload.0)),
                supplementary: vec![],
                supplementary_omitted: false,
            };
            module.functions[function.0].origin =
                origin.legacy(&module.source_map, "type-specialized payload callback");
            module
                .source_origins
                .insert(c::SourceSubject::Function(function), origin.clone());
            for (subject, old) in &mut module.source_origins {
                let f = match *subject {
                    c::SourceSubject::Block(b)
                    | c::SourceSubject::Instruction(b, _)
                    | c::SourceSubject::Terminator(b)
                    | c::SourceSubject::Edge(b, _) => Some(b.function),
                    c::SourceSubject::Region(r) => Some(r.function),
                    _ => None,
                };
                if f == Some(function) {
                    *old = origin.clone();
                }
            }
        }
        module.validate_source_metadata().map_err(error)?;
        Ok(SourceModule {
            entry,
            module,
            data,
            kernels,
        })
    }
}
