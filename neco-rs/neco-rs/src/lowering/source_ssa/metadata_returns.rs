use super::*;

impl ValidatedSource<'_> {
    /// Resolve compile-time results from checked declaration identities. Runtime
    /// statements are emitted separately by the source generator; this routine
    /// neither runs them nor converts metadata to a core operand.
    pub(super) fn resolve_metadata_result(
        &self,
        key: &Key,
        active: &mut std::collections::HashSet<Key>,
    ) -> Result<ConcreteType> {
        if let Some(origin) = self.return_origin(&key.declaration) {
            let origin = origin.bind_captures(&mut |name| {
                key.context
                    .get(name)
                    .map(|value| value.origin(self.type_declarations()))
                    .unwrap_or(crate::lowering::return_provenance::Origin::Opaque)
            });
            if let crate::lowering::return_provenance::Origin::Fixed(value) = origin {
                return Ok(value);
            }
        }
        if !active.insert(key.clone()) {
            return Err(error("recursive metadata result is not finite"));
        }
        let function = self.function(self.function_key(&key.declaration)?)?;
        let checked =
            self.checked_function_in_context(self.function_key(&key.declaration)?, &key.context)?;
        let substitutions: HashMap<_, _> =
            crate::lowering::source_types::frontend_parameter_names(function)
                .into_iter()
                .zip(key.arguments.iter().cloned())
                .collect();
        let mut env = substitutions.clone();
        let result = if function.body.contains_return() {
            let mut returns = vec![];
            self.metadata_return_nodes(
                &checked,
                checked.root(),
                &substitutions,
                &mut env.clone(),
                active,
                &mut returns,
            )?;
            if checked.node_type(checked.root()) != &ResolvedSourceType::Never {
                returns.push(self.metadata_node(
                    &checked,
                    checked.root(),
                    &substitutions,
                    &mut env,
                    active,
                )?);
            }
            let first = returns
                .first()
                .cloned()
                .ok_or_else(|| error("metadata function has no established normal return"))?;
            if returns.iter().any(|value| value != &first) {
                return Err(error("metadata result depends on runtime condition"));
            }
            Ok(first)
        } else {
            self.metadata_node(&checked, checked.root(), &substitutions, &mut env, active)
        };
        active.remove(key);
        result
    }
    /// Read explicit function-result edges from the same checked tree as normal
    /// metadata results. Scalar conditions stay unknown; incompatible returns fail.
    fn metadata_return_nodes(
        &self,
        checked: &CheckedFunction,
        id: N,
        substitutions: &HashMap<String, ConcreteType>,
        env: &mut HashMap<String, ConcreteType>,
        active: &mut std::collections::HashSet<Key>,
        returns: &mut Vec<ConcreteType>,
    ) -> Result<()> {
        let node = &checked.nodes()[id.0];
        if let CheckedNodeKind::Statement(Statement::Return(_)) = &node.kind {
            let operand = node.children[0];
            self.metadata_return_nodes(checked, operand, substitutions, env, active, returns)?;
            if checked.node_type(operand) != &ResolvedSourceType::Never {
                returns.push(self.metadata_node(checked, operand, substitutions, env, active)?);
            }
            return Ok(());
        }
        if let CheckedNodeKind::Block(_) = &node.kind {
            let mut scoped = env.clone();
            for child in &node.children {
                self.metadata_return_nodes(
                    checked,
                    *child,
                    substitutions,
                    &mut scoped,
                    active,
                    returns,
                )?;
                let statement = &checked.nodes()[child.0];
                if let CheckedNodeKind::Statement(Statement::Let(binding)) = &statement.kind {
                    let value = statement.children[0];
                    if matches!(
                        checked.node_type(value),
                        ResolvedSourceType::Type | ResolvedSourceType::Kind(_)
                    ) {
                        let value =
                            self.metadata_node(checked, value, substitutions, &mut scoped, active)?;
                        if let BindingPattern::Name(name) = &binding.binder {
                            scoped.insert(name.clone(), value);
                        }
                    }
                }
                if checked.node_type(*child) == &ResolvedSourceType::Never {
                    break;
                }
            }
            return Ok(());
        }
        for child in checked.demanded_children(id, self.type_declarations()) {
            self.metadata_return_nodes(
                checked,
                child,
                substitutions,
                &mut env.clone(),
                active,
                returns,
            )?;
        }
        Ok(())
    }
    fn metadata_node(
        &self,
        checked: &CheckedFunction,
        id: N,
        substitutions: &HashMap<String, ConcreteType>,
        env: &mut HashMap<String, ConcreteType>,
        active: &mut std::collections::HashSet<Key>,
    ) -> Result<ConcreteType> {
        let node = &checked.nodes()[id.0];
        if let CheckedNodeKind::Expression(term) = &node.kind
            && crate::lowering::source_syntax::is_type_universe_annotation(
                crate::lowering::ungroup(term),
            )
            && let [value] = checked.type_arguments(id)
        {
            return self
                .type_declarations()
                .concretize_checked(value, substitutions)
                .map_err(Into::into);
        }
        if let Some(ResolvedCall::Function(identity)) = checked.call(id) {
            let arguments: Vec<ConcreteType> = checked
                .type_arguments(id)
                .iter()
                .map(|t| {
                    self.type_declarations()
                        .concretize_checked(t, substitutions)
                })
                .collect::<neco_rs_frontend::Result<_>>()?;
            let (identity, arguments) = self.resolve_function_call(identity, &arguments)?;
            return self.resolve_metadata_result(
                &Key {
                    purpose: Purpose::Value,
                    declaration: identity.clone(),
                    context: Default::default(),
                    bindings: Default::default(),
                    arguments,
                },
                active,
            );
        }
        match &node.kind {
            CheckedNodeKind::Block(block) => {
                let mut scoped = env.clone();
                for child in node.children.iter().take(block.statements.len()) {
                    let statement = &checked.nodes()[child.0];
                    if let CheckedNodeKind::Statement(Statement::Let(binding)) = &statement.kind
                        && let Some(value) = statement.children.first()
                        && matches!(
                            checked.node_type(*value),
                            ResolvedSourceType::Type | ResolvedSourceType::Kind(_)
                        )
                    {
                        let value = self.metadata_node(
                            checked,
                            *value,
                            substitutions,
                            &mut scoped,
                            active,
                        )?;
                        match &binding.binder {
                            BindingPattern::Name(name) => {
                                scoped.insert(name.clone(), value);
                            }
                            BindingPattern::Wildcard => (),
                            _ => return Err(error("metadata binding shape")),
                        }
                    }
                }
                let tail = node
                    .children
                    .last()
                    .filter(|_| block.tail.is_some())
                    .ok_or_else(|| error("missing metadata result"))?;
                self.metadata_node(checked, *tail, substitutions, &mut scoped, active)
            }
            CheckedNodeKind::Expression(term)
                if matches!(crate::lowering::ungroup(term), Term::Match(_)) =>
            {
                if checked.has_match_guards(id) {
                    return Err(error(
                        "metadata result requires compile-time guard classification",
                    ));
                }
                let patterns = checked
                    .patterns(id)
                    .ok_or_else(|| error("metadata match patterns missing"))?;
                let index = checked.selected_match(id).unwrap_or(0);
                let Some(pattern) = patterns.get(index) else {
                    return Err(error("metadata match has no arms"));
                };
                if !matches!(
                    pattern,
                    ResolvedPattern::Wildcard | ResolvedPattern::Binding(_)
                ) && !(checked.selected_match(id).is_some()
                    && matches!(pattern, ResolvedPattern::Constructor { fields, .. } if fields.is_empty()))
                {
                    return Err(error(
                        "metadata result requires compile-time match classification",
                    ));
                }
                let mut scoped = env.clone();
                if let ResolvedPattern::Binding(name) = pattern
                    && checked.node_type(node.children[0]) == &ResolvedSourceType::Type
                {
                    let value =
                        self.metadata_node(checked, node.children[0], substitutions, env, active)?;
                    scoped.insert(name.clone(), value);
                }
                self.metadata_node(
                    checked,
                    node.children[index + 1],
                    substitutions,
                    &mut scoped,
                    active,
                )
            }
            CheckedNodeKind::Expression(term) if matches!(crate::lowering::ungroup(term), Term::Path(path) if path.segments.len() == 1) =>
            {
                let Term::Path(path) = crate::lowering::ungroup(term) else {
                    unreachable!()
                };
                env.get(&path.segments[0].lexeme)
                    .cloned()
                    .or_else(|| {
                        checked.type_arguments(id).first().and_then(|ty| {
                            self.type_declarations()
                                .concretize_checked(ty, substitutions)
                                .ok()
                        })
                    })
                    .ok_or_else(|| error("unresolved metadata binding"))
            }
            CheckedNodeKind::Branch(_) => {
                if let Some(value) = checked.literal_branch(id) {
                    return self.metadata_node(
                        checked,
                        node.children[if value { 1 } else { 2 }],
                        substitutions,
                        &mut env.clone(),
                        active,
                    );
                }
                let yes = self.metadata_node(
                    checked,
                    node.children[1],
                    substitutions,
                    &mut env.clone(),
                    active,
                )?;
                let no = self.metadata_node(
                    checked,
                    node.children[2],
                    substitutions,
                    &mut env.clone(),
                    active,
                )?;
                if yes != no {
                    return Err(error("metadata result depends on runtime condition"));
                }
                Ok(yes)
            }
            CheckedNodeKind::Expression(Term::Block(_) | Term::If(_)) => {
                self.metadata_node(checked, node.children[0], substitutions, env, active)
            }
            _ => Err(error(
                "metadata result requires compile-time classification",
            )),
        }
    }
}
