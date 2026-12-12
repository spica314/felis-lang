//! Checked source runtime restrictions, without legacy runtime IR or numeric width grammar.
use super::{
    checked_source::{CheckedNodeKind, ResolvedCall},
    source_context::ValidatedSource,
    source_types::ConcreteType,
    symbol::DeclarationIdentity,
};
use crate::{Error, Result};
use neco_rs_parser::{Statement, Term};
use std::collections::{HashMap, HashSet};

fn has_break(block: &neco_rs_parser::Block) -> bool {
    fn term(t: &Term) -> bool {
        match super::ungroup(t) {
            Term::Block(b) => has_break(b),
            Term::If(b) => branch(b),
            Term::Match(m) => m.arms.iter().any(|a| term(&a.result)),
            // A nested loop owns its own break targets.
            Term::Loop(_) => false,
            _ => false,
        }
    }
    fn branch(b: &neco_rs_parser::IfStatement) -> bool {
        has_break(&b.then_block)
            || match &b.else_branch {
                Some(neco_rs_parser::ElseBranch::Block(b)) => has_break(b),
                Some(neco_rs_parser::ElseBranch::If(b)) => branch(b),
                None => false,
            }
    }
    block.statements.iter().any(|s| match s {
        Statement::Break(_) => true,
        Statement::If(b) => branch(b),
        Statement::Expression(t) => term(t),
        Statement::Let(b) => term(&b.value),
        _ => false,
    }) || block.tail.as_deref().is_some_and(term)
}
pub fn unit_loop_tail(t: &Term) -> bool {
    match super::ungroup(t) {
        Term::Loop(l) => !has_break(&l.body) && !l.body.contains_return(),
        Term::Block(b) => b.tail.as_deref().is_some_and(unit_loop_tail),
        _ => false,
    }
}

impl ValidatedSource<'_> {
    pub fn validate_cpu_runtime_acceptance(&self, entry: &str) -> Result<()> {
        fn visit(
            source: &ValidatedSource<'_>,
            name: &str,
            value_use: bool,
            imports: &HashSet<DeclarationIdentity>,
            active: &mut Vec<String>,
            done: &mut HashSet<(String, bool, Vec<ConcreteType>)>,
            arguments: &[ConcreteType],
        ) -> Result<()> {
            let declaration = source.function(name)?;
            if let Some(start) = active.iter().position(|n| n == name) {
                if declaration.effect.as_deref() == Some("IO") {
                    let mut cycle = active[start..].to_vec();
                    cycle.push(name.into());
                    return Err(Error::Unsupported(format!(
                        "recursive statement function calls are not supported: {}",
                        cycle.join(" -> ")
                    )));
                }
                return Ok(());
            }
            if !done.insert((name.into(), value_use, arguments.to_vec())) {
                return Ok(());
            }
            let result = super::source_types::parse_type(
                &declaration.result_ty,
                source.context().builtin_aliases,
            )?;
            let type_parameters = declaration
                .parameters
                .iter()
                .filter(|p| super::source_syntax::is_frontend_type_parameter(&p.ty))
                .map(|p| p.name.as_str())
                .collect::<HashSet<_>>();
            let known_non_unit = match &result {
                super::source_types::SourceType::Unit | super::source_types::SourceType::Never => {
                    false
                }
                super::source_types::SourceType::Named(name, _)
                    if type_parameters.contains(name.as_str()) =>
                {
                    false
                }
                _ => true,
            };
            if (value_use || declaration.effect.is_none())
                && known_non_unit
                && declaration.body.tail.as_deref().is_some_and(unit_loop_tail)
            {
                return Err(Error::Unsupported(format!(
                    "function `{name}` result: breakless loop has source unit result"
                )));
            }
            if !value_use && declaration.effect.is_none() && known_non_unit {
                return Err(Error::Unsupported(format!(
                    "pure function `{name}` used as a statement must return unit"
                )));
            }
            active.push(name.into());
            let checked = source.checked_function(name)?;
            let substitutions = super::source_types::frontend_parameter_names(declaration)
                .into_iter()
                .zip(arguments.iter().cloned())
                .collect::<HashMap<_, _>>();

            fn nodes(
                checked: &super::checked_source::CheckedFunction,
                id: super::checked_source::CheckedNodeId,
                out: &mut HashSet<usize>,
                declarations: &super::source_types::TypeDeclarations,
            ) {
                out.insert(id.0);
                for child in checked.demanded_children(id, declarations) {
                    nodes(checked, child, out, declarations);
                }
            }
            let mut executable = HashSet::new();
            let root = checked.root();
            let body = &checked.nodes()[root.0];
            let CheckedNodeKind::Block(block) = &body.kind else {
                unreachable!()
            };
            if !value_use && declaration.effect.as_deref() == Some("IO") {
                for child in body.children.iter().take(block.statements.len()) {
                    nodes(
                        &checked,
                        *child,
                        &mut executable,
                        source.type_declarations(),
                    );
                }
                if block
                    .tail
                    .as_deref()
                    .is_some_and(|t| matches!(super::ungroup(t), Term::If(_)))
                {
                    nodes(
                        &checked,
                        *body.children.last().unwrap(),
                        &mut executable,
                        source.type_declarations(),
                    );
                }
            } else {
                nodes(&checked, root, &mut executable, source.type_declarations());
            }
            // Source effect/position rules apply to every checked arm, even
            // when runtime demand omits its specialization or ignored tail.
            for (i, node) in checked.nodes().iter().enumerate() {
                // Ordinary call arguments are pure positions in the existing
                // source grammar, even when the outer call occurs in an IO body.
                // Use resolved identities so aliases and local shadowing agree.
                let operation = match checked.call(super::checked_source::CheckedNodeId(i)) {
                    Some(ResolvedCall::Builtin(name)) if name.starts_with("IO::") => {
                        Some(name.clone())
                    }
                    None => match &node.kind {
                        CheckedNodeKind::Expression(term)
                            if matches!(super::ungroup(term), Term::Path(_)) =>
                        {
                            let Term::Path(path) = super::ungroup(term) else {
                                unreachable!()
                            };
                            let name = path
                                .segments
                                .iter()
                                .map(|s| s.lexeme.as_str())
                                .collect::<Vec<_>>()
                                .join("::");
                            matches!(name.as_str(), "IO::stdin" | "IO::stdout" | "IO::stderr")
                                .then_some(name)
                        }
                        _ => None,
                    },
                    _ => None,
                };
                if let Some(operation) = operation {
                    fn pure_child(
                        checked: &super::checked_source::CheckedFunction,
                        target: usize,
                        current: super::checked_source::CheckedNodeId,
                    ) -> bool {
                        if current.0 == target {
                            return true;
                        }
                        let node = &checked.nodes()[current.0];
                        matches!(
                            node.kind,
                            CheckedNodeKind::Expression(Term::Group(_) | Term::Tuple(_))
                        ) && node
                            .children
                            .iter()
                            .any(|c| pure_child(checked, target, *c))
                    }
                    if checked.nodes().iter().any(|parent| {
                        matches!(
                            parent.kind,
                            CheckedNodeKind::Expression(
                                Term::Application { .. }
                                    | Term::MethodCall { .. }
                                    | Term::FieldAccess { .. }
                                    | Term::StructLiteral { .. }
                            )
                        ) && parent
                            .children
                            .iter()
                            .any(|child| pure_child(&checked, i, *child))
                    }) {
                        return Err(Error::Unsupported(format!(
                            "`{operation}` is effectful and must be used as a top-level statement"
                        )));
                    }
                }
            }
            for i in 0..checked.nodes().len() {
                if let CheckedNodeKind::Statement(Statement::Let(binding)) =
                    &checked.nodes()[i].kind
                    && binding.operator == neco_rs_parser::LetOperator::LeftArrow
                {
                    let value = checked.nodes()[i].children[0];
                    let allowed = matches!(
                        super::ungroup(&binding.value),
                        Term::If(_)
                            | Term::Loop(_)
                            | Term::Block(_)
                            | Term::Tuple(_)
                            | Term::Match(_)
                    ) || matches!(checked.call(value), Some(ResolvedCall::Builtin(name)) if name.starts_with("IO::"))
                        || matches!(checked.call(value), Some(ResolvedCall::Function(_)))
                            && matches!(
                                super::ungroup(&binding.value),
                                Term::Application { .. } | Term::Path(_)
                            )
                        || checked.nodes()[value.0].path().is_some_and(|path| {
                            let name = path
                                .segments
                                .iter()
                                .map(|s| s.lexeme.as_str())
                                .collect::<Vec<_>>()
                                .join("::");
                            matches!(name.as_str(), "IO::stdin" | "IO::stdout" | "IO::stderr")
                        });
                    if !allowed {
                        return Err(Error::Unsupported(format!(
                            "unsupported effectful expression in entrypoint body: {:?}",
                            binding.value
                        )));
                    }
                }
            }
            for (i, node) in checked.nodes().iter().enumerate() {
                if !executable.contains(&i) {
                    continue;
                }
                if let Some(ResolvedCall::Function(identity)) =
                    checked.call(super::checked_source::CheckedNodeId(i))
                {
                    if imports.contains(identity) && node.path().is_some() {
                        continue;
                    }
                    let value_use = !checked.nodes().iter().any(|parent| {
                        matches!(
                            parent.kind,
                            CheckedNodeKind::Statement(Statement::Expression(_))
                        ) && parent.children.first().is_some_and(|child| child.0 == i)
                    });
                    let arguments = checked
                        .type_arguments(super::checked_source::CheckedNodeId(i))
                        .iter()
                        .map(|t| {
                            source
                                .type_declarations()
                                .concretize_checked(t, &substitutions)
                        })
                        .collect::<Result<Vec<_>>>()?;
                    let (identity, arguments) =
                        source.resolve_function_call(identity, &arguments)?;
                    visit(
                        source,
                        source.function_key(&identity)?,
                        value_use,
                        imports,
                        active,
                        done,
                        &arguments,
                    )?;
                }
            }
            active.pop();
            Ok(())
        }
        let imports = self
            .imported_values()
            .iter()
            .map(|(_, id)| id.clone())
            .collect();
        let mut done = HashSet::new();
        let mut active = vec![];
        for (_, identity) in self.imported_values() {
            visit(
                self,
                self.function_key(identity)?,
                true,
                &imports,
                &mut active,
                &mut done,
                &[],
            )?;
        }
        visit(self, entry, true, &imports, &mut active, &mut done, &[])
    }
}
