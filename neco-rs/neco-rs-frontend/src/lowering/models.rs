//! Model member bodies use the ordinary pure-function checks and CPU lowering.
use std::collections::{HashMap, HashSet};

use neco_rs_parser::{
    ArrowParameter, ArrowTerm, Block, DeclaredName, ElseBranch, FunctionDeclaration, IfStatement,
    Item, ModelDeclaration, ModelMember, ModelMemberKind, ParsedPackage, ParsedSourceFile,
    PathExpression, Span, Term, TypedBinder,
};

use crate::diagnostic::{Diagnostic, Label};
use crate::{Error, Result};

use super::source_context::SourceContext;
use super::source_types::{ConcreteType, TypeDeclarations};
use super::symbol::{DeclarationIdentity, SymbolTable, module_path};
use super::traits::declaration;

const BOOL: &str = "@builtin:bool";
const TRUE: &str = "@builtin:true";
const FALSE: &str = "@builtin:false";
const STATE: &str = "@model:state";

pub(super) fn member_name(model: &str, member: &str) -> String {
    format!("@model:{model}:{member}")
}

pub(super) fn add_member_names(
    names: &mut HashMap<String, String>,
    id: &DeclarationIdentity,
    model: &ModelDeclaration,
    symbols: &SymbolTable<'_>,
) {
    for member in &model.members {
        let function = DeclarationIdentity {
            name: member_name(&model.name.lexeme, &member.name.lexeme),
            ..id.clone()
        };
        names.insert(
            format!("{}::{}", id.name, member.name.lexeme),
            symbols.function_key(&function),
        );
    }
}

pub fn expand(packages: &mut [ParsedPackage]) -> Result<()> {
    for package in packages {
        if !package.source_files.iter().any(|file| {
            file.syntax
                .items
                .iter()
                .any(|item| matches!(item, Item::Model(_)))
        }) {
            continue;
        }
        let mut generated = Vec::new();
        let mut models = HashSet::new();
        let mut other_names = HashSet::new();
        for file in &package.source_files {
            let module = module_path(package, file);
            for item in &file.syntax.items {
                let name = match item {
                    Item::Model(_) => continue,
                    Item::Use(use_) => Some(use_.local_name()),
                    _ => declaration(item).map(|(name, _)| name),
                };
                if let Some(name) = name {
                    other_names.insert((module.clone(), name));
                }
            }
        }
        for (file_index, file) in package.source_files.iter().enumerate() {
            let module = module_path(package, file);
            for item in &file.syntax.items {
                let Item::Model(model) = item else { continue };
                let key = (module.clone(), model.name.lexeme.as_str());
                if other_names.contains(&key) || !models.insert(key) {
                    return Err(error(
                        file,
                        model.name.span,
                        format!("duplicate model declaration `{}`", model.name.lexeme),
                    ));
                }
                for member in &model.members {
                    check_shape(file, member)?;
                    generated.extend(
                        member_functions(model, member)
                            .into_iter()
                            .map(|function| (file_index, Item::Function(function))),
                    );
                }
            }
        }
        for (index, item) in generated {
            package.source_files[index].syntax.items.push(item);
        }
    }
    Ok(())
}

fn check_shape(file: &ParsedSourceFile, member: &ModelMember) -> Result<()> {
    let valid = match member.kind {
        ModelMemberKind::Init => !matches!(super::ungroup(&member.ty), Term::Arrow(_)),
        _ => matches!(
            &member.ty,
            Term::Arrow(ArrowTerm {
                parameter: ArrowParameter::Binder(_),
                result,
            }) if !matches!(super::ungroup(result), Term::Arrow(_))
        ),
    };
    if valid {
        if member.body.tail.is_none() && !member.body.contains_return() {
            return Err(error(
                file,
                member.body.span.unwrap_or(member.name.span),
                "model member body must end with a value expression",
            ));
        }
        return Ok(());
    }
    let expected = match member.kind {
        ModelMemberKind::Init => "initial state must declare a state value type",
        ModelMemberKind::Action { .. } => "action must declare one named state parameter",
        ModelMemberKind::Invariant | ModelMemberKind::Terminal => {
            "predicate must declare one named state parameter"
        }
    };
    Err(error(file, member.name.span, expected))
}

fn member_functions(model: &ModelDeclaration, member: &ModelMember) -> Vec<FunctionDeclaration> {
    let name = member_name(&model.name.lexeme, &member.name.lexeme);
    let make_function = |name, ty, body| FunctionDeclaration {
        token_keyword_pub: None,
        name: DeclaredName {
            name,
            span: Some(member.name.span),
            suffixes: vec![],
        },
        ty,
        requirements: vec![],
        effect: None,
        body,
    };
    let ModelMemberKind::Action { guard, .. } = &member.kind else {
        return vec![make_function(name, member.ty.clone(), member.body.clone())];
    };
    let Term::Arrow(arrow) = &member.ty else {
        unreachable!("checked action signature")
    };
    let update_name = format!("{name}:update");
    let mut functions = vec![make_function(
        update_name.clone(),
        member.ty.clone(),
        member.body.clone(),
    )];
    let path = |name: &str| {
        let mut token = member.name.clone();
        token.lexeme = name.into();
        Term::Path(PathExpression {
            span: None,
            token_keyword_package: None,
            segments: vec![token],
        })
    };
    let call = |name: &str| Term::Application {
        callee: Box::new(path(name)),
        arguments: vec![path(STATE)],
    };
    let enabled = Term::Tuple(vec![path(TRUE), call(&update_name)]);
    let body = if let Some(guard) = guard {
        let guard_name = format!("{name}:guard");
        let mut signature = arrow.clone();
        signature.result = Box::new(path(BOOL));
        functions.push(make_function(
            guard_name.clone(),
            Term::Arrow(signature),
            Block {
                span: Some(guard.span),
                tail: Some(guard.condition.clone()),
                statements: vec![],
                statement_spans: vec![],
            },
        ));
        Term::If(IfStatement {
            span: None,
            condition: Box::new(call(&guard_name)),
            then_block: value_block(enabled),
            else_branch: Some(ElseBranch::Block(value_block(Term::Tuple(vec![
                path(FALSE),
                path(STATE),
            ])))),
        })
    } else {
        enabled
    };
    let ArrowParameter::Binder(binder) = &arrow.parameter else {
        unreachable!("checked state binder")
    };
    let signature = Term::Arrow(ArrowTerm {
        parameter: ArrowParameter::Binder(TypedBinder {
            name: STATE.into(),
            ..binder.clone()
        }),
        result: Box::new(Term::Tuple(vec![path(BOOL), arrow.result.as_ref().clone()])),
    });
    functions.push(make_function(name, signature, value_block(body)));
    functions
}

fn value_block(tail: Term) -> Block {
    Block {
        span: tail.source_span(),
        statements: vec![],
        statement_spans: vec![],
        tail: Some(Box::new(tail)),
    }
}

pub(super) fn validate(
    packages: &[ParsedPackage],
    symbols: &SymbolTable<'_>,
    types: &TypeDeclarations,
) -> Result<()> {
    for package in packages {
        for file in &package.source_files {
            for item in &file.syntax.items {
                let Item::Model(model) = item else { continue };
                let identity = DeclarationIdentity {
                    package: package.manifest.name.clone(),
                    module: module_path(package, file),
                    name: model.name.lexeme.clone(),
                };
                let names = symbols.owned_names_for(&identity);
                let resolve = |term: &Term, fallback| {
                    let mut normalized = term.clone();
                    super::owned_names::term(&mut normalized, &names);
                    types.resolve_term(&normalized).map_err(|e| {
                        error(file, term.source_span().unwrap_or(fallback), e.to_string())
                    })
                };
                let state = resolve(&model.state, model.name.span)?;
                let state_span = model.state.source_span().unwrap_or(model.name.span);
                types
                    .validate_closed_alias(&state, &model.state, &identity)
                    .map_err(|e| error(file, state_span, e.to_string()))?;
                let checked = types.resolve_checked(&types.to_source(&state)?, &HashSet::new())?;
                if matches!(
                    state,
                    ConcreteType::Type | ConcreteType::Kind(_) | ConcreteType::Never
                ) || !types.is_copy(&checked, &HashSet::new())
                {
                    return Err(error(
                        file,
                        state_span,
                        "model state must be a Copy value type",
                    ));
                }

                for member in &model.members {
                    let (result, expected, message) = if let Term::Arrow(arrow) = &member.ty {
                        let ArrowParameter::Binder(binder) = &arrow.parameter else {
                            unreachable!("checked model member signature");
                        };
                        if resolve(&binder.ty, member.name.span)? != state {
                            return Err(error(
                                file,
                                binder.ty.source_span().unwrap_or(member.name.span),
                                "parameter type must match the model state type",
                            ));
                        }
                        match member.kind {
                            ModelMemberKind::Action { .. } => (
                                arrow.result.as_ref(),
                                &state,
                                "action result type must match the model state type",
                            ),
                            _ => (
                                arrow.result.as_ref(),
                                &ConcreteType::Scalar("bool".into()),
                                "predicate result type must be bool",
                            ),
                        }
                    } else {
                        (
                            &member.ty,
                            &state,
                            "initial state type must match the model state type",
                        )
                    };
                    if resolve(result, member.name.span)? != *expected {
                        return Err(error(
                            file,
                            result.source_span().unwrap_or(member.name.span),
                            message,
                        ));
                    }
                }
            }
        }
    }
    Ok(())
}

/// Preserve the ordinary diagnostic and use the enclosing guard or member
/// body when the offending expression has no retained token span.
pub(super) fn locate_member_error(
    mut error: Error,
    context: &SourceContext<'_>,
    function: &str,
    body: &Block,
) -> Error {
    if let Error::Diagnostic(diagnostic) = &mut error
        && diagnostic.primary.is_none()
        && let Some(provenance) = context.provenance
        && let Some(identity) = provenance.identities.get(function)
        && identity.name.starts_with("@model:")
        && let Some(&file) = provenance.files.get(identity)
        && let Ok(source) = provenance.map.file(file)
        && let Some(span) = body.span
    {
        let file = diagnostic
            .sources
            .register(source.logical_name.clone(), source.source.clone());
        if let Ok(span) = diagnostic.sources.parser_span(file, span) {
            diagnostic.primary = Some(Label {
                span,
                message: "model member body".into(),
            });
        }
    }
    error
}

fn error(file: &ParsedSourceFile, span: Span, message: impl Into<String>) -> Error {
    let mut sources = neco_rs_parser::source_map::SourceMap::default();
    let mut primary = None;
    if let Some(source) = &file.source {
        let id = sources.register(file.path.display().to_string(), source.clone());
        if let Ok(span) = sources.parser_span(id, span) {
            primary = Some(Label {
                span,
                message: "model declaration rejected here".into(),
            });
        }
    }
    let mut diagnostic = Diagnostic::new("EMODEL001", message, sources);
    diagnostic.primary = primary;
    Error::Diagnostic(Box::new(diagnostic))
}
