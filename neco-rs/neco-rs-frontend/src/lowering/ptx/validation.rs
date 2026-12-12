use neco_rs_parser::{
    ArrowParameter, Block, ElseBranch, IfStatement, LoopStatement, Statement, Term,
};

use crate::{Error, Result};

// Validate nested body structure before PTX code generation.
pub(super) fn validate_body(block: &Block, function: &str) -> Result<()> {
    for statement in &block.statements {
        match statement {
            Statement::Let(binding) => {
                validate_term(&binding.ty, function)?;
                validate_term(&binding.value, function)?;
            }
            Statement::If(branch) => validate_if(branch, function)?,
            Statement::Loop(loop_) => validate_loop(loop_, function)?,
            Statement::Return(_) => {
                return Err(Error::Unsupported(format!(
                    "PTX function `{function}`: #return is not supported at {:?}",
                    block.span
                )));
            }
            Statement::Break(value) => {
                if let Some(value) = value {
                    validate_term(value, function)?;
                }
            }
            Statement::Continue(arguments) => {
                for argument in arguments {
                    validate_term(argument, function)?;
                }
            }
            Statement::Expression(term) => validate_term(term, function)?,
            Statement::Item(_) => {
                return Err(Error::Unsupported(format!(
                    "nested items are not supported in PTX function `{function}`"
                )));
            }
        }
    }
    if let Some(tail) = &block.tail {
        validate_term(tail, function)?;
    }
    Ok(())
}

fn validate_if(branch: &IfStatement, function: &str) -> Result<()> {
    validate_term(&branch.condition, function)?;
    validate_body(&branch.then_block, function)?;
    match &branch.else_branch {
        Some(ElseBranch::Block(block)) => validate_body(block, function),
        Some(ElseBranch::If(branch)) => validate_if(branch, function),
        None => Ok(()),
    }
}

fn validate_loop(loop_: &LoopStatement, function: &str) -> Result<()> {
    for parameter in &loop_.parameters {
        validate_term(&parameter.binder.ty, function)?;
        validate_term(&parameter.initial, function)?;
    }
    validate_body(&loop_.body, function)
}

fn validate_term(term: &Term, function: &str) -> Result<()> {
    match term {
        Term::Tuple(elements) => {
            for element in elements {
                validate_term(element, function)?;
            }
        }
        Term::Group(inner)
        | Term::MethodCall {
            receiver: inner, ..
        }
        | Term::FieldAccess {
            receiver: inner, ..
        } => validate_term(inner, function)?,
        Term::TypedBinder(binder) => validate_term(&binder.ty, function)?,
        Term::Block(block) => validate_body(block, function)?,
        Term::If(branch) => validate_if(branch, function)?,
        Term::Loop(loop_) => validate_loop(loop_, function)?,
        Term::Match(_) => {
            return Err(Error::Unsupported(format!(
                "PTX function `{function}`: `#match` is not supported"
            )));
        }
        Term::Application { callee, arguments } => {
            validate_term(callee, function)?;
            for argument in arguments {
                validate_term(argument, function)?;
            }
        }
        Term::StructLiteral { fields, .. } => {
            for field in fields {
                validate_term(&field.value, function)?;
            }
        }
        Term::Arrow(arrow) => {
            match &arrow.parameter {
                ArrowParameter::Binder(binder) => validate_term(&binder.ty, function)?,
                ArrowParameter::Domain(domain) => validate_term(domain, function)?,
            }
            validate_term(&arrow.result, function)?;
        }
        Term::Forall(forall) => {
            validate_term(&forall.binder.ty, function)?;
            validate_term(&forall.body, function)?;
        }
        Term::Unit
        | Term::StringLiteral(_)
        | Term::CharLiteral(_)
        | Term::IntegerLiteral(_)
        | Term::Path(_) => {}
    }
    Ok(())
}
