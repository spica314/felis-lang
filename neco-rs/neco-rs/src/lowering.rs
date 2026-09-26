mod aggregate_storage;
mod copy_adt;
mod declarations;
mod expr;
mod if_values;
mod loops;
mod owned;
mod owned_cuda;
pub(crate) mod owned_io;
mod owned_names;
mod owned_rc;
mod ownership;
mod package;
mod ptx;
mod pure;
mod scalar;
mod symbol;
mod typecheck;

use neco_rs_parser::{
    BindingPattern, ElseBranch, Item, LetOperator, MatchExpression, ParsedPackage, Statement, Term,
};
use std::collections::{HashMap, HashSet};

use crate::effect::{Value, bind_pattern, lower_effect};
use crate::ir::{
    ArrayAllocation, ArrayElementType, ArrayKind, ConditionExpr, ConstructorValue, ExitCodeExpr,
    I32Expr, LoweredProgram, Operation,
};
use crate::{Error, Result};

use declarations::{
    ConstructorSignature, PureFunction, StatementFunction, StructSignature,
    collect_builtin_aliases, collect_constructors, collect_pure_functions,
    collect_statement_functions, collect_structs,
};
use expr::lower_condition_expr;
use package::initialize_zero_arg_use_bindings;
use ptx::{collect_ptx_functions, initialize_compile_ptx_bindings};
use pure::{
    dynamic_rc_constructor_pattern_bindings, lower_function_call_statement,
    lower_function_call_value, lower_pure_value, pattern_match_bindings, substitute_type_bindings,
};
use symbol::SymbolTable;
pub(crate) use typecheck::validate_value_against_type;

pub(crate) use expr::{
    lower_bool_expr, lower_f32_expr, lower_i32_expr, lower_i64_expr, lower_u8_expr,
    normalize_numeric_literal_arguments,
};

#[derive(Clone)]
pub(crate) struct LoweringState {
    pub(crate) environment: HashMap<String, Value>,
    pub(crate) next_array_slot: usize,
    pub(crate) next_i32_slot: usize,
    pub(crate) next_i64_slot: usize,
    pub(crate) next_f32_slot: usize,
    pub(crate) next_u8_slot: usize,
    pub(crate) next_bool_slot: usize,
    pub(crate) io_effect_allowed: bool,
    pub(crate) owned_values: bool,
    functions: HashMap<String, PureFunction>,
    statement_functions: HashMap<String, StatementFunction>,
    constructors: HashMap<String, ConstructorSignature>,
    structs: HashMap<String, StructSignature>,
    builtin_aliases: HashMap<String, String>,
    pure_function_call_stack: Vec<String>,
    statement_function_call_stack: Vec<String>,
    loop_context: Option<std::rc::Rc<std::cell::RefCell<loops::LoopContext>>>,
}

impl LoweringState {
    fn new() -> Self {
        Self {
            environment: HashMap::new(),
            next_array_slot: 0,
            next_i32_slot: 0,
            next_i64_slot: 0,
            next_f32_slot: 0,
            next_u8_slot: 0,
            next_bool_slot: 0,
            io_effect_allowed: false,
            owned_values: true,
            functions: HashMap::new(),
            statement_functions: HashMap::new(),
            constructors: HashMap::new(),
            structs: HashMap::new(),
            builtin_aliases: HashMap::new(),
            pure_function_call_stack: Vec::new(),
            statement_function_call_stack: Vec::new(),
            loop_context: None,
        }
    }

    fn child_scope(&self) -> Self {
        self.clone()
    }

    fn merge_allocations_from(&mut self, scoped_state: &Self) {
        self.next_array_slot = self.next_array_slot.max(scoped_state.next_array_slot);
        self.next_i32_slot = self.next_i32_slot.max(scoped_state.next_i32_slot);
        self.next_i64_slot = self.next_i64_slot.max(scoped_state.next_i64_slot);
        self.next_f32_slot = self.next_f32_slot.max(scoped_state.next_f32_slot);
        self.next_u8_slot = self.next_u8_slot.max(scoped_state.next_u8_slot);
        self.next_bool_slot = self.next_bool_slot.max(scoped_state.next_bool_slot);
    }

    pub(crate) fn allocate_array(
        &mut self,
        element_type: ArrayElementType,
        kind: ArrayKind,
        len: usize,
        program: &mut LoweredProgram,
    ) -> usize {
        let slot = self.next_array_slot;
        self.next_array_slot += 1;
        program.arrays.push(ArrayAllocation {
            descriptor_alias: None,
            owned: self.owned_values,
            slot,
            len,
            element_type,
            kind,
        });
        slot
    }

    pub(crate) fn allocate_i32_slot(&mut self) -> usize {
        let slot = self.next_i32_slot;
        self.next_i32_slot += 1;
        slot
    }

    pub(crate) fn allocate_i64_slot(&mut self) -> usize {
        let slot = self.next_i64_slot;
        self.next_i64_slot += 1;
        slot
    }

    pub(crate) fn allocate_f32_slot(&mut self) -> usize {
        let slot = self.next_f32_slot;
        self.next_f32_slot += 1;
        slot
    }

    pub(crate) fn allocate_u8_slot(&mut self) -> usize {
        let slot = self.next_u8_slot;
        self.next_u8_slot += 1;
        slot
    }

    pub(crate) fn allocate_bool_slot(&mut self) -> usize {
        let slot = self.next_bool_slot;
        self.next_bool_slot += 1;
        slot
    }

    pub(crate) fn resolve_builtin_alias<'a>(&'a self, name: &'a str) -> &'a str {
        self.builtin_aliases
            .get(name)
            .map(|builtin| builtin.as_str())
            .unwrap_or(name)
    }
}

pub(super) fn allocate_heap_slot(program: &mut LoweredProgram) -> usize {
    let slot = program.heap_slots;
    program.heap_slots += 1;
    slot
}

pub(crate) fn lower_package_to_program(package: &ParsedPackage) -> Result<LoweredProgram> {
    let entrypoint_names = package
        .source_files
        .iter()
        .flat_map(|file| file.syntax.items.iter())
        .filter_map(|item| match item {
            Item::EntryPoint(entrypoint) => Some(entrypoint.token_ident.lexeme.as_str()),
            _ => None,
        })
        .collect::<Vec<_>>();
    let [entrypoint_name] = entrypoint_names.as_slice() else {
        return match entrypoint_names.as_slice() {
            [] => Err(Error::Unsupported(
                "missing #entrypoint declaration".to_string(),
            )),
            names => Err(Error::Unsupported(format!(
                "multiple #entrypoint declarations are not supported: {}",
                names.join(", ")
            ))),
        };
    };

    let main_fn = package
        .source_files
        .iter()
        .flat_map(|file| file.syntax.items.iter())
        .find_map(|item| match item {
            Item::Function(function) if function.name.name == *entrypoint_name => Some(function),
            _ => None,
        })
        .ok_or_else(|| {
            Error::Unsupported(format!(
                "missing function body for entrypoint `{entrypoint_name}`"
            ))
        })?;

    validate_entrypoint_signature(main_fn)?;

    if !main_fn
        .body
        .tail
        .as_deref()
        .is_some_and(|tail| matches!(ungroup(tail), Term::Unit | Term::If(_)))
    {
        return Err(Error::Unsupported(
            "entrypoint body must end with `()`".to_string(),
        ));
    }

    let mut program = LoweredProgram {
        operations: Vec::new(),
        data: Vec::new(),
        compiled_ptx: Vec::new(),
        arrays: Vec::new(),
        heap_slots: 0,
        i32_slots: 0,
        i64_slots: 0,
        f32_slots: 0,
        u8_slots: 0,
        bool_slots: 0,
        requires_argv: false,
    };
    let mut state = LoweringState::new();
    let callable_packages = package::collect_owned_packages(package)?;
    let symbols = SymbolTable::build(&callable_packages);
    state.functions = collect_pure_functions(&symbols)?;
    state.statement_functions = collect_statement_functions(&symbols)?;
    state.constructors = collect_constructors(&symbols)?;
    state.structs = collect_structs(&symbols)?;
    state.builtin_aliases = collect_builtin_aliases(&symbols)?;
    for f in symbols
        .function_declarations()
        .filter(|f| f.effect.as_ref().is_some_and(|e| e.lexeme == "PTX"))
    {
        state.statement_functions.insert(
            f.name.name.clone(),
            declarations::statement_function_from_decl(f)?,
        );
    }
    for item in package.source_files.iter().flat_map(|f| &f.syntax.items) {
        if let neco_rs_parser::Item::CompilePtx(c) = item {
            state.environment.insert(
                c.value_name.clone(),
                Value::StaticBytes { slot: usize::MAX },
            );
        }
    }
    owned_names::normalize(&mut state, symbols.owned_names());
    ownership::check(&state)?;
    state
        .environment
        .retain(|_, value| !matches!(value, Value::StaticBytes { slot } if *slot == usize::MAX));
    let mut ptx_functions = collect_ptx_functions(&symbols)?;
    ptx::normalize_owned_functions(&mut ptx_functions, &state);
    initialize_compile_ptx_bindings(package, &symbols, &ptx_functions, &mut state, &mut program)?;
    initialize_zero_arg_use_bindings(package, &symbols, &mut state, &mut program)?;
    state.io_effect_allowed = function_has_io_effect(main_fn);
    let mut terminated = false;

    let main_body = state.statement_functions[*entrypoint_name].body.clone();
    for statement in &main_body.statements {
        if terminated {
            return Err(Error::Unsupported(
                "statements after `IO::sys_exit` are not supported".to_string(),
            ));
        }

        terminated = lower_statement(statement, &mut state, &mut program)?;
    }

    if let Some(tail) = main_body.tail.as_deref()
        && matches!(ungroup(tail), Term::If(_))
    {
        if terminated {
            return Err(statements_after_termination_error(&program.operations));
        }
        ensure_no_nested_io_effects(tail, &state)?;
        let start = program.operations.len();
        let value = lower_pure_value(tail, &state, &mut program)?;
        validate_value_against_type(&value, &Term::Unit, &program)?;
        terminated = if_values::operations_terminate(&program.operations[start..]);
    }

    if !terminated {
        program
            .operations
            .push(Operation::Exit(ExitCodeExpr::I32(I32Expr::Literal(0))));
    }

    program.i32_slots = program.i32_slots.max(state.next_i32_slot);
    program.i64_slots = program.i64_slots.max(state.next_i64_slot);
    program.f32_slots = program.f32_slots.max(state.next_f32_slot);
    program.u8_slots = program.u8_slots.max(state.next_u8_slot);
    program.bool_slots = program.bool_slots.max(state.next_bool_slot);

    Ok(program)
}

fn validate_entrypoint_signature(function: &neco_rs_parser::FunctionDeclaration) -> Result<()> {
    if function
        .effect
        .as_ref()
        .is_some_and(|effect| effect.lexeme != "IO")
    {
        return Err(Error::Unsupported(format!(
            "entrypoint `{}` effect must be `IO`",
            function.name.name
        )));
    }

    let mut parameter_count = 0;
    let mut current = &function.ty;
    while let Term::Arrow(arrow) = current {
        parameter_count += 1;
        current = arrow.result.as_ref();
    }

    if parameter_count != 0 {
        return Err(Error::Unsupported(format!(
            "entrypoint `{}` must not declare parameters",
            function.name.name
        )));
    }

    if !matches!(current, Term::Unit) {
        return Err(Error::Unsupported(format!(
            "entrypoint `{}` must declare result type `()`",
            function.name.name
        )));
    }

    Ok(())
}

fn function_has_io_effect(function: &neco_rs_parser::FunctionDeclaration) -> bool {
    function
        .effect
        .as_ref()
        .is_some_and(|effect| effect.lexeme == "IO")
}

pub(super) fn lower_statement(
    statement: &Statement,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<bool> {
    loops::sync_slots(state, program);
    let start = program.operations.len();
    let terminated = match statement {
        Statement::Let(let_stmt) => match let_stmt.operator {
            LetOperator::Equals => {
                ensure_not_effectful_let_value(let_stmt.value.as_ref(), state)?;
                ensure_no_nested_io_effects(let_stmt.value.as_ref(), state)?;
                lower_let_equals_statement(
                    &let_stmt.binder,
                    let_stmt.inferred,
                    let_stmt.ty.as_ref(),
                    let_stmt.value.as_ref(),
                    state,
                    program,
                )?;
                Ok(false)
            }
            LetOperator::LeftArrow => {
                ensure_io_effect_allowed(state, "effectful operation")?;
                ensure_no_nested_io_effects(let_stmt.value.as_ref(), state)?;
                if matches!(
                    ungroup(let_stmt.value.as_ref()),
                    Term::If(_) | Term::Loop(_) | Term::Block(_) | Term::Tuple(_)
                ) {
                    lower_let_equals_statement(
                        &let_stmt.binder,
                        let_stmt.inferred,
                        &let_stmt.ty,
                        &let_stmt.value,
                        state,
                        program,
                    )?;
                    return Ok(if_values::operations_terminate(
                        &program.operations[start..],
                    ));
                }
                if let Some(value) =
                    lower_function_call_value(let_stmt.value.as_ref(), state, program)?
                {
                    let ty = substitute_type_bindings(
                        let_stmt.ty.as_ref(),
                        &type_bindings_from_environment(&state.environment),
                    );
                    if !let_stmt.inferred {
                        validate_value_against_type(&value, &ty, program)?;
                    }
                    bind_pattern(&let_stmt.binder, value, &mut state.environment)?;
                    return Ok(false);
                }
                let ty = substitute_type_bindings(
                    let_stmt.ty.as_ref(),
                    &type_bindings_from_environment(&state.environment),
                );
                lower_effect(
                    &let_stmt.binder,
                    &ty,
                    let_stmt.value.as_ref(),
                    state,
                    program,
                )
            }
        },
        Statement::Expression(term) => lower_expression_statement(term.as_ref(), state, program),
        Statement::If(if_stmt) => lower_if_statement(if_stmt, state, program),
        Statement::Loop(loop_stmt) => {
            loops::lower_loop_value(loop_stmt, state, program)?;
            Ok(false)
        }
        Statement::Break(value) => loops::lower_break(value.as_deref(), state, program),
        Statement::Continue(arguments) => loops::lower_continue(arguments, state, program),
        Statement::Item(_) => Err(Error::Unsupported(
            "items inside entrypoint bodies are not supported".to_string(),
        )),
    }?;
    Ok(terminated
        || (matches!(statement, Statement::Let(_))
            && if_values::operations_terminate(&program.operations[start..])))
}

fn lower_if_statement(
    if_stmt: &neco_rs_parser::IfStatement,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<bool> {
    ensure_no_io_effects(if_stmt.condition.as_ref(), state)?;
    reject_control_flow_block_tail(if_stmt.then_block.tail.as_deref(), "#if")?;
    let condition = lower_condition_expr(if_stmt.condition.as_ref(), state, program)?;
    let mut then_state = state.child_scope();
    let mut then_operations = Vec::new();
    let mut then_program = LoweredProgram {
        operations: Vec::new(),
        data: std::mem::take(&mut program.data),
        compiled_ptx: program.compiled_ptx.clone(),
        arrays: std::mem::take(&mut program.arrays),
        heap_slots: program.heap_slots,
        i32_slots: program.i32_slots,
        i64_slots: program.i64_slots,
        f32_slots: program.f32_slots,
        u8_slots: program.u8_slots,
        bool_slots: program.bool_slots,
        requires_argv: program.requires_argv,
    };
    let mut else_terminated = false;
    let mut then_terminated = false;
    for statement in &if_stmt.then_block.statements {
        if then_terminated {
            return Err(statements_after_termination_error(&then_program.operations));
        }
        then_terminated = lower_statement(statement, &mut then_state, &mut then_program)?;
    }
    then_operations.append(&mut then_program.operations);
    let mut else_operations = Vec::new();
    let mut next_array_slot = then_state.next_array_slot;
    let mut next_i32_slot = then_state.next_i32_slot;
    let mut next_i64_slot = then_state.next_i64_slot;
    let mut next_f32_slot = then_state.next_f32_slot;
    let mut next_u8_slot = then_state.next_u8_slot;
    let mut next_bool_slot = then_state.next_bool_slot;

    if let Some(else_branch) = &if_stmt.else_branch {
        let mut else_state = state.child_scope();
        let mut else_program = LoweredProgram {
            operations: Vec::new(),
            data: then_program.data,
            compiled_ptx: then_program.compiled_ptx.clone(),
            arrays: then_program.arrays,
            heap_slots: then_program.heap_slots,
            i32_slots: then_program.i32_slots,
            i64_slots: then_program.i64_slots,
            f32_slots: then_program.f32_slots,
            u8_slots: then_program.u8_slots,
            bool_slots: then_program.bool_slots,
            requires_argv: then_program.requires_argv,
        };
        match else_branch {
            ElseBranch::Block(else_block) => {
                reject_control_flow_block_tail(else_block.tail.as_deref(), "#else")?;
                for statement in &else_block.statements {
                    if else_terminated {
                        return Err(statements_after_termination_error(&else_program.operations));
                    }
                    else_terminated =
                        lower_statement(statement, &mut else_state, &mut else_program)?;
                }
            }
            ElseBranch::If(else_if) => {
                else_terminated = lower_if_statement(else_if, &mut else_state, &mut else_program)?;
            }
        }
        else_operations.append(&mut else_program.operations);
        program.data = else_program.data;
        program.arrays = else_program.arrays;
        program.heap_slots = program.heap_slots.max(else_program.heap_slots);
        program.requires_argv = else_program.requires_argv;
        next_array_slot = next_array_slot.max(else_state.next_array_slot);
        next_i32_slot = next_i32_slot.max(else_state.next_i32_slot);
        next_i64_slot = next_i64_slot.max(else_state.next_i64_slot);
        next_f32_slot = next_f32_slot.max(else_state.next_f32_slot);
        next_u8_slot = next_u8_slot.max(else_state.next_u8_slot);
        next_bool_slot = next_bool_slot.max(else_state.next_bool_slot);
    } else {
        program.data = then_program.data;
        program.arrays = then_program.arrays;
        program.heap_slots = program.heap_slots.max(then_program.heap_slots);
        program.requires_argv = then_program.requires_argv;
    }
    state.next_array_slot = next_array_slot;
    state.next_i32_slot = next_i32_slot;
    state.next_i64_slot = next_i64_slot;
    state.next_f32_slot = next_f32_slot;
    state.next_u8_slot = next_u8_slot;
    state.next_bool_slot = next_bool_slot;
    program.i32_slots = program.i32_slots.max(next_i32_slot);
    program.i64_slots = program.i64_slots.max(next_i64_slot);
    program.f32_slots = program.f32_slots.max(next_f32_slot);
    program.u8_slots = program.u8_slots.max(next_u8_slot);
    program.bool_slots = program.bool_slots.max(next_bool_slot);
    let terminated = then_terminated && else_terminated;
    program.operations.push(Operation::If {
        condition,
        then_operations,
        else_operations,
    });
    // Loop bodies need definite transfer on both branches. Preserve the existing
    // entrypoint/function fallthrough behavior outside a lexical loop.
    Ok(terminated && state.loop_context.is_some())
}

fn reject_control_flow_block_tail(tail: Option<&Term>, block_kind: &str) -> Result<()> {
    if tail.is_some() {
        return Err(Error::Unsupported(format!(
            "tail expressions in `{block_kind}` statement blocks are not supported"
        )));
    }
    Ok(())
}

fn statements_after_termination_error(operations: &[Operation]) -> Error {
    match operations.last() {
        Some(Operation::Exit(_)) => {
            Error::Unsupported("statements after `IO::sys_exit` are not supported".to_string())
        }
        _ => Error::Unsupported("statements after loop control are not supported".to_string()),
    }
}

fn lower_let_equals_statement(
    binder: &BindingPattern,
    inferred: bool,
    ty: &Term,
    value_term: &Term,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<()> {
    let value = match lower_function_call_value(value_term, state, program)? {
        Some(value) => value,
        None => lower_pure_value(value_term, state, program)?,
    };
    let ty = substitute_type_bindings(ty, &type_bindings_from_environment(&state.environment));
    if !inferred {
        validate_value_against_type(&value, &ty, program)?;
    }
    bind_pattern(binder, value, &mut state.environment)?;
    Ok(())
}

fn type_bindings_from_environment(environment: &HashMap<String, Value>) -> HashMap<String, Term> {
    environment
        .iter()
        .filter_map(|(name, value)| match value {
            Value::Type(ty) => Some((name.clone(), ty.clone())),
            _ => None,
        })
        .collect()
}

fn lower_expression_statement(
    term: &Term,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<bool> {
    if let Some(value) = owned_rc::lower(term, state, program)? {
        if !matches!(value, Value::Unit) {
            return Err(Error::Unsupported("unused RC owner".into()));
        }
        return Ok(false);
    }
    if let Some(value) = owned::lower(term, state, program)? {
        validate_value_against_type(&value, &Term::Unit, program)?;
        return Ok(false);
    }

    ensure_no_nested_io_effects(term, state)?;
    if let Term::Loop(loop_expr) = ungroup(term) {
        loops::lower_loop_value(loop_expr, state, program)?;
        return Ok(false);
    }
    if let Term::Block(block) = term {
        return lower_effectful_block(block, state, program);
    }
    if matches!(term, Term::Unit) {
        return Ok(false);
    }
    if let Term::Match(match_expr) = term {
        return lower_match_expression_statement(match_expr, state, program);
    }
    if let Some(terminated) = lower_function_call_statement(term, state, program)? {
        return Ok(terminated && state.loop_context.is_some());
    }

    Err(Error::Unsupported(format!(
        "unsupported expression statement in entrypoint body: {term:?}"
    )))
}

pub(crate) fn ensure_io_effect_allowed(state: &LoweringState, operation: &str) -> Result<()> {
    if state.io_effect_allowed {
        return Ok(());
    }
    Err(Error::Unsupported(format!(
        "`{operation}` requires `#with IO`"
    )))
}

fn ensure_no_nested_io_effects(term: &Term, state: &LoweringState) -> Result<()> {
    ensure_no_io_effects_below_root(term, state, true)
}

fn ungroup(mut term: &Term) -> &Term {
    while let Term::Group(inner) = term {
        term = inner;
    }
    term
}

fn ensure_not_effectful_let_value(term: &Term, state: &LoweringState) -> Result<()> {
    if matches!(
        ungroup(term),
        Term::If(_) | Term::Loop(_) | Term::Block(_) | Term::Tuple(_)
    ) && term_uses_io_builtin(term, state, &mut HashSet::new())
    {
        return Err(Error::Unsupported(
            "effectful if, loop or block must be bound with `<-`".to_string(),
        ));
    }
    if let Some(operation) = root_io_statement_function_call_name(term, state) {
        return Err(Error::Unsupported(format!(
            "`{operation}` is effectful and must be bound with `<-`"
        )));
    }
    Ok(())
}

fn root_io_statement_function_call_name<'a>(
    term: &'a Term,
    state: &'a LoweringState,
) -> Option<&'a str> {
    match term {
        Term::Group(inner) => root_io_statement_function_call_name(inner, state),
        Term::Application { callee, .. } => {
            let name = single_segment_path_name(callee.as_ref())?;
            let function = state.statement_functions.get(name)?;
            (function.effect.as_deref() == Some("IO")
                && statement_function_uses_io_builtin(function, state, &mut HashSet::new()))
            .then_some(name)
        }
        _ => None,
    }
}

fn statement_function_uses_io_builtin(
    function: &StatementFunction,
    state: &LoweringState,
    visited: &mut HashSet<String>,
) -> bool {
    block_uses_io_builtin(&function.body, state, visited)
}

fn block_uses_io_builtin(
    block: &neco_rs_parser::Block,
    state: &LoweringState,
    visited: &mut HashSet<String>,
) -> bool {
    block.statements.iter().any(|statement| match statement {
        Statement::Let(let_stmt) => term_uses_io_builtin(let_stmt.value.as_ref(), state, visited),
        Statement::Expression(term) => term_uses_io_builtin(term.as_ref(), state, visited),
        Statement::If(if_stmt) => if_statement_uses_io_builtin(if_stmt, state, visited),
        Statement::Loop(loop_stmt) => loop_uses_io_builtin(loop_stmt, state, visited),
        Statement::Break(value) => value
            .as_deref()
            .is_some_and(|term| term_uses_io_builtin(term, state, visited)),
        Statement::Continue(arguments) => arguments
            .iter()
            .any(|term| term_uses_io_builtin(term, state, visited)),
        Statement::Item(_) => false,
    }) || block
        .tail
        .as_deref()
        .is_some_and(|tail| term_uses_io_builtin(tail, state, visited))
}

fn if_statement_uses_io_builtin(
    if_stmt: &neco_rs_parser::IfStatement,
    state: &LoweringState,
    visited: &mut HashSet<String>,
) -> bool {
    term_uses_io_builtin(if_stmt.condition.as_ref(), state, visited)
        || block_uses_io_builtin(&if_stmt.then_block, state, visited)
        || match &if_stmt.else_branch {
            Some(ElseBranch::Block(block)) => block_uses_io_builtin(block, state, visited),
            Some(ElseBranch::If(if_stmt)) => if_statement_uses_io_builtin(if_stmt, state, visited),
            None => false,
        }
}

fn loop_uses_io_builtin(
    loop_expr: &neco_rs_parser::LoopStatement,
    state: &LoweringState,
    visited: &mut HashSet<String>,
) -> bool {
    loop_expr
        .parameters
        .iter()
        .any(|parameter| term_uses_io_builtin(&parameter.initial, state, visited))
        || block_uses_io_builtin(&loop_expr.body, state, visited)
}

fn term_uses_io_builtin(term: &Term, state: &LoweringState, visited: &mut HashSet<String>) -> bool {
    if owned_io_builtin_name(term, state).is_some() {
        return true;
    }

    if state.owned_values
        && let Term::Application { callee, arguments } = ungroup(term)
        && let Some(name) = single_segment_path_name(ungroup(callee))
        && let Some(f) = state.statement_functions.get(name)
    {
        return f.effect.as_deref() == Some("IO")
            || arguments
                .iter()
                .any(|a| term_uses_io_builtin(a, state, visited));
    }

    if owned::builtin(term, state).is_some() {
        return match term {
            Term::Application { arguments, .. } => arguments
                .iter()
                .any(|a| term_uses_io_builtin(a, state, visited)),
            _ => false,
        };
    }
    match term {
        Term::Tuple(elements) => elements
            .iter()
            .any(|element| term_uses_io_builtin(element, state, visited)),
        Term::Group(inner) => term_uses_io_builtin(inner, state, visited),
        Term::Path(path) => simple_path_segments(path)
            .is_some_and(|segments| matches!(segments.as_slice(), ["IO", _])),
        Term::Application { callee, arguments } => {
            if let Term::Path(path) = callee.as_ref()
                && let Some(segments) = simple_path_segments(path)
            {
                if matches!(segments.as_slice(), ["IO", _]) {
                    return true;
                }
                if let [name] = segments.as_slice()
                    && visited.insert((*name).to_string())
                    && let Some(function) = state.statement_functions.get(*name)
                    && function.effect.as_deref() == Some("IO")
                    && statement_function_uses_io_builtin(function, state, visited)
                {
                    return true;
                }
            }
            arguments
                .iter()
                .any(|argument| term_uses_io_builtin(argument, state, visited))
        }
        Term::MethodCall { receiver, .. } => term_uses_io_builtin(receiver, state, visited),
        Term::FieldAccess { receiver, .. } => term_uses_io_builtin(receiver, state, visited),
        Term::StructLiteral { fields, .. } => fields
            .iter()
            .any(|field| term_uses_io_builtin(&field.value, state, visited)),
        Term::Arrow(arrow) => match &arrow.parameter {
            neco_rs_parser::ArrowParameter::Binder(binder) => {
                term_uses_io_builtin(&binder.ty, state, visited)
                    || term_uses_io_builtin(&arrow.result, state, visited)
            }
            neco_rs_parser::ArrowParameter::Domain(domain) => {
                term_uses_io_builtin(domain, state, visited)
                    || term_uses_io_builtin(&arrow.result, state, visited)
            }
        },
        Term::Forall(forall) => {
            term_uses_io_builtin(&forall.binder.ty, state, visited)
                || term_uses_io_builtin(&forall.body, state, visited)
        }
        Term::Block(block) => block_uses_io_builtin(block, state, visited),
        Term::If(branch) => if_statement_uses_io_builtin(branch, state, visited),
        Term::Loop(loop_expr) => loop_uses_io_builtin(loop_expr, state, visited),
        Term::Match(match_expr) => {
            term_uses_io_builtin(match_expr.scrutinee.as_ref(), state, visited)
                || match_expr
                    .arms
                    .iter()
                    .any(|arm| term_uses_io_builtin(arm.result.as_ref(), state, visited))
        }
        Term::Unit
        | Term::StringLiteral(_)
        | Term::CharLiteral(_)
        | Term::IntegerLiteral(_)
        | Term::TypedBinder(_) => false,
    }
}

fn ensure_no_io_effects(term: &Term, state: &LoweringState) -> Result<()> {
    ensure_no_io_effects_below_root(term, state, false)
}

fn ensure_no_io_effects_below_root(
    term: &Term,
    state: &LoweringState,
    allow_root_effect: bool,
) -> Result<()> {
    if !allow_root_effect && let Some(operation) = io_effect_operation_name(term, state) {
        return Err(Error::Unsupported(format!(
            "`{operation}` is effectful and must be used as a top-level statement"
        )));
    }

    match term {
        Term::Tuple(elements) => {
            for element in elements {
                ensure_no_io_effects_below_root(element, state, allow_root_effect)?;
            }
            Ok(())
        }
        Term::Group(inner) => ensure_no_io_effects_below_root(inner, state, allow_root_effect),
        Term::Application { arguments, .. } => {
            for argument in arguments {
                ensure_no_io_effects(argument, state)?;
            }
            Ok(())
        }
        Term::MethodCall { receiver, .. } | Term::FieldAccess { receiver, .. } => {
            ensure_no_io_effects(receiver, state)
        }
        Term::StructLiteral { fields, .. } => {
            for field in fields {
                ensure_no_io_effects(&field.value, state)?;
            }
            Ok(())
        }
        Term::Arrow(arrow) => {
            match &arrow.parameter {
                neco_rs_parser::ArrowParameter::Binder(binder) => {
                    ensure_no_io_effects(&binder.ty, state)?;
                }
                neco_rs_parser::ArrowParameter::Domain(domain) => {
                    ensure_no_io_effects(domain, state)?;
                }
            }
            ensure_no_io_effects(&arrow.result, state)
        }
        Term::Forall(forall) => {
            ensure_no_io_effects(&forall.binder.ty, state)?;
            ensure_no_io_effects(&forall.body, state)
        }
        Term::Block(block) => {
            for statement in &block.statements {
                match statement {
                    Statement::Let(let_stmt) => {
                        ensure_no_nested_io_effects(let_stmt.value.as_ref(), state)?;
                    }
                    Statement::Expression(term) => {
                        ensure_no_nested_io_effects(term.as_ref(), state)?;
                    }
                    Statement::If(if_stmt) => {
                        ensure_no_io_effects(if_stmt.condition.as_ref(), state)?;
                    }
                    Statement::Loop(loop_stmt) => {
                        ensure_no_io_effects_below_root(
                            &Term::Block(loop_stmt.body.clone()),
                            state,
                            false,
                        )?;
                    }
                    Statement::Break(value) => {
                        if let Some(value) = value {
                            ensure_no_nested_io_effects(value, state)?;
                        }
                    }
                    Statement::Continue(arguments) => {
                        for argument in arguments {
                            ensure_no_nested_io_effects(argument, state)?;
                        }
                    }
                    Statement::Item(_) => {}
                }
            }
            if let Some(tail) = block.tail.as_deref() {
                ensure_no_nested_io_effects(tail, state)?;
            }
            Ok(())
        }
        Term::If(branch) => {
            ensure_no_io_effects(&branch.condition, state)?;
            if !allow_root_effect
                && if_statement_uses_io_builtin(branch, state, &mut HashSet::new())
            {
                return Err(Error::Unsupported(
                    "effectful if must be used as a top-level expression".to_string(),
                ));
            }
            ensure_no_io_effects_below_root(&Term::Block(branch.then_block.clone()), state, true)?;
            match &branch.else_branch {
                Some(ElseBranch::Block(block)) => {
                    ensure_no_io_effects_below_root(&Term::Block(block.clone()), state, true)
                }
                Some(ElseBranch::If(branch)) => {
                    ensure_no_io_effects_below_root(&Term::If(*branch.clone()), state, true)
                }
                None => Ok(()),
            }
        }
        Term::Loop(loop_expr) => {
            if !allow_root_effect && loop_uses_io_builtin(loop_expr, state, &mut HashSet::new()) {
                return Err(Error::Unsupported(
                    "effectful loop must be used as a top-level expression".to_string(),
                ));
            }
            for parameter in &loop_expr.parameters {
                ensure_no_nested_io_effects(&parameter.initial, state)?;
            }
            ensure_no_io_effects_below_root(&Term::Block(loop_expr.body.clone()), state, true)
        }
        Term::Match(match_expr) => {
            ensure_no_io_effects(match_expr.scrutinee.as_ref(), state)?;
            for arm in &match_expr.arms {
                ensure_no_nested_io_effects(arm.result.as_ref(), state)?;
            }
            Ok(())
        }
        Term::Unit
        | Term::StringLiteral(_)
        | Term::CharLiteral(_)
        | Term::IntegerLiteral(_)
        | Term::Path(_)
        | Term::TypedBinder(_) => Ok(()),
    }
}

fn owned_io_builtin_name(term: &Term, state: &LoweringState) -> Option<String> {
    if !state.owned_values {
        return None;
    }
    let callee = match ungroup(term) {
        Term::Application { callee, .. } => ungroup(callee),
        t => t,
    };
    let name = single_segment_path_name(callee)?;
    if state.statement_functions.contains_key(name) {
        return None;
    }
    let id = state.resolve_builtin_alias(name);
    id.starts_with("IO::").then(|| id.to_string())
}
fn io_effect_operation_name(term: &Term, state: &LoweringState) -> Option<String> {
    if let Some(id) = owned_io_builtin_name(term, state) {
        return Some(id);
    }

    if state.owned_values {
        let callee = match ungroup(term) {
            Term::Application { callee, .. } => ungroup(callee),
            t => t,
        };
        if let Some(name) = single_segment_path_name(callee)
            && let Some(f) = state.statement_functions.get(name)
        {
            return (f.effect.as_deref() == Some("IO")).then(|| name.to_string());
        }
    }

    if owned::builtin(term, state).is_some() {
        return None;
    }
    match term {
        Term::Group(inner) => io_effect_operation_name(inner, state),
        Term::Path(path) => {
            let segments = simple_path_segments(path)?;
            match segments.as_slice() {
                ["IO", name] => Some(format!("IO::{name}")),
                [name] => state.statement_functions.get(*name).and_then(|function| {
                    (function.effect.as_deref() == Some("IO")).then(|| (*name).to_string())
                }),
                _ => None,
            }
        }
        Term::Application { callee, .. } => {
            let Term::Path(path) = callee.as_ref() else {
                return None;
            };
            let segments = simple_path_segments(path)?;
            match segments.as_slice() {
                ["IO", name] => Some(format!("IO::{name}")),
                [name] => state.statement_functions.get(*name).and_then(|function| {
                    (function.effect.as_deref() == Some("IO")).then(|| (*name).to_string())
                }),
                _ => None,
            }
        }
        _ => None,
    }
}

fn simple_path_segments(path: &neco_rs_parser::PathExpression) -> Option<Vec<&str>> {
    if path.token_keyword_package.is_some() {
        return None;
    }
    Some(
        path.segments
            .iter()
            .map(|segment| segment.lexeme.as_str())
            .collect(),
    )
}

fn single_segment_path_name(term: &Term) -> Option<&str> {
    let Term::Path(path) = term else {
        return None;
    };
    if path.token_keyword_package.is_some() || path.segments.len() != 1 {
        return None;
    }
    Some(path.segments[0].lexeme.as_str())
}

fn lower_effectful_block(
    block: &neco_rs_parser::Block,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<bool> {
    let mut scoped_state = state.child_scope();
    let mut terminated = false;
    for statement in &block.statements {
        if terminated {
            return Err(statements_after_termination_error(&program.operations));
        }
        terminated = lower_statement(statement, &mut scoped_state, program)?;
    }
    if !terminated && let Some(tail) = block.tail.as_deref() {
        if matches!(ungroup(tail), Term::If(_)) {
            ensure_no_nested_io_effects(tail, &scoped_state)?;
            let start = program.operations.len();
            let value = lower_pure_value(tail, &scoped_state, program)?;
            validate_value_against_type(&value, &Term::Unit, program)?;
            terminated = if_values::operations_terminate(&program.operations[start..]);
        } else {
            terminated = lower_expression_statement(tail, &mut scoped_state, program)?;
        }
    }
    state.merge_allocations_from(&scoped_state);
    Ok(terminated)
}

fn lower_match_expression_statement(
    match_expr: &MatchExpression,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<bool> {
    let scrutinee = lower_pure_value(match_expr.scrutinee.as_ref(), state, program)?;
    if let Value::StoredAdt { ty, heap_slot } = &scrutinee {
        aggregate_storage::lower_match(match_expr, ty, *heap_slot, state, program)?;
        return Ok(false);
    }
    if let Value::Constructor(constructor) = &scrutinee
        && let Some(heap_slot) = constructor.heap_slot
    {
        return lower_dynamic_rc_match_expression_statement(
            match_expr,
            constructor,
            heap_slot,
            state,
            program,
        );
    }
    for arm in &match_expr.arms {
        if let Some(bindings) =
            pattern_match_bindings(&arm.pattern, &scrutinee, &state.constructors)?
        {
            let mut scoped_state = state.child_scope();
            scoped_state.environment.extend(bindings);
            let terminated =
                lower_expression_statement(arm.result.as_ref(), &mut scoped_state, program)?;
            state.merge_allocations_from(&scoped_state);
            return Ok(terminated);
        }
    }

    Err(Error::Unsupported(
        "`#match` did not match any constructor arm".to_string(),
    ))
}

fn lower_dynamic_rc_match_expression_statement(
    match_expr: &MatchExpression,
    constructor: &ConstructorValue,
    heap_slot: usize,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<bool> {
    let mut arms = Vec::new();
    let mut all_terminated = true;
    for arm in &match_expr.arms {
        let mut arm_program = program.clone();
        let arm_operation_start = arm_program.operations.len();
        let (tag, bindings) = dynamic_rc_constructor_pattern_bindings(
            &arm.pattern,
            constructor,
            heap_slot,
            state,
            &mut arm_program,
        )?;
        let mut scoped_state = state.child_scope();
        scoped_state.environment.extend(bindings);
        let terminated =
            lower_expression_statement(arm.result.as_ref(), &mut scoped_state, &mut arm_program)?;
        all_terminated &= terminated;
        let mut arm_operations = arm_program.operations.split_off(arm_operation_start);
        let internal_functions = take_internal_functions(&mut arm_operations);

        program.data = arm_program.data;
        program.compiled_ptx = arm_program.compiled_ptx;
        program.arrays = arm_program.arrays;
        program.heap_slots = program.heap_slots.max(arm_program.heap_slots);
        program.i32_slots = program.i32_slots.max(arm_program.i32_slots);
        program.i64_slots = program.i64_slots.max(arm_program.i64_slots);
        program.f32_slots = program.f32_slots.max(arm_program.f32_slots);
        program.u8_slots = program.u8_slots.max(arm_program.u8_slots);
        program.bool_slots = program.bool_slots.max(arm_program.bool_slots);
        program.requires_argv |= arm_program.requires_argv;
        program.operations.extend(internal_functions);
        state.merge_allocations_from(&scoped_state);
        arms.push((tag, arm_operations));
    }

    let Some((_, mut else_operations)) = arms.pop() else {
        return Err(Error::Unsupported(
            "`#match` must contain at least one constructor arm".to_string(),
        ));
    };
    while let Some((tag, then_operations)) = arms.pop() {
        else_operations = vec![Operation::If {
            condition: ConditionExpr::I32 {
                kind: crate::ir::ComparisonKind::Eq,
                lhs: I32Expr::HeapLoadI32 {
                    heap_slot,
                    byte_offset: 0,
                },
                rhs: I32Expr::Literal(tag),
            },
            then_operations,
            else_operations,
        }];
    }
    program.operations.extend(else_operations);
    Ok(all_terminated && state.loop_context.is_some())
}

fn take_internal_functions(operations: &mut Vec<Operation>) -> Vec<Operation> {
    let mut internal_functions = Vec::new();
    let mut retained = Vec::with_capacity(operations.len());
    for operation in operations.drain(..) {
        match operation {
            Operation::InternalFunction { .. } => internal_functions.push(operation),
            operation => retained.push(operation),
        }
    }
    *operations = retained;
    internal_functions
}
