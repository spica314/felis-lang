mod validation;

use std::collections::{HashMap, HashSet};

use neco_rs_parser::{
    ArrowParameter, BindingPattern, ElseBranch, Item, ParsedPackage, Statement, Term,
};

use crate::effect::Value;
use crate::ir::{ArrayElementType, CompiledPtxArtifact, LoweredProgram, intern_data};
use crate::{Error, Result};

use super::declarations::StructSignature;
use super::scalar::{ScalarBinaryOp, ScalarPrimitive, ScalarType, ScalarUnaryOp, scalar_primitive};
use super::symbol::SymbolTable;
use super::{LoweringState, normalize_numeric_literal_arguments};

pub(super) fn initialize_compile_ptx_bindings(
    package: &ParsedPackage,
    symbols: &SymbolTable<'_>,
    ptx_functions: &HashMap<String, PtxFunction>,
    state: &mut LoweringState,
    program: &mut LoweredProgram,
) -> Result<()> {
    for item in package
        .source_files
        .iter()
        .flat_map(|file| file.syntax.items.iter())
    {
        let Item::CompilePtx(compile_ptx) = item else {
            continue;
        };
        let function = symbols
            .find_function_in_package(&package.manifest.name, &compile_ptx.function_name)
            .ok_or_else(|| {
                Error::Unsupported(format!(
                    "`#compile_ptx` target `{}` was not found",
                    compile_ptx.function_name
                ))
            })?;
        let mut function = function.clone();
        if state.owned_values {
            let checked = &state.statement_functions[&function.name.name];
            function.body = checked.body.clone();
            let mut ty = &mut function.ty;
            for parameter in &checked.parameters {
                let Term::Arrow(arrow) = ty else {
                    unreachable!()
                };
                match &mut arrow.parameter {
                    ArrowParameter::Binder(b) => b.ty = Box::new(parameter.ty.clone()),
                    ArrowParameter::Domain(t) => *t = Box::new(parameter.ty.clone()),
                }
                ty = &mut arrow.result;
            }
            *ty = checked.result_ty.clone();
        }
        let ptx = compile_empty_ptx_function(&function, &state.structs, ptx_functions)?;
        let len = i32::try_from(ptx.len()).map_err(|_| {
            Error::Unsupported(format!(
                "compiled PTX for `{}` is too large",
                compile_ptx.function_name
            ))
        })?;
        let data_index = intern_data(program, ptx);
        program.compiled_ptx.push(CompiledPtxArtifact {
            data_index,
            function_name: function.name.name.clone(),
        });
        let value = if state.owned_values {
            super::loops::sync_slots(state, program);
            let slot = state.allocate_array(
                ArrayElementType::U8,
                crate::ir::ArrayKind::Dynamic,
                0,
                program,
            );
            program
                .operations
                .push(crate::ir::Operation::StaticBytesInit {
                    array_slot: slot,
                    data_index,
                    len: len - 1,
                });
            Value::StaticBytes { slot }
        } else {
            Value::StaticSlice { data_index, len }
        };
        let previous = state
            .environment
            .insert(compile_ptx.value_name.clone(), value);
        if previous.is_some() {
            return Err(Error::Unsupported(format!(
                "duplicate compiled PTX value `{}`",
                compile_ptx.value_name
            )));
        }
    }
    Ok(())
}

fn compile_empty_ptx_function(
    function: &neco_rs_parser::FunctionDeclaration,
    structs: &HashMap<String, StructSignature>,
    ptx_functions: &HashMap<String, PtxFunction>,
) -> Result<Vec<u8>> {
    if function
        .effect
        .as_ref()
        .is_none_or(|effect| effect.lexeme != "PTX")
    {
        return Err(Error::Unsupported(format!(
            "`#compile_ptx` target `{}` must use `#with PTX`",
            function.name.name
        )));
    }
    validate_empty_ptx_signature(function)?;

    let body = compile_ptx_body(function, structs, ptx_functions)?;
    let u64_regs = if body.next_u64_register == 1 {
        String::new()
    } else {
        format!("    .reg .u64 %rd<{}>;\n", body.next_u64_register)
    };
    let u32_regs = if body.next_u32_register == 1 {
        String::new()
    } else {
        format!("    .reg .u32 %r<{}>;\n", body.next_u32_register)
    };
    let f32_regs = if body.next_f32_register == 1 {
        String::new()
    } else {
        format!("    .reg .f32 %f<{}>;\n", body.next_f32_register)
    };
    let pred_regs = if body.next_pred_register == 1 {
        String::new()
    } else {
        format!("    .reg .pred %p<{}>;\n", body.next_pred_register)
    };
    let parameter_load = if body.loads_array_parameter {
        "    ld.param.u64 %rd1, [arg0];\n"
    } else {
        ""
    };
    let mut ptx = format!(
        ".version 7.0\n.target sm_52\n.address_size 64\n\n.visible .entry {}(\n    .param {} arg0\n)\n{{\n{}{}{}{}{}{}    ret;\n}}\n",
        function.name.name,
        ptx_parameter_type(function)?,
        u64_regs,
        u32_regs,
        f32_regs,
        pred_regs,
        parameter_load,
        body.instructions
    )
    .into_bytes();
    ptx.push(0);
    Ok(ptx)
}

struct CompiledPtxBody {
    instructions: String,
    next_u32_register: usize,
    next_u64_register: usize,
    next_f32_register: usize,
    next_pred_register: usize,
    loads_array_parameter: bool,
}

#[derive(Clone)]
pub(super) struct PtxFunction {
    parameters: Vec<PtxFunctionParameter>,
    result_ty: Term,
    body: neco_rs_parser::Block,
}

#[derive(Clone)]
struct PtxFunctionParameter {
    name: String,
    ty: Term,
}

pub(super) fn collect_ptx_functions(
    symbols: &SymbolTable<'_>,
) -> Result<HashMap<String, PtxFunction>> {
    let mut functions = HashMap::new();
    for function in symbols.function_declarations() {
        if function
            .effect
            .as_ref()
            .is_none_or(|effect| effect.lexeme != "PTX")
        {
            continue;
        }
        let name = function.name.name.clone();
        let value = ptx_function_from_decl(function)?;
        if functions.insert(name.clone(), value).is_some() {
            return Err(Error::Unsupported(format!(
                "duplicate function `{name}` is not supported"
            )));
        }
    }
    Ok(functions)
}

fn ptx_function_from_decl(function: &neco_rs_parser::FunctionDeclaration) -> Result<PtxFunction> {
    validation::validate_body(&function.body, &function.name.name)?;
    let mut parameter_names = HashSet::new();
    let mut parameters = Vec::new();
    let mut current = &function.ty;
    while let Term::Arrow(arrow) = current {
        let ArrowParameter::Binder(binder) = &arrow.parameter else {
            return Err(Error::Unsupported(format!(
                "PTX function `{}` must use named parameters",
                function.name.name
            )));
        };
        if !parameter_names.insert(binder.name.clone()) {
            return Err(Error::Unsupported(format!(
                "duplicate parameter `{}` in PTX function `{}`",
                binder.name, function.name.name
            )));
        }
        parameters.push(PtxFunctionParameter {
            name: binder.name.clone(),
            ty: binder.ty.as_ref().clone(),
        });
        current = arrow.result.as_ref();
    }
    if function.body.tail.is_none() {
        return Err(Error::Unsupported(format!(
            "PTX function `{}` body must end with a value expression",
            function.name.name
        )));
    }
    Ok(PtxFunction {
        parameters,
        result_ty: current.clone(),
        body: function.body.clone(),
    })
}

fn compile_ptx_body(
    function: &neco_rs_parser::FunctionDeclaration,
    structs: &HashMap<String, StructSignature>,
    ptx_functions: &HashMap<String, PtxFunction>,
) -> Result<CompiledPtxBody> {
    validation::validate_body(&function.body, &function.name.name)?;
    if function.body.statements.is_empty()
        && matches!(function.body.tail.as_deref(), Some(Term::Unit))
    {
        return Ok(CompiledPtxBody {
            instructions: String::new(),
            next_u32_register: 1,
            next_u64_register: 1,
            next_f32_register: 1,
            next_pred_register: 1,
            loads_array_parameter: false,
        });
    }
    let parameter = ptx_parameter_name(function)?;
    let element_type = ptx_array_parameter_element_type(function)?;
    let mut compiler = PtxBodyCompiler {
        function_name: &function.name.name,
        parameter,
        element_type,
        structs,
        ptx_functions,
        locals: HashMap::new(),
        array_aliases: HashMap::new(),
        loop_stack: Vec::new(),
        instructions: String::new(),
        next_u32_register: 1,
        next_u64_register: 2,
        next_f32_register: 1,
        next_pred_register: 1,
        next_label: 0,
        inline_stack: vec![function.name.name.clone()],
        terminated: false,
    };
    if let Term::Arrow(a) = &function.ty {
        if is_device_view(&a.result) {
            compiler
                .locals
                .insert(parameter.into(), PtxValue::DeviceView(element_type));
        }
    }
    for statement in &function.body.statements {
        compiler.compile_statement(statement)?;
    }
    if !compiler.terminated {
        let value = match function.body.tail.as_deref() {
            Some(tail) => compiler.compile_value(tail)?,
            None => PtxValue::Unit,
        };
        let Term::Arrow(a) = &function.ty else {
            unreachable!()
        };
        compiler.validate_value_against_type(&value, &a.result)?;
    }
    Ok(CompiledPtxBody {
        instructions: compiler.instructions,
        next_u32_register: compiler.next_u32_register,
        next_u64_register: compiler.next_u64_register,
        next_f32_register: compiler.next_f32_register,
        next_pred_register: compiler.next_pred_register,
        loads_array_parameter: true,
    })
}

#[derive(Clone)]
enum PtxValue {
    Scalar(PtxScalarValue),
    DeviceView(ArrayElementType),
    Bool(String),
    Struct(PtxStructValue),
    Unit,
    Tuple(Vec<PtxValue>),
}

#[derive(Clone)]
struct PtxScalarValue {
    ty: ArrayElementType,
    register: String,
}

#[derive(Clone)]
struct PtxStructValue {
    type_name: String,
    fields: Vec<PtxStructFieldValue>,
}

#[derive(Clone)]
struct PtxStructFieldValue {
    name: String,
    value: PtxValue,
}

struct PtxLoopContext {
    start_label: String,
    end_label: String,
    states: Vec<PtxValue>,
    result: Option<PtxValue>,
}

struct PtxBodyCompiler<'a> {
    function_name: &'a str,
    parameter: &'a str,
    element_type: ArrayElementType,
    structs: &'a HashMap<String, StructSignature>,
    ptx_functions: &'a HashMap<String, PtxFunction>,
    locals: HashMap<String, PtxValue>,
    array_aliases: HashMap<String, String>,
    loop_stack: Vec<PtxLoopContext>,
    instructions: String,
    next_u32_register: usize,
    next_u64_register: usize,
    next_f32_register: usize,
    next_pred_register: usize,
    next_label: usize,
    inline_stack: Vec<String>,
    terminated: bool,
}

impl PtxBodyCompiler<'_> {
    fn compile_statement(&mut self, statement: &Statement) -> Result<()> {
        if self.terminated {
            return Err(self.unsupported("statements after loop control are unreachable"));
        }
        match statement {
            Statement::Let(let_statement) => {
                if matches!(super::ungroup(&let_statement.value), Term::Application { callee, .. } if matches!(super::ungroup(callee), Term::Path(p) if p.segments.first().is_some_and(|s|s.lexeme == "IO"))) {
                    return Err(self.unsupported("PTX bodies cannot perform host IO"));
                }
                let value = self.compile_value(&let_statement.value)?;
                if !let_statement.inferred { self.validate_value_against_type(&value, &let_statement.ty)?; }
                self.bind_pattern(&let_statement.binder, value, &mut std::collections::HashSet::new())?;
                Ok(())
            }
            Statement::If(if_stmt) => self.compile_if_statement(if_stmt),
            Statement::Loop(loop_stmt) => self.compile_loop_statement(loop_stmt),
            Statement::Break(value) => self.compile_break(value.as_deref()),
            Statement::Continue(arguments) => self.compile_continue(arguments),
            Statement::Expression(term) => {
                if self.compile_ptx_unit_call(term)? {
                    return Ok(());
                }
                Err(self.unsupported(
                    "PTX expression statements require a unit-returning PTX function call; bind the view returned by `device_set`",
                ))
            }
            _ => Err(self.unsupported(
                "PTX bodies currently support only `#let`, `#if`, `#loop`, loop control, device writes, and unit-returning PTX calls",
            )),
        }
    }

    fn bind_pattern(
        &mut self,
        pattern: &BindingPattern,
        value: PtxValue,
        names: &mut std::collections::HashSet<String>,
    ) -> Result<()> {
        match (pattern, value) {
            (BindingPattern::Name(name), value) => {
                if !names.insert(name.clone()) {
                    return Err(self.unsupported("duplicate binding name"));
                }
                self.locals.insert(name.clone(), value);
            }
            (BindingPattern::Wildcard, _) => {}
            (BindingPattern::Tuple(patterns), PtxValue::Tuple(values))
                if patterns.len() == values.len() =>
            {
                for (pattern, value) in patterns.iter().zip(values) {
                    self.bind_pattern(pattern, value, names)?;
                }
            }
            _ => return Err(self.unsupported("tuple binding pattern does not match value shape")),
        }
        Ok(())
    }

    fn compile_if_statement(&mut self, if_stmt: &neco_rs_parser::IfStatement) -> Result<()> {
        let predicate = self.compile_condition(if_stmt.condition.as_ref())?;
        let else_label = self.allocate_label("else");
        let end_label = self.allocate_label("endif");
        self.instructions
            .push_str(&format!("    @!{} bra {};\n", predicate, else_label));

        self.compile_statement_block(&if_stmt.then_block)?;
        let then_terminated = self.terminated;
        self.instructions
            .push_str(&format!("    bra {};\n", end_label));
        self.instructions.push_str(&format!("{}:\n", else_label));
        self.terminated = false;
        if let Some(else_branch) = &if_stmt.else_branch {
            match else_branch {
                ElseBranch::Block(block) => self.compile_statement_block(block)?,
                ElseBranch::If(else_if) => self.compile_if_statement(else_if)?,
            }
        }
        self.terminated &= then_terminated;
        self.instructions.push_str(&format!("{}:\n", end_label));
        Ok(())
    }

    fn fresh_loop_value(&mut self, value: &PtxValue) -> Result<PtxValue> {
        Ok(match value {
            PtxValue::Scalar(value) => PtxValue::Scalar(PtxScalarValue {
                ty: value.ty,
                register: self.allocate_register(value.ty),
            }),
            PtxValue::Bool(_) => PtxValue::Bool(self.allocate_predicate_register()),
            PtxValue::Unit => PtxValue::Unit,
            PtxValue::DeviceView(e) => PtxValue::DeviceView(*e),
            PtxValue::Tuple(values) => PtxValue::Tuple(
                values
                    .iter()
                    .map(|value| self.fresh_loop_value(value))
                    .collect::<Result<_>>()?,
            ),
            PtxValue::Struct(value) => {
                super::loops::validate_struct_layout(&value.type_name, self.structs)?;
                let mut fields = Vec::new();
                for field in &value.fields {
                    fields.push(PtxStructFieldValue {
                        name: field.name.clone(),
                        value: self.fresh_loop_value(&field.value)?,
                    });
                }
                PtxValue::Struct(PtxStructValue {
                    type_name: value.type_name.clone(),
                    fields,
                })
            }
        })
    }

    fn compile_break(&mut self, term: Option<&Term>) -> Result<()> {
        if self.loop_stack.is_empty() {
            return Err(self.unsupported("PTX `#break` is only supported inside `#loop`"));
        }
        let value = match term {
            Some(term) => self.compile_value(term)?,
            None => PtxValue::Unit,
        };
        if self.terminated {
            return Ok(());
        }
        let result = if let Some(result) = self.loop_stack.last().unwrap().result.clone() {
            if !same_ptx_value_type(&result, &value) {
                return Err(self.unsupported("PTX loop breaks must have the same result type"));
            }
            result
        } else {
            let result = self.fresh_loop_value(&value)?;
            self.loop_stack.last_mut().unwrap().result = Some(result.clone());
            result
        };
        self.copy_value(&result, &value);
        let label = &self.loop_stack.last().unwrap().end_label;
        self.instructions.push_str(&format!("    bra {label};\n"));
        self.terminated = true;
        Ok(())
    }

    fn compile_continue(&mut self, arguments: &[Term]) -> Result<()> {
        let Some(context) = self.loop_stack.last() else {
            return Err(self.unsupported("PTX `#continue` is only supported inside `#loop`"));
        };
        let states = context.states.clone();
        let label = context.start_label.clone();
        let arguments = normalize_numeric_literal_arguments(arguments);
        if states.len() != arguments.len() {
            return Err(self.unsupported("PTX continue argument count must match loop states"));
        }
        let mut next = Vec::new();
        for (state, argument) in states.iter().zip(&arguments) {
            let value = self.compile_value(argument)?;
            if self.terminated {
                return Ok(());
            }
            if !same_ptx_value_type(state, &value) {
                return Err(self.unsupported("PTX continue argument type must match loop state"));
            }
            // Snapshot immediately: subsequent arguments can have effects, and
            // direct state names must survive parallel swaps.
            let temporary = self.fresh_loop_value(&value)?;
            self.copy_value(&temporary, &value);
            next.push(temporary);
        }
        for (state, value) in states.iter().zip(&next) {
            self.copy_value(state, value);
        }
        self.instructions.push_str(&format!("    bra {label};\n"));
        self.terminated = true;
        Ok(())
    }

    fn compile_loop_statement(&mut self, loop_stmt: &neco_rs_parser::LoopStatement) -> Result<()> {
        self.compile_loop_value(loop_stmt).map(|_| ())
    }

    fn compile_loop_value(
        &mut self,
        loop_stmt: &neco_rs_parser::LoopStatement,
    ) -> Result<PtxValue> {
        let mut names = HashSet::new();
        let mut states = Vec::new();
        for parameter in &loop_stmt.parameters {
            if !names.insert(parameter.binder.name.clone()) {
                return Err(self.unsupported("duplicate PTX loop state name"));
            }
            validate_view_state_layout(&parameter.binder.ty, self.structs)?;
            let value = self.compile_value(&parameter.initial)?;
            if self.terminated {
                return Ok(PtxValue::Unit);
            }
            self.validate_value_against_type(&value, &parameter.binder.ty)?;
            let state = self.fresh_loop_value(&value)?;
            self.copy_value(&state, &value);
            states.push(state);
        }
        let saved_locals = self.locals.clone();
        for (parameter, state) in loop_stmt.parameters.iter().zip(&states) {
            self.locals
                .insert(parameter.binder.name.clone(), state.clone());
        }
        let start_label = self.allocate_label("loop");
        let end_label = self.allocate_label("endloop");
        self.instructions.push_str(&format!("{start_label}:\n"));
        self.loop_stack.push(PtxLoopContext {
            start_label: start_label.clone(),
            end_label: end_label.clone(),
            states,
            result: None,
        });
        let body = self.compile_statement_block(&loop_stmt.body);
        let context = self.loop_stack.pop().unwrap();
        self.locals = saved_locals;
        body?;
        if !self.terminated {
            if !loop_stmt.parameters.is_empty() {
                return Err(
                    self.unsupported("PTX stateful loop body must end with explicit loop control")
                );
            }
            self.instructions
                .push_str(&format!("    bra {start_label};\n"));
        }
        self.terminated = false;
        self.instructions.push_str(&format!("{end_label}:\n"));
        Ok(context.result.unwrap_or(PtxValue::Unit))
    }

    fn compile_scoped_statements(&mut self, statements: &[Statement]) -> Result<()> {
        let saved_locals = self.locals.clone();
        for statement in statements {
            self.compile_statement(statement)?;
        }
        self.locals = saved_locals;
        Ok(())
    }

    fn compile_statement_block(&mut self, block: &neco_rs_parser::Block) -> Result<()> {
        if block
            .tail
            .as_deref()
            .is_some_and(|tail| !matches!(tail, Term::Unit))
        {
            return Err(self.unsupported("PTX statement blocks do not support tail expressions"));
        }
        self.compile_scoped_statements(&block.statements)
    }

    fn compile_value_block(&mut self, block: &neco_rs_parser::Block) -> Result<PtxValue> {
        let saved_locals = self.locals.clone();
        let result = (|| {
            for statement in &block.statements {
                self.compile_statement(statement)?;
            }
            if self.terminated {
                if block.tail.is_some() {
                    return Err(
                        self.unsupported("tail expressions after loop control are unreachable")
                    );
                }
                Ok(PtxValue::Unit)
            } else if let Some(tail) = &block.tail {
                self.compile_value(tail)
            } else {
                Ok(PtxValue::Unit)
            }
        })();
        self.locals = saved_locals;
        result
    }

    fn compile_if_value(&mut self, expr: &neco_rs_parser::IfStatement) -> Result<PtxValue> {
        let Some(otherwise) = &expr.else_branch else {
            return Err(self.unsupported("PTX if expressions require else"));
        };
        let predicate = self.compile_condition(&expr.condition)?;
        let else_label = self.allocate_label("else");
        let end_label = self.allocate_label("endif");
        // Compile both child scopes, keeping their instructions on their own edges.
        let prefix = std::mem::take(&mut self.instructions);
        let then_value = self.compile_value_block(&expr.then_block)?;
        let then_terminated = self.terminated;
        let then_code = std::mem::take(&mut self.instructions);
        self.terminated = false;
        let else_value = match otherwise {
            ElseBranch::Block(block) => self.compile_value_block(block)?,
            ElseBranch::If(nested) => self.compile_if_value(nested)?,
        };
        let else_terminated = self.terminated;
        let else_code = std::mem::take(&mut self.instructions);
        let mut result = PtxValue::Unit;
        if !then_terminated && !else_terminated && !same_ptx_value_type(&then_value, &else_value) {
            return Err(self.unsupported("PTX if branches must have the same result type"));
        }
        if !then_terminated || !else_terminated {
            result = self.fresh_loop_value(if then_terminated {
                &else_value
            } else {
                &then_value
            })?;
        }

        self.instructions = prefix;
        self.instructions
            .push_str(&format!("    @!{predicate} bra {else_label};\n{then_code}"));
        if !then_terminated {
            self.copy_value(&result, &then_value);
            self.instructions
                .push_str(&format!("    bra {end_label};\n"));
        }
        self.instructions
            .push_str(&format!("{else_label}:\n{else_code}"));
        if !else_terminated {
            self.copy_value(&result, &else_value);
        }
        self.instructions.push_str(&format!("{end_label}:\n"));
        self.terminated = then_terminated && else_terminated;
        Ok(result)
    }

    fn copy_value(&mut self, target: &PtxValue, source: &PtxValue) {
        match (target, source) {
            (PtxValue::Scalar(target), PtxValue::Scalar(source)) => {
                self.instructions.push_str(&format!(
                    "    mov.{} {}, {};\n",
                    ptx_register_type(target.ty),
                    target.register,
                    source.register
                ));
            }
            (PtxValue::Bool(target), PtxValue::Bool(source)) => {
                self.instructions
                    .push_str(&format!("    mov.pred {target}, {source};\n"));
            }
            (PtxValue::Struct(target), PtxValue::Struct(source)) => {
                for (target, source) in target.fields.iter().zip(&source.fields) {
                    self.copy_value(&target.value, &source.value);
                }
            }
            (PtxValue::Tuple(target), PtxValue::Tuple(source)) => {
                for (target, source) in target.iter().zip(source) {
                    self.copy_value(target, source);
                }
            }
            (PtxValue::Unit, PtxValue::Unit)
            | (PtxValue::DeviceView(_), PtxValue::DeviceView(_)) => {}
            _ => unreachable!("validated PTX branch result"),
        }
    }

    fn compile_condition(&mut self, term: &Term) -> Result<String> {
        match self.compile_value(term)? {
            PtxValue::Bool(predicate) => Ok(predicate),
            _ => Err(self.unsupported("PTX `#if` condition must be bool")),
        }
    }

    fn compile_comparison(&mut self, term: &Term) -> Result<Option<String>> {
        let Some((callee, arguments)) = flatten_application(term) else {
            return Ok(None);
        };
        let Some(primitive) = simple_path_name(callee) else {
            return Ok(None);
        };
        let Some((ty, comparison)) = ptx_comparison_primitive(primitive) else {
            return Ok(None);
        };
        let normalized = normalize_numeric_literal_arguments(&arguments);
        let [lhs, rhs] = normalized.as_slice() else {
            return Err(self.unsupported("PTX comparison must receive exactly two arguments"));
        };
        let lhs = self.compile_scalar_value(lhs)?;
        let rhs = self.compile_scalar_value(rhs)?;
        if lhs.ty != ty || rhs.ty != ty {
            return Err(self.unsupported("PTX comparison arguments must match its type"));
        }
        let predicate = self.allocate_predicate_register();
        self.instructions.push_str(&format!(
            "    setp.{}.{} {}, {}, {};\n",
            comparison,
            ptx_comparison_type(ty),
            predicate,
            lhs.register,
            rhs.register
        ));
        Ok(Some(predicate))
    }

    fn compile_value(&mut self, term: &Term) -> Result<PtxValue> {
        if let Term::Application { callee, arguments } = term {
            if matches!(simple_path_name(callee), Some("device_get" | "device_set"))
                && !self
                    .ptx_functions
                    .contains_key(simple_path_name(callee).unwrap())
            {
                let args = normalize_numeric_literal_arguments(arguments);
                let get = simple_path_name(callee) == Some("device_get");
                if args.len() != if get { 2 } else { 3 } {
                    return Err(self.unsupported("device access arity"));
                }
                let view = self.compile_value(&args[0])?;
                let PtxValue::DeviceView(e) = view else {
                    return Err(self.unsupported("device access requires DeviceView"));
                };
                self.ensure_element_type(e)?;
                let address = self.compile_array_address(&args[1])?;
                if get {
                    let register = self.allocate_register(e);
                    self.instructions.push_str(&format!(
                        "    ld.global.{} {}, [{}];\n",
                        ptx_memory_type(e),
                        register,
                        address
                    ));
                    return Ok(PtxValue::Tuple(vec![
                        view,
                        PtxValue::Scalar(PtxScalarValue { ty: e, register }),
                    ]));
                }
                let value = self.compile_scalar_value(&args[2])?;
                self.ensure_element_type(value.ty)?;
                self.instructions.push_str(&format!(
                    "    st.global.{} [{}], {};\n",
                    ptx_memory_type(e),
                    address,
                    value.register
                ));
                return Ok(view);
            }
        }

        if let Term::Tuple(elements) = term {
            let mut values = Vec::new();
            for element in elements {
                let value = self.compile_value(element)?;
                let stored = self.fresh_loop_value(&value)?;
                self.copy_value(&stored, &value);
                values.push(stored);
            }
            return Ok(PtxValue::Tuple(values));
        }
        if let Term::If(if_expr) = term {
            return self.compile_if_value(if_expr);
        }
        if let Term::Block(block) = term {
            return self.compile_value_block(block);
        }
        if matches!(term, Term::Unit) {
            return Ok(PtxValue::Unit);
        }
        if matches!(simple_path_name(term), Some("true" | "false")) {
            let predicate = self.allocate_predicate_register();
            let value = if simple_path_name(term) == Some("true") {
                1
            } else {
                0
            };
            self.instructions
                .push_str(&format!("    setp.ne.u32 {predicate}, {value}, 0;\n"));
            return Ok(PtxValue::Bool(predicate));
        }
        if let Some(predicate) = self.compile_comparison(term)? {
            return Ok(PtxValue::Bool(predicate));
        }
        if let Term::Loop(loop_expr) = term {
            return self.compile_loop_value(loop_expr);
        }
        if let Term::Group(inner) = term {
            return self.compile_value(inner);
        }

        if let Some(value) = self.compile_literal(term)? {
            return Ok(PtxValue::Scalar(value));
        }

        if let Some(value) = self.compile_primitive_call(term)? {
            return Ok(PtxValue::Scalar(value));
        }

        if let Some(value) = self.compile_ptx_value_call(term)? {
            return Ok(value);
        }

        if let Some(value) = self.compile_struct_literal(term)? {
            return Ok(PtxValue::Struct(value));
        }

        if let Some(value) = self.compile_field_access(term)? {
            return Ok(value);
        }

        if let Some(value) = self.compile_special_register(term) {
            return Ok(PtxValue::Scalar(value));
        }

        let Some(name) = simple_path_name(term) else {
            return Err(self.unsupported(
                "PTX value must be a literal, local, primitive call, special register, or DeviceView operation",
            ));
        };
        self.locals
            .get(name)
            .cloned()
            .ok_or_else(|| self.unsupported("PTX value must refer to a previously bound local"))
    }

    fn compile_scalar_value(&mut self, term: &Term) -> Result<PtxScalarValue> {
        match self.compile_value(term)? {
            PtxValue::Scalar(value) => Ok(value),
            PtxValue::Struct(_) | PtxValue::Tuple(_) => {
                Err(self.unsupported("PTX expression requires a scalar value"))
            }
            PtxValue::Bool(_) => {
                Err(self.unsupported("PTX expression requires a numeric scalar value"))
            }
            PtxValue::Unit | PtxValue::DeviceView(_) => {
                Err(self.unsupported("PTX expression requires a scalar value"))
            }
        }
    }

    fn compile_array_address(&mut self, index: &Term) -> Result<String> {
        if let Some(index) = parse_ptx_i32_literal(index)? {
            return Ok(format!(
                "%rd1+{}",
                index * ptx_element_size(self.element_type)
            ));
        }
        let index = self.compile_scalar_value(index)?;
        if index.ty != ArrayElementType::I32 {
            return Err(self.unsupported("PTX array index must be an i32 value"));
        }
        let offset = self.allocate_u64_register();
        let address = self.allocate_u64_register();
        self.instructions.push_str(&format!(
            "    mul.wide.s32 {}, {}, {};\n",
            offset,
            index.register,
            ptx_element_size(self.element_type)
        ));
        self.instructions
            .push_str(&format!("    add.s64 {}, %rd1, {};\n", address, offset));
        Ok(address)
    }

    fn compile_literal(&mut self, term: &Term) -> Result<Option<PtxScalarValue>> {
        if let Term::Application { callee, arguments } = term {
            if matches!(arguments.as_slice(), [suffix] if simple_path_name(suffix) == Some("u8")) {
                if let Term::IntegerLiteral(literal) = callee.as_ref() {
                    let value = literal
                        .parse::<u8>()
                        .map_err(|_| self.unsupported("PTX u8 literal is out of range"))?;
                    let register = self.allocate_u32_register();
                    self.instructions
                        .push_str(&format!("    mov.u32 {register}, {value};\n"));
                    return Ok(Some(PtxScalarValue {
                        ty: ArrayElementType::U8,
                        register,
                    }));
                }
            }
        }
        if let Some(value) = parse_ptx_i32_literal(term)? {
            let register = self.allocate_u32_register();
            self.instructions
                .push_str(&format!("    mov.u32 {}, {};\n", register, value));
            return Ok(Some(PtxScalarValue {
                ty: ArrayElementType::I32,
                register,
            }));
        }
        if let Some(value) = parse_ptx_i64_literal(term)? {
            let register = self.allocate_u64_register();
            self.instructions
                .push_str(&format!("    mov.u64 {}, {};\n", register, value));
            return Ok(Some(PtxScalarValue {
                ty: ArrayElementType::I64,
                register,
            }));
        }
        if let Some(bits) = parse_ptx_f32_literal_bits(term)? {
            let register = self.allocate_f32_register();
            self.instructions
                .push_str(&format!("    mov.b32 {}, 0f{bits:08x};\n", register));
            return Ok(Some(PtxScalarValue {
                ty: ArrayElementType::F32,
                register,
            }));
        }
        Ok(None)
    }

    fn compile_primitive_call(&mut self, term: &Term) -> Result<Option<PtxScalarValue>> {
        let Some((callee, arguments)) = flatten_application(term) else {
            return Ok(None);
        };
        let Some(primitive) = simple_path_name(callee) else {
            return Ok(None);
        };
        if let Some(value) = self.compile_ptx_conversion_call(primitive, &arguments)? {
            return Ok(Some(value));
        }
        if let Some(value) = self.compile_ptx_unary_call(primitive, &arguments)? {
            return Ok(Some(value));
        }
        let Some((ty, instruction)) = ptx_binary_primitive(primitive) else {
            return Ok(None);
        };
        let normalized = normalize_numeric_literal_arguments(&arguments);
        let [lhs, rhs] = normalized.as_slice() else {
            return Err(
                self.unsupported("PTX arithmetic primitive must receive exactly two arguments")
            );
        };
        let lhs = self.compile_scalar_value(lhs)?;
        let rhs = self.compile_scalar_value(rhs)?;
        if lhs.ty != ty || rhs.ty != ty {
            return Err(self.unsupported("PTX arithmetic primitive arguments must match its type"));
        }
        let register = self.allocate_register(ty);
        self.instructions.push_str(&format!(
            "    {instruction} {}, {}, {};\n",
            register, lhs.register, rhs.register
        ));
        Ok(Some(PtxScalarValue { ty, register }))
    }

    fn compile_ptx_conversion_call(
        &mut self,
        primitive: &str,
        arguments: &[Term],
    ) -> Result<Option<PtxScalarValue>> {
        let Some((source_ty, dest_ty, instruction)) = ptx_conversion_primitive(primitive) else {
            return Ok(None);
        };
        let normalized = normalize_numeric_literal_arguments(arguments);
        let [value] = normalized.as_slice() else {
            return Err(
                self.unsupported("PTX conversion primitive must receive exactly one argument")
            );
        };
        let value = self.compile_scalar_value(value)?;
        if value.ty != source_ty {
            return Err(self.unsupported("PTX conversion primitive argument has the wrong type"));
        }
        let register = self.allocate_register(dest_ty);
        self.instructions.push_str(&format!(
            "    {instruction} {}, {};\n",
            register, value.register
        ));
        Ok(Some(PtxScalarValue {
            ty: dest_ty,
            register,
        }))
    }

    fn compile_ptx_unary_call(
        &mut self,
        primitive: &str,
        arguments: &[Term],
    ) -> Result<Option<PtxScalarValue>> {
        let Some((ty, instruction)) = ptx_unary_primitive(primitive) else {
            return Ok(None);
        };
        let normalized = normalize_numeric_literal_arguments(arguments);
        let [value] = normalized.as_slice() else {
            return Err(self.unsupported("PTX unary primitive must receive exactly one argument"));
        };
        let value = self.compile_scalar_value(value)?;
        if value.ty != ty {
            return Err(self.unsupported("PTX unary primitive argument has the wrong type"));
        }
        let register = self.allocate_register(ty);
        self.instructions.push_str(&format!(
            "    {instruction} {}, {};\n",
            register, value.register
        ));
        Ok(Some(PtxScalarValue { ty, register }))
    }

    fn compile_ptx_value_call(&mut self, term: &Term) -> Result<Option<PtxValue>> {
        let Some((function_name, function, arguments)) = self.ptx_call_parts(term)? else {
            return Ok(None);
        };
        let result = self.inline_ptx_call(function_name, function.clone(), &arguments)?;
        self.validate_value_against_type(&result, &function.result_ty)?;
        Ok(Some(result))
    }

    fn compile_ptx_unit_call(&mut self, term: &Term) -> Result<bool> {
        let Some((function_name, function, arguments)) = self.ptx_call_parts(term)? else {
            return Ok(false);
        };
        if !matches!(function.result_ty, Term::Unit) {
            return Err(self.unsupported("PTX expression statement call must return `()`"));
        }
        let result = self.inline_ptx_call(function_name, function, &arguments)?;
        if !matches!(result, PtxValue::Unit) {
            return Err(self.unsupported("PTX expression statement call must return `()`"));
        }
        Ok(true)
    }

    fn ptx_call_parts(&self, term: &Term) -> Result<Option<(String, PtxFunction, Vec<Term>)>> {
        let Some((callee, arguments)) = flatten_application(term) else {
            return Ok(None);
        };
        let Some(function_name) = simple_path_name(callee) else {
            return Ok(None);
        };
        let Some(function) = self.ptx_functions.get(function_name) else {
            return Ok(None);
        };
        Ok(Some((
            function_name.to_string(),
            function.clone(),
            normalize_numeric_literal_arguments(&arguments),
        )))
    }

    fn inline_ptx_call(
        &mut self,
        function_name: String,
        function: PtxFunction,
        arguments: &[Term],
    ) -> Result<PtxValue> {
        if self.inline_stack.iter().any(|name| name == &function_name) {
            return Err(self.unsupported("recursive PTX function calls are not supported"));
        }
        if arguments.len() != function.parameters.len() {
            return Err(self.unsupported("PTX function call argument count does not match"));
        }

        let mut bound_scalars = Vec::new();
        let mut bound_arrays = Vec::new();
        for (parameter, argument) in function.parameters.iter().zip(arguments.iter()) {
            if is_device_view(&parameter.ty) {
                let value = self.compile_value(argument)?;
                self.validate_value_against_type(&value, &parameter.ty)?;
                bound_scalars.push((parameter.name.clone(), value));
            } else if let Some(element_type) = ptx_array_element_type(&parameter.ty)? {
                if element_type != self.element_type {
                    return Err(self.unsupported(
                        "PTX function DeviceView parameter element type must match the kernel parameter",
                    ));
                }
                let Some(argument_name) = simple_path_name(argument) else {
                    return Err(self.unsupported(
                        "PTX function DeviceView argument must be a simple view parameter",
                    ));
                };
                self.ensure_parameter_array(argument_name)?;
                bound_arrays.push((
                    parameter.name.clone(),
                    self.canonical_array_name(argument_name),
                ));
            } else {
                let value = self.compile_value(argument)?;
                self.validate_value_against_type(&value, &parameter.ty)?;
                bound_scalars.push((parameter.name.clone(), value));
            }
        }

        let saved_locals = self.locals.clone();
        let saved_array_aliases = self.array_aliases.clone();
        let saved_loop_stack = std::mem::take(&mut self.loop_stack);
        let saved_terminated = self.terminated;
        self.terminated = false;
        self.locals.clear();
        self.array_aliases.clear();
        self.inline_stack.push(function_name);
        for (name, value) in bound_scalars {
            self.locals.insert(name, value);
        }
        for (name, canonical) in bound_arrays {
            self.array_aliases.insert(name, canonical);
        }

        let result = (|| {
            for statement in &function.body.statements {
                self.compile_statement(statement)?;
            }
            let Some(tail) = function.body.tail.as_deref() else {
                return Err(self.unsupported("PTX function body must end with a value expression"));
            };
            self.compile_value(tail)
        })();

        self.inline_stack.pop();
        self.locals = saved_locals;
        self.array_aliases = saved_array_aliases;
        self.loop_stack = saved_loop_stack;
        self.terminated = saved_terminated;
        result
    }

    fn compile_struct_literal(&mut self, term: &Term) -> Result<Option<PtxStructValue>> {
        let Term::StructLiteral { path, fields } = term else {
            return Ok(None);
        };
        if path.token_keyword_package.is_some() || path.segments.len() != 1 {
            return Err(
                self.unsupported("PTX struct literal currently requires a simple type name")
            );
        }
        let type_name = &path.segments[0].lexeme;
        let Some(signature) = self.structs.get(type_name) else {
            return Err(self.unsupported("PTX struct literal refers to an unknown struct"));
        };
        if signature.is_rc {
            return Err(self.unsupported("PTX does not support `struct(rc)` values"));
        }

        let mut literal_fields = HashMap::new();
        for field in fields {
            if literal_fields
                .insert(field.name.as_str(), field.value.clone())
                .is_some()
            {
                return Err(self.unsupported("PTX struct literal contains a duplicate field"));
            }
        }

        let mut compiled_fields = Vec::with_capacity(signature.fields.len());
        for field in &signature.fields {
            let Some(value_term) = literal_fields.remove(field.name.as_str()) else {
                return Err(self.unsupported("PTX struct literal is missing a field"));
            };
            let value = self.compile_value(&value_term)?;
            self.validate_struct_field_value(&value, &field.ty)?;
            compiled_fields.push(PtxStructFieldValue {
                name: field.name.clone(),
                value,
            });
        }
        if !literal_fields.is_empty() {
            return Err(self.unsupported("PTX struct literal contains an unknown field"));
        }

        Ok(Some(PtxStructValue {
            type_name: type_name.clone(),
            fields: compiled_fields,
        }))
    }

    fn compile_field_access(&mut self, term: &Term) -> Result<Option<PtxValue>> {
        let Term::FieldAccess { receiver, field } = term else {
            return Ok(None);
        };
        let receiver = self.compile_value(receiver)?;
        let PtxValue::Struct(struct_value) = receiver else {
            return Err(self.unsupported("PTX field access requires a struct value"));
        };
        let Some(field_value) = struct_value
            .fields
            .iter()
            .find(|field_value| field_value.name == *field)
        else {
            return Err(self.unsupported("PTX field access refers to an unknown field"));
        };
        Ok(Some(field_value.value.clone()))
    }

    fn compile_special_register(&mut self, term: &Term) -> Option<PtxScalarValue> {
        let name = simple_path_name(term)?;
        if self.locals.contains_key(name) {
            return None;
        }
        let register_name = ptx_special_register(name)?;
        let register = self.allocate_u32_register();
        self.instructions
            .push_str(&format!("    mov.u32 {}, {};\n", register, register_name));
        Some(PtxScalarValue {
            ty: ArrayElementType::I32,
            register,
        })
    }

    fn validate_struct_field_value(&self, value: &PtxValue, ty: &Term) -> Result<()> {
        self.validate_value_against_type(value, ty)
    }

    fn validate_value_against_type(&self, value: &PtxValue, ty: &Term) -> Result<()> {
        let ty = super::ungroup(ty);
        if let PtxValue::DeviceView(e) = value {
            if is_device_view(ty) && ptx_array_element_type(ty)? == Some(*e) {
                return Ok(());
            }
        }
        if let (PtxValue::Tuple(values), Term::Tuple(types)) = (value, ty) {
            if values.len() == types.len() {
                for (value, ty) in values.iter().zip(types) {
                    self.validate_value_against_type(value, ty)?;
                }
                return Ok(());
            }
        }
        if matches!((value, ty), (PtxValue::Unit, Term::Unit))
            || matches!(value, PtxValue::Bool(_)) && simple_type_name(ty) == Some("bool")
        {
            return Ok(());
        }
        match (value, ptx_scalar_type(ty)) {
            (PtxValue::Scalar(value), Some(expected)) if value.ty == expected => return Ok(()),
            (PtxValue::Scalar(_), Some(_)) => {
                return Err(self.unsupported("PTX value does not match its type"));
            }
            _ => {}
        }

        if let (PtxValue::Struct(value), Some(expected)) = (value, simple_type_name(ty)) {
            let Some(signature) = self.structs.get(expected) else {
                return Err(self.unsupported("PTX struct field has an unknown struct type"));
            };
            if signature.is_rc {
                return Err(self.unsupported("PTX does not support `struct(rc)` values"));
            }
            if value.type_name == expected {
                return Ok(());
            }
            return Err(self.unsupported("PTX value does not match its type"));
        }

        Err(self.unsupported("PTX value does not match its type (supported values: unit, bool, numeric scalars, and structs)"))
    }

    fn allocate_u32_register(&mut self) -> String {
        let register = format!("%r{}", self.next_u32_register);
        self.next_u32_register += 1;
        register
    }

    fn allocate_u64_register(&mut self) -> String {
        let register = format!("%rd{}", self.next_u64_register);
        self.next_u64_register += 1;
        register
    }

    fn allocate_f32_register(&mut self) -> String {
        let register = format!("%f{}", self.next_f32_register);
        self.next_f32_register += 1;
        register
    }

    fn allocate_predicate_register(&mut self) -> String {
        let register = format!("%p{}", self.next_pred_register);
        self.next_pred_register += 1;
        register
    }

    fn allocate_label(&mut self, prefix: &str) -> String {
        let label = format!("${}_{}_{}", self.function_name, prefix, self.next_label);
        self.next_label += 1;
        label
    }

    fn allocate_register(&mut self, ty: ArrayElementType) -> String {
        match ty {
            ArrayElementType::I32 | ArrayElementType::U8 => self.allocate_u32_register(),
            ArrayElementType::I64 => self.allocate_u64_register(),
            ArrayElementType::F32 => self.allocate_f32_register(),
        }
    }

    fn ensure_parameter_array(&self, array_name: &str) -> Result<()> {
        if self.canonical_array_name(array_name) == self.parameter {
            Ok(())
        } else {
            Err(self.unsupported("PTX array access currently supports only the kernel parameter"))
        }
    }

    fn canonical_array_name(&self, array_name: &str) -> String {
        self.array_aliases
            .get(array_name)
            .cloned()
            .unwrap_or_else(|| array_name.to_string())
    }

    fn ensure_element_type(&self, ty: ArrayElementType) -> Result<()> {
        if self.element_type == ty {
            Ok(())
        } else {
            Err(self.unsupported("device_set value type must match the DeviceView element type"))
        }
    }

    fn unsupported(&self, message: &str) -> Error {
        Error::Unsupported(format!(
            "`#compile_ptx` for `{}`: {message}",
            self.function_name
        ))
    }
}

fn same_ptx_value_type(lhs: &PtxValue, rhs: &PtxValue) -> bool {
    match (lhs, rhs) {
        (PtxValue::DeviceView(a), PtxValue::DeviceView(b)) => a == b,
        (PtxValue::Scalar(lhs), PtxValue::Scalar(rhs)) => lhs.ty == rhs.ty,
        (PtxValue::Tuple(lhs), PtxValue::Tuple(rhs)) => {
            lhs.len() == rhs.len() && lhs.iter().zip(rhs).all(|(a, b)| same_ptx_value_type(a, b))
        }
        (PtxValue::Struct(lhs), PtxValue::Struct(rhs)) => {
            lhs.type_name == rhs.type_name
                && lhs.fields.len() == rhs.fields.len()
                && lhs
                    .fields
                    .iter()
                    .zip(&rhs.fields)
                    .all(|(a, b)| a.name == b.name && same_ptx_value_type(&a.value, &b.value))
        }
        (PtxValue::Bool(_), PtxValue::Bool(_)) | (PtxValue::Unit, PtxValue::Unit) => true,
        _ => false,
    }
}

fn validate_empty_ptx_signature(function: &neco_rs_parser::FunctionDeclaration) -> Result<()> {
    let current = &function.ty;
    let Term::Arrow(arrow) = current else {
        return Err(Error::Unsupported(format!(
            "`#compile_ptx` currently supports only one-argument PTX functions for `{}`",
            function.name.name
        )));
    };
    validate_ptx_parameter_type(&arrow.parameter, &function.name.name)?;
    let current = arrow.result.as_ref();
    if matches!(current, Term::Arrow(_)) {
        return Err(Error::Unsupported(format!(
            "`#compile_ptx` currently supports only one-argument PTX functions for `{}`",
            function.name.name
        )));
    }
    if is_device_view(current) {
        let input = match &arrow.parameter {
            ArrowParameter::Binder(b) => &b.ty,
            ArrowParameter::Domain(t) => t,
        };
        if !is_device_view(input)
            || ptx_array_element_type(input)? != ptx_array_element_type(current)?
        {
            return Err(Error::Unsupported(
                "kernel must return its input DeviceView type".into(),
            ));
        }
    } else if !matches!(current, Term::Unit) {
        return Err(Error::Unsupported(format!(
            "`#compile_ptx` currently supports only PTX functions returning `()` for `{}`",
            function.name.name
        )));
    }
    Ok(())
}

fn ptx_parameter_type(function: &neco_rs_parser::FunctionDeclaration) -> Result<&'static str> {
    let Term::Arrow(arrow) = &function.ty else {
        unreachable!("validated PTX functions always have one parameter");
    };
    ptx_parameter_type_for_arrow_parameter(&arrow.parameter, &function.name.name)
}

fn validate_ptx_parameter_type(parameter: &ArrowParameter, function_name: &str) -> Result<()> {
    ptx_parameter_type_for_arrow_parameter(parameter, function_name).map(|_| ())
}

fn ptx_parameter_type_for_arrow_parameter(
    parameter: &ArrowParameter,
    function_name: &str,
) -> Result<&'static str> {
    let ty = match parameter {
        ArrowParameter::Binder(binder) => binder.ty.as_ref(),
        ArrowParameter::Domain(ty) => ty.as_ref(),
    };
    if ptx_array_element_type(ty)?.is_some() {
        return Ok(".u64");
    }
    match simple_type_name(ty) {
        Some("i32") => Ok(".u32"),
        Some("i64") => Ok(".u64"),
        Some("f32") => Ok(".f32"),
        Some("u8") => Ok(".u8"),
        _ => Err(Error::Unsupported(format!(
            "`#compile_ptx` currently supports only primitive i32/i64/f32/u8 parameters for `{function_name}`"
        ))),
    }
}

fn ptx_parameter_name(function: &neco_rs_parser::FunctionDeclaration) -> Result<&str> {
    let Term::Arrow(arrow) = &function.ty else {
        unreachable!("validated PTX functions always have one parameter");
    };
    match &arrow.parameter {
        ArrowParameter::Binder(binder) => Ok(&binder.name),
        ArrowParameter::Domain(_) => Err(Error::Unsupported(format!(
            "`#compile_ptx` target `{}` must name its PTX parameter",
            function.name.name
        ))),
    }
}

fn ptx_array_parameter_element_type(
    function: &neco_rs_parser::FunctionDeclaration,
) -> Result<ArrayElementType> {
    let Term::Arrow(arrow) = &function.ty else {
        unreachable!("validated PTX functions always have one parameter");
    };
    let ty = match &arrow.parameter {
        ArrowParameter::Binder(binder) => binder.ty.as_ref(),
        ArrowParameter::Domain(ty) => ty.as_ref(),
    };
    ptx_array_element_type(ty)?.ok_or_else(|| {
        Error::Unsupported(format!(
            "`#compile_ptx` target `{}` must receive a `DeviceView` parameter to use PTX device operations",
            function.name.name
        ))
    })
}

fn ptx_array_element_type(ty: &Term) -> Result<Option<ArrayElementType>> {
    let Term::Application { callee, arguments } = ty else {
        return Ok(None);
    };
    let Term::Path(path) = callee.as_ref() else {
        return Ok(None);
    };
    if path.token_keyword_package.is_some()
        || path.segments.len() != 1
        || !matches!(path.segments[0].lexeme.as_str(), "DeviceView")
    {
        return Ok(None);
    }
    let [element_type] = arguments.as_slice() else {
        return Err(Error::Unsupported(
            "`DeviceView` PTX parameter must receive exactly one element type".to_string(),
        ));
    };
    match simple_type_name(element_type) {
        Some("i32") => Ok(Some(ArrayElementType::I32)),
        Some("i64") => Ok(Some(ArrayElementType::I64)),
        Some("f32") => Ok(Some(ArrayElementType::F32)),
        Some("u8") => Ok(Some(ArrayElementType::U8)),
        _ => Err(Error::Unsupported(
            "`DeviceView` PTX parameter supports only i32/i64/f32/u8 elements".to_string(),
        )),
    }
}

fn flatten_application(term: &Term) -> Option<(&Term, Vec<Term>)> {
    let Term::Application { callee, arguments } = term else {
        return None;
    };
    if let Some((root, mut flattened)) = flatten_application(callee) {
        flattened.extend(arguments.iter().cloned());
        Some((root, flattened))
    } else {
        Some((callee, arguments.clone()))
    }
}

fn ptx_scalar_type(ty: &Term) -> Option<ArrayElementType> {
    match simple_type_name(ty) {
        Some("i32") => Some(ArrayElementType::I32),
        Some("i64") => Some(ArrayElementType::I64),
        Some("f32") => Some(ArrayElementType::F32),
        Some("u8") => Some(ArrayElementType::U8),
        _ => None,
    }
}

fn ptx_element_size(ty: ArrayElementType) -> i32 {
    match ty {
        ArrayElementType::I32 | ArrayElementType::F32 => 4,
        ArrayElementType::I64 => 8,
        ArrayElementType::U8 => 1,
    }
}

fn ptx_memory_type(ty: ArrayElementType) -> &'static str {
    match ty {
        ArrayElementType::I32 => "u32",
        ArrayElementType::I64 => "u64",
        ArrayElementType::F32 => "f32",
        ArrayElementType::U8 => "u8",
    }
}

fn ptx_register_type(ty: ArrayElementType) -> &'static str {
    match ty {
        ArrayElementType::I32 | ArrayElementType::U8 => "u32",
        ArrayElementType::I64 => "u64",
        ArrayElementType::F32 => "f32",
    }
}

fn ptx_binary_primitive(name: &str) -> Option<(ArrayElementType, &'static str)> {
    match scalar_primitive(name) {
        Some(ScalarPrimitive::Binary { ty, op }) => {
            ptx_binary_instruction(ty, op).map(|instruction| (array_element_type(ty), instruction))
        }
        _ => None,
    }
}

fn ptx_unary_primitive(name: &str) -> Option<(ArrayElementType, &'static str)> {
    match scalar_primitive(name) {
        Some(ScalarPrimitive::Unary {
            ty: ScalarType::F32,
            op: ScalarUnaryOp::Sqrt,
        }) => Some((ArrayElementType::F32, "sqrt.rn.f32")),
        _ => None,
    }
}

fn ptx_comparison_primitive(name: &str) -> Option<(ArrayElementType, &'static str)> {
    match scalar_primitive(name) {
        Some(ScalarPrimitive::Comparison { ty, kind }) => {
            let ty = match ty {
                ScalarType::I32 => ArrayElementType::I32,
                ScalarType::F32 => ArrayElementType::F32,
                ScalarType::I64 | ScalarType::U8 => return None,
            };
            Some((ty, ptx_comparison_instruction(kind)))
        }
        _ => None,
    }
}

fn ptx_comparison_type(ty: ArrayElementType) -> &'static str {
    match ty {
        ArrayElementType::I32 => "s32",
        ArrayElementType::F32 => "f32",
        ArrayElementType::I64 | ArrayElementType::U8 => unreachable!(),
    }
}

fn ptx_conversion_primitive(
    name: &str,
) -> Option<(ArrayElementType, ArrayElementType, &'static str)> {
    match scalar_primitive(name) {
        Some(ScalarPrimitive::Conversion {
            source: ScalarType::I32,
            dest: ScalarType::F32,
        }) => Some((
            ArrayElementType::I32,
            ArrayElementType::F32,
            "cvt.rn.f32.s32",
        )),
        Some(ScalarPrimitive::Conversion {
            source: ScalarType::F32,
            dest: ScalarType::I32,
        }) => Some((
            ArrayElementType::F32,
            ArrayElementType::I32,
            "cvt.rzi.s32.f32",
        )),
        _ => None,
    }
}

fn array_element_type(ty: ScalarType) -> ArrayElementType {
    match ty {
        ScalarType::I32 => ArrayElementType::I32,
        ScalarType::I64 => ArrayElementType::I64,
        ScalarType::F32 => ArrayElementType::F32,
        ScalarType::U8 => ArrayElementType::U8,
    }
}

fn ptx_binary_instruction(ty: ScalarType, op: ScalarBinaryOp) -> Option<&'static str> {
    match (ty, op) {
        (ScalarType::I32, ScalarBinaryOp::Add) => Some("add.s32"),
        (ScalarType::I32, ScalarBinaryOp::Sub) => Some("sub.s32"),
        (ScalarType::I32, ScalarBinaryOp::Mul) => Some("mul.lo.s32"),
        (ScalarType::I32, ScalarBinaryOp::Div) => Some("div.s32"),
        (ScalarType::I32, ScalarBinaryOp::Mod) => Some("rem.s32"),
        (ScalarType::I32, ScalarBinaryOp::Xor) => Some("xor.b32"),
        (ScalarType::I32, ScalarBinaryOp::Shl) => Some("shl.b32"),
        (ScalarType::I32, ScalarBinaryOp::Shr) => Some("shr.u32"),
        (ScalarType::I64, ScalarBinaryOp::Add) => Some("add.s64"),
        (ScalarType::I64, ScalarBinaryOp::Sub) => Some("sub.s64"),
        (ScalarType::I64, ScalarBinaryOp::Mul) => Some("mul.lo.s64"),
        (ScalarType::I64, ScalarBinaryOp::Div) => Some("div.s64"),
        (ScalarType::F32, ScalarBinaryOp::Add) => Some("add.rn.f32"),
        (ScalarType::F32, ScalarBinaryOp::Sub) => Some("sub.rn.f32"),
        (ScalarType::F32, ScalarBinaryOp::Mul) => Some("mul.rn.f32"),
        (ScalarType::F32, ScalarBinaryOp::Div) => Some("div.rn.f32"),
        _ => None,
    }
}

fn ptx_comparison_instruction(kind: crate::ir::ComparisonKind) -> &'static str {
    match kind {
        crate::ir::ComparisonKind::Eq => "eq",
        crate::ir::ComparisonKind::Lte => "le",
        crate::ir::ComparisonKind::Lt => "lt",
        crate::ir::ComparisonKind::Gte => "ge",
        crate::ir::ComparisonKind::Gt => "gt",
    }
}

fn ptx_special_register(name: &str) -> Option<&'static str> {
    match name {
        "ctaid_x" => Some("%ctaid.x"),
        "ctaid_y" => Some("%ctaid.y"),
        "ctaid_z" => Some("%ctaid.z"),
        "ntid_x" => Some("%ntid.x"),
        "ntid_y" => Some("%ntid.y"),
        "ntid_z" => Some("%ntid.z"),
        "tid_x" => Some("%tid.x"),
        "tid_y" => Some("%tid.y"),
        "tid_z" => Some("%tid.z"),
        _ => None,
    }
}

fn simple_path_name(term: &Term) -> Option<&str> {
    let Term::Path(path) = term else {
        return None;
    };
    if path.token_keyword_package.is_none() && path.segments.len() == 1 {
        Some(path.segments[0].lexeme.as_str())
    } else {
        None
    }
}

fn parse_ptx_i32_literal(term: &Term) -> Result<Option<i32>> {
    match term {
        Term::Application { callee, arguments } => {
            let [suffix] = arguments.as_slice() else {
                return Ok(None);
            };
            if simple_path_name(suffix) != Some("i32") {
                return Ok(None);
            }
            let Term::IntegerLiteral(literal) = callee.as_ref() else {
                return Ok(None);
            };
            literal
                .parse::<i32>()
                .map(Some)
                .map_err(|_| Error::Unsupported("PTX i32 literal is out of range".to_string()))
        }
        Term::IntegerLiteral(literal) => literal
            .parse::<i32>()
            .map(Some)
            .map_err(|_| Error::Unsupported("PTX i32 literal is out of range".to_string())),
        _ => Ok(None),
    }
}

fn parse_ptx_i64_literal(term: &Term) -> Result<Option<i64>> {
    match term {
        Term::Application { callee, arguments } => {
            let [suffix] = arguments.as_slice() else {
                return Ok(None);
            };
            if simple_path_name(suffix) != Some("i64") {
                return Ok(None);
            }
            let Term::IntegerLiteral(literal) = callee.as_ref() else {
                return Ok(None);
            };
            literal
                .parse::<i64>()
                .map(Some)
                .map_err(|_| Error::Unsupported("PTX i64 literal is out of range".to_string()))
        }
        _ => Ok(None),
    }
}

fn parse_ptx_f32_literal_bits(term: &Term) -> Result<Option<u32>> {
    let Term::Application { callee, arguments } = term else {
        return Ok(None);
    };
    let [suffix] = arguments.as_slice() else {
        return Ok(None);
    };
    if simple_path_name(suffix) != Some("f32") {
        return Ok(None);
    }
    let Term::IntegerLiteral(literal) = callee.as_ref() else {
        return Ok(None);
    };
    let value = literal
        .parse::<f32>()
        .map_err(|_| Error::Unsupported("PTX f32 literal could not be parsed".to_string()))?;
    Ok(Some(value.to_bits()))
}

fn simple_type_name(ty: &Term) -> Option<&str> {
    let Term::Path(path) = ty else {
        return None;
    };
    if path.token_keyword_package.is_none() && path.segments.len() == 1 {
        Some(path.segments[0].lexeme.as_str())
    } else {
        None
    }
}

fn is_device_view(ty: &Term) -> bool {
    matches!(super::ungroup(ty), Term::Application { callee, .. } if simple_path_name(callee) == Some("DeviceView"))
}

pub(super) fn normalize_owned_functions(
    functions: &mut HashMap<String, PtxFunction>,
    state: &LoweringState,
) {
    for (name, function) in functions {
        let checked = &state.statement_functions[name];
        function.body = checked.body.clone();
        function.result_ty = checked.result_ty.clone();
        function.parameters = checked
            .parameters
            .iter()
            .map(|p| PtxFunctionParameter {
                name: p.name.clone(),
                ty: p.ty.clone(),
            })
            .collect();
    }
}

fn validate_view_state_layout(ty: &Term, structs: &HashMap<String, StructSignature>) -> Result<()> {
    if is_device_view(ty) {
        return Ok(());
    }
    if let Term::Tuple(types) = super::ungroup(ty) {
        for ty in types {
            validate_view_state_layout(ty, structs)?;
        }
        return Ok(());
    }
    super::loops::validate_state_layout(ty, structs)
}
