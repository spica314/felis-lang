//! Pre-evaluation ownership checking, across every function of an owned unit.
use super::{
    LoweringState,
    scalar::{ScalarPrimitive, ScalarType, scalar_primitive},
};
use crate::{Error, Result};
use neco_rs_parser::{BindingPattern, Block, ElseBranch, Pattern, Statement, Term};
use std::collections::{BTreeMap, HashMap, HashSet};
#[derive(Clone, Debug, PartialEq, Eq)]
enum Ty {
    Unit,
    Scalar(String),
    Type,
    Array(String, Option<i32>),
    Tuple(Vec<Ty>),
    Named(String, Vec<Ty>),
    Never,
}
#[derive(Clone)]
struct Binding {
    ty: Ty,
    definition: String,
    moved: Option<String>,
}
type Env = BTreeMap<String, Binding>;
struct Loop {
    outer: Env,
    parameters: Vec<Ty>,
    breaks: Vec<Ty>,
}
struct Checker<'a> {
    state: &'a LoweringState,
    function: String,
    position: usize,
    location: Option<(usize, usize)>,
    loops: Vec<Loop>,
    io: bool,
    ptx: bool,
    scalar_parameters: HashSet<String>,
}
fn err(m: impl Into<String>) -> Error {
    Error::Unsupported(format!("ownership: {}", m.into()))
}
fn name(t: &Term) -> Option<String> {
    let Term::Path(p) = super::ungroup(t) else {
        return None;
    };
    Some(
        p.segments
            .iter()
            .map(|s| s.lexeme.as_str())
            .collect::<Vec<_>>()
            .join("::"),
    )
}
fn scalar(n: &str) -> Ty {
    Ty::Scalar(n.into())
}
fn scalar_ty(t: ScalarType) -> Ty {
    scalar(match t {
        ScalarType::I32 => "i32",
        ScalarType::I64 => "i64",
        ScalarType::F32 => "f32",
        ScalarType::U8 => "u8",
    })
}
impl Checker<'_> {
    fn site(&self) -> String {
        match self.location {
            Some((r, c)) => format!("{}:{r}:{c}", self.function),
            None => format!("{} parameter/declaration {}", self.function, self.position),
        }
    }
    fn ty(&self, t: &Term) -> Result<Ty> {
        Ok(match super::ungroup(t) {
            Term::Unit => Ty::Unit,
            Term::Tuple(ts) => Ty::Tuple(ts.iter().map(|t| self.ty(t)).collect::<Result<_>>()?),
            Term::Path(_) => {
                let n = name(t).unwrap();
                let n = self.state.resolve_builtin_alias(&n);
                match n {
                    "i32" | "i64" | "f32" | "u8" | "bool" | "StaticBytes" | "FileDescriptor" => {
                        scalar(n)
                    }
                    "Type" => Ty::Type,
                    _ => Ty::Named(n.into(), vec![]),
                }
            }
            Term::Application { callee, arguments } => {
                let n = name(callee).ok_or_else(|| err("invalid type"))?;
                let n = self.state.resolve_builtin_alias(&n);
                let a = super::normalize_numeric_literal_arguments(arguments);
                match n {
                    "Type" => Ty::Type,
                    "Array" | "ArrayVL" => {
                        if a.len() != if n == "Array" { 2 } else { 1 } {
                            return Err(err("array type arity"));
                        }
                        let e = name(&a[0]).ok_or_else(|| err("invalid element type"))?;
                        Ty::Array(
                            self.state.resolve_builtin_alias(&e).into(),
                            if n == "Array" {
                                Some(self.length(&a[1])?)
                            } else {
                                None
                            },
                        )
                    }
                    _ => Ty::Named(
                        n.into(),
                        a.iter().map(|t| self.ty(t)).collect::<Result<_>>()?,
                    ),
                }
            }
            _ => {
                return Err(err(format!(
                    "{}: unsupported owned type {t:?}",
                    self.site()
                )));
            }
        })
    }
    fn element(&self, e: &str) -> Ty {
        if matches!(e, "i32" | "i64" | "f32" | "u8") {
            scalar(e)
        } else {
            Ty::Named(e.into(), vec![])
        }
    }
    fn signature_constraints(
        &self,
        f: &super::declarations::StatementFunction,
    ) -> Result<HashSet<String>> {
        fn collect(c: &Checker<'_>, t: &Ty, out: &mut HashSet<String>) -> Result<()> {
            match t {
                Ty::Array(e, _) => {
                    if !matches!(e.as_str(), "i32" | "i64" | "f32" | "u8") {
                        out.insert(e.clone());
                    }
                }
                Ty::Named(n, ts) => {
                    for constructor in c
                        .state
                        .constructors
                        .values()
                        .filter(|constructor| &constructor.type_name == n)
                    {
                        let generic_names = constructor
                            .parameters
                            .iter()
                            .filter_map(|p| {
                                (c.ty(&p.ty).ok() == Some(Ty::Type))
                                    .then(|| p.name.as_deref())
                                    .flatten()
                            })
                            .collect::<Vec<_>>();
                        for p in &constructor.parameters {
                            if let Ty::Array(element, _) = c.ty(&p.ty)?
                                && let Some(index) = generic_names
                                    .iter()
                                    .position(|parameter| *parameter == element)
                                && let Some(Ty::Named(argument, parameters)) = ts.get(index)
                                && parameters.is_empty()
                                && !matches!(argument.as_str(), "i32" | "i64" | "f32" | "u8")
                            {
                                out.insert(argument.clone());
                            }
                        }
                    }
                    for t in ts {
                        collect(c, t, out)?
                    }
                }
                Ty::Tuple(ts) => {
                    for t in ts {
                        collect(c, t, out)?
                    }
                }
                _ => {}
            }
            Ok(())
        }
        let mut out = HashSet::new();
        for t in f
            .parameters
            .iter()
            .map(|p| &p.ty)
            .chain(std::iter::once(&f.result_ty))
        {
            collect(self, &self.ty(t)?, &mut out)?
        }
        Ok(out)
    }
    fn valid_type(&self, t: &Ty, parameters: &HashSet<String>) -> Result<()> {
        match t {
            Ty::Named(n, args) => {
                if matches!(n.as_str(), "ArrayVLPTX" | "DeviceView") {
                    if (n == "DeviceView" && !self.ptx) || (n == "ArrayVLPTX" && self.ptx) {
                        return Err(err("device owner/view cannot cross the host/PTX boundary"));
                    }
                    if args.len() != 1
                        || !matches!(&args[0], Ty::Scalar(e) if matches!(e.as_str(), "i32"|"i64"|"f32"|"u8"))
                    {
                        return Err(err("device element must be i32/i64/f32/u8"));
                    }
                    return Ok(());
                }
                if n == "Rc" {
                    if args.len() != 1 {
                        return Err(err("Rc requires one concrete payload type"));
                    }
                    self.rc_payload(&args[0], &mut HashSet::new())?;
                }
                if n != "Rc"
                    && !parameters.contains(n)
                    && !self.state.structs.contains_key(n)
                    && !self.state.constructors.values().any(|c| c.type_name == *n)
                {
                    return Err(err(format!("unknown type `{n}`")));
                }
                for a in args {
                    self.valid_type(a, parameters)?
                }
            }
            Ty::Tuple(ts) => {
                for t in ts {
                    self.valid_type(t, parameters)?
                }
            }
            Ty::Array(e, _)
                if !matches!(e.as_str(), "i32" | "i64" | "f32" | "u8")
                    && !parameters.contains(e) =>
            {
                return Err(err("unsupported array element type"));
            }
            _ => {}
        }
        Ok(())
    }
    fn rc_payload(&self, t: &Ty, seen: &mut HashSet<String>) -> Result<()> {
        match t {
            Ty::Unit | Ty::Scalar(_) => Ok(()),
            Ty::Tuple(ts) => {
                for t in ts {
                    self.rc_payload(t, seen)?;
                }
                Ok(())
            }
            Ty::Named(n, args) if n == "Rc" && args.len() == 1 => {
                if seen.contains(&format!("{:?}", args[0])) {
                    Ok(())
                } else {
                    self.rc_payload(&args[0], seen)
                }
            }
            Ty::Named(n, args) => {
                let key = format!("{t:?}");
                if !seen.insert(key.clone()) {
                    return if self.state.structs.contains_key(n) {
                        Err(err("recursive by-value RC payload layout"))
                    } else {
                        Ok(())
                    };
                }
                if seen.len() > 128 {
                    return Err(err("RC payload nesting is too deep"));
                }
                if let Some(s) = self.state.structs.get(n) {
                    if s.is_rc {
                        return Err(err("legacy RC payload is unavailable"));
                    }
                    for f in &s.fields {
                        self.rc_payload(&self.ty(&f.ty)?, seen)?;
                    }
                } else {
                    let cs: Vec<_> = self
                        .state
                        .constructors
                        .values()
                        .filter(|c| c.type_name == *n)
                        .collect();
                    if cs.is_empty() {
                        return Err(err("RC payload must be a concrete immutable type"));
                    }
                    for c in cs {
                        if c.is_rc {
                            return Err(err("legacy RC payload is unavailable"));
                        }
                        let mut subst = HashMap::new();
                        let mut arguments = args.iter();
                        for p in &c.parameters {
                            let ty = self.ty(&p.ty)?;
                            if ty == Ty::Type {
                                let a = arguments
                                    .next()
                                    .ok_or_else(|| err("RC payload type arity"))?;
                                subst.insert(
                                    p.name
                                        .clone()
                                        .ok_or_else(|| err("unnamed type parameter"))?,
                                    a.clone(),
                                );
                            } else {
                                self.rc_payload(&substitute(&ty, &subst), seen)?;
                            }
                        }
                        if arguments.next().is_some() {
                            return Err(err("RC payload type arity"));
                        }
                    }
                }
                seen.remove(&key);
                Ok(())
            }
            _ => Err(err(
                "RC payload cannot contain uniquely owned mutable storage",
            )),
        }
    }
    fn numeric(&self, t: &Term, n: &str) -> Result<Ty> {
        match n {
            "i32" => {
                super::lower_i32_expr(t, self.state)?;
            }
            "i64" => {
                super::lower_i64_expr(t, self.state)?;
            }
            "f32" => {
                super::lower_f32_expr(t, self.state)?;
            }
            "u8" => {
                super::lower_u8_expr(t, self.state)?;
            }
            _ => return Err(err("invalid numeric suffix")),
        }
        Ok(scalar(n))
    }
    fn nonnegative(&self, t: &Term) -> Result<()> {
        if matches!(super::lower_i32_expr(t,self.state),Ok(crate::ir::I32Expr::Literal(n)) if n<0) {
            Err(err("negative static length"))
        } else {
            Ok(())
        }
    }
    fn length(&self, t: &Term) -> Result<i32> {
        match super::lower_i32_expr(t, self.state)? {
            crate::ir::I32Expr::Literal(n) if n >= 0 => Ok(n),
            _ => Err(err("fixed length must be a nonnegative i32 constant")),
        }
    }
    fn linear(&self, t: &Ty) -> bool {
        self.linear_inner(t, &mut HashSet::new())
    }
    fn linear_inner(&self, t: &Ty, seen: &mut HashSet<String>) -> bool {
        match t {
            Ty::Array(..) => true,
            Ty::Tuple(ts) => ts.iter().any(|t| self.linear_inner(t, seen)),
            Ty::Named(n, args) => {
                if matches!(n.as_str(), "Rc" | "ArrayVLPTX" | "DeviceView") {
                    return true;
                }
                if self.scalar_parameters.contains(n) {
                    return false;
                }
                let key = format!("{t:?}");
                if !seen.insert(key.clone()) {
                    return true;
                }
                let r = if let Some(s) = self.state.structs.get(n) {
                    s.is_rc
                        || s.fields
                            .iter()
                            .any(|f| self.ty(&f.ty).map_or(true, |t| self.linear_inner(&t, seen)))
                } else {
                    let cs = self
                        .state
                        .constructors
                        .values()
                        .filter(|c| c.type_name == *n)
                        .collect::<Vec<_>>();
                    cs.is_empty()
                        || cs.iter().any(|c| {
                            if c.is_rc {
                                return true;
                            }
                            let mut subst = HashMap::new();
                            let mut types = args.iter();
                            c.parameters.iter().any(|p| match self.ty(&p.ty) {
                                Ok(Ty::Type) => {
                                    if let (Some(n), Some(t)) = (&p.name, types.next()) {
                                        subst.insert(n.clone(), t.clone());
                                    }
                                    false
                                }
                                Ok(t) => self.linear_inner(&substitute(&t, &subst), seen),
                                Err(_) => true,
                            })
                        })
                };
                seen.remove(&key);
                r
            }
            _ => false,
        }
    }
    fn expect(&self, a: &Ty, b: &Ty) -> Result<()> {
        if a == b || *a == Ty::Never {
            Ok(())
        } else {
            Err(err(format!("{}: expected {b:?}, got {a:?}", self.site())))
        }
    }
    fn discard(&self, t: &Ty) -> Result<()> {
        if self.linear(t) {
            Err(err(format!(
                "unconsumed owned value {t:?} discarded at {}",
                self.site()
            )))
        } else {
            Ok(())
        }
    }
    fn consume(&self, n: &str, env: &mut Env) -> Result<Ty> {
        let b = env
            .get_mut(n)
            .ok_or_else(|| err(format!("unknown value `{n}`")))?;
        if self.linear(&b.ty) {
            if let Some(m) = &b.moved {
                return Err(err(format!(
                    "`{n}` defined at {}, first moved at {m}, reused at {}",
                    b.definition,
                    self.site()
                )));
            }
            if self.loops.iter().any(|l| {
                l.outer
                    .get(n)
                    .is_some_and(|old| old.moved.is_none() && old.definition == b.definition)
            }) {
                return Err(err(format!(
                    "loop captures linear `{n}`; use a state parameter"
                )));
            }
            b.moved = Some(self.site());
        }
        Ok(b.ty.clone())
    }
    fn bind(&self, p: &BindingPattern, t: Ty, env: &mut Env) -> Result<()> {
        match (p, t) {
            (BindingPattern::Wildcard, t) => self.discard(&t),
            (BindingPattern::Struct { name, fields }, Ty::Named(n, args))
                if *name == n && args.is_empty() =>
            {
                let signature = self
                    .state
                    .structs
                    .get(&n)
                    .ok_or_else(|| err("unknown struct pattern"))?;
                if fields.len() != signature.fields.len() {
                    return Err(err("struct pattern must decompose every field"));
                }
                let mut names = HashSet::new();
                let mut patterns = Vec::new();
                let mut types = Vec::new();
                for (name, pattern) in fields {
                    if !names.insert(name) {
                        return Err(err("duplicate struct pattern field"));
                    }
                    let field = signature
                        .fields
                        .iter()
                        .find(|f| f.name == *name)
                        .ok_or_else(|| err("unknown struct pattern field"))?;
                    patterns.push(pattern.clone());
                    types.push(self.ty(&field.ty)?);
                }
                self.bind(&BindingPattern::Tuple(patterns), Ty::Tuple(types), env)
            }

            (BindingPattern::Name(n), t) => {
                if let Some(b) = env.get(n)
                    && b.moved.is_none()
                    && self.linear(&b.ty)
                {
                    return Err(err(format!(
                        "shadowing unconsumed `{n}` defined at {}",
                        b.definition
                    )));
                }
                env.insert(
                    n.clone(),
                    Binding {
                        ty: t,
                        definition: self.site(),
                        moved: None,
                    },
                );
                Ok(())
            }
            (BindingPattern::Tuple(ps), Ty::Tuple(ts)) if ps.len() == ts.len() => {
                let mut seen = HashSet::new();
                fn names(p: &BindingPattern, s: &mut HashSet<String>) -> Result<()> {
                    match p {
                        BindingPattern::Name(n) if !s.insert(n.clone()) => {
                            Err(err("duplicate tuple binding"))
                        }
                        BindingPattern::Struct { fields, .. } => {
                            for (_, p) in fields {
                                names(p, s)?
                            }
                            Ok(())
                        }
                        BindingPattern::Tuple(ps) => {
                            for p in ps {
                                names(p, s)?
                            }
                            Ok(())
                        }
                        _ => Ok(()),
                    }
                }
                names(p, &mut seen)?;
                for (p, t) in ps.iter().zip(ts) {
                    self.bind(p, t, env)?
                }
                Ok(())
            }
            _ => Err(err("tuple binding shape mismatch")),
        }
    }
    fn no_live(&self, env: &Env, except: &Env) -> Result<()> {
        for (n, b) in env {
            if b.moved.is_none()
                && self.linear(&b.ty)
                && !except
                    .get(n)
                    .is_some_and(|old| old.definition == b.definition)
            {
                return Err(err(format!(
                    "`{n}` defined at {} is unconsumed at exit {}",
                    b.definition,
                    self.site()
                )));
            }
        }
        Ok(())
    }
    fn merge(&self, env: &mut Env, a: &Env, b: &Env) -> Result<()> {
        for (n, v) in env {
            if self.linear(&v.ty) {
                if a[n].moved.is_some() != b[n].moved.is_some() {
                    return Err(err(format!("branches leave different ownership of `{n}`")));
                }
                v.moved = a[n].moved.clone();
            }
        }
        Ok(())
    }
    fn block(&mut self, b: &Block, env: &mut Env) -> Result<Ty> {
        let old = env.clone();
        let mut dead = false;
        for s in &b.statements {
            self.position += 1;
            dead |= self.statement(s, env)? == Ty::Never;
        }
        let result = if let Some(t) = &b.tail {
            self.expr(t, env)?
        } else {
            Ty::Unit
        };
        dead |= result == Ty::Never;
        if !dead {
            self.no_live(env, &old)?
        }
        let after = env.clone();
        *env = old;
        for (n, b) in env.iter_mut() {
            if let Some(next) = after.get(n)
                && b.definition == next.definition
            {
                b.moved = next.moved.clone();
            } else if self.linear(&b.ty) {
                b.moved = Some(self.site());
            }
        }
        Ok(if dead { Ty::Never } else { result })
    }
    fn statement(&mut self, s: &Statement, env: &mut Env) -> Result<Ty> {
        match s {
            Statement::Let(b) => {
                if b.operator == neco_rs_parser::LetOperator::Equals
                    && super::term_uses_io_builtin(&b.value, self.state, &mut HashSet::new())
                {
                    return Err(err(
                        "IO expression must be bound with <-; memory operations do not hide argument effects",
                    ));
                }
                if b.operator == neco_rs_parser::LetOperator::LeftArrow && !self.io && !self.ptx {
                    return Err(err("<- requires IO or PTX"));
                }

                let definition = (b.span.start.r + 1, b.span.start.c + 1);
                let t = self.expr(&b.value, env)?;
                if !b.inferred {
                    self.expect(&t, &self.ty(&b.ty)?)?
                }
                if t == Ty::Never {
                    return Ok(t);
                }
                self.location = Some(definition);
                self.bind(&b.binder, t, env)?;
                Ok(Ty::Unit)
            }
            Statement::Expression(t) => {
                let t = self.expr(t, env)?;
                self.discard(&t)?;
                Ok(t)
            }
            Statement::If(b) => {
                let t = self.branch(b, env)?;
                self.discard(&t)?;
                Ok(t)
            }
            Statement::Loop(l) => {
                let t = self.loop_expr(l, env)?;
                self.discard(&t)?;
                Ok(t)
            }
            Statement::Break(t) => {
                let t = if let Some(t) = t {
                    self.expr(t, env)?
                } else {
                    Ty::Unit
                };
                let l = self.loops.last().ok_or_else(|| err("break outside loop"))?;
                self.no_live(env, &l.outer)?;
                self.loops.last_mut().unwrap().breaks.push(t);
                Ok(Ty::Never)
            }
            Statement::Continue(args) => {
                let args = super::normalize_numeric_literal_arguments(args);
                let ts = args
                    .iter()
                    .map(|a| self.expr(a, env))
                    .collect::<Result<Vec<_>>>()?;
                let l = self
                    .loops
                    .last()
                    .ok_or_else(|| err("continue outside loop"))?;
                self.expect(&Ty::Tuple(ts), &Ty::Tuple(l.parameters.clone()))?;
                self.no_live(env, &l.outer)?;
                Ok(Ty::Never)
            }
            Statement::Item(_) => Err(err("local declarations unsupported")),
        }
    }
    fn branch(&mut self, b: &neco_rs_parser::IfStatement, env: &mut Env) -> Result<Ty> {
        let c = self.expr(&b.condition, env)?;
        self.expect(&c, &scalar("bool"))?;
        let mut a = env.clone();
        let mut e = env.clone();
        let at = self.block(&b.then_block, &mut a)?;
        let et = match &b.else_branch {
            Some(ElseBranch::Block(b)) => self.block(b, &mut e)?,
            Some(ElseBranch::If(b)) => self.branch(b, &mut e)?,
            None => Ty::Unit,
        };
        if at == Ty::Never {
            *env = e;
            return Ok(et);
        }
        if et == Ty::Never {
            *env = a;
            return Ok(at);
        }
        self.expect(&at, &et)?;
        self.merge(env, &a, &e)?;
        Ok(at)
    }
    fn loop_expr(&mut self, l: &neco_rs_parser::LoopStatement, env: &mut Env) -> Result<Ty> {
        let mut params = vec![];
        for p in &l.parameters {
            let t = self.expr(&p.initial, env)?;
            self.expect(&t, &self.ty(&p.binder.ty)?)?;
            params.push(t)
        }
        let mut outer = env.clone();
        let mut body = outer.clone();
        for (p, t) in l.parameters.iter().zip(&params) {
            self.bind(
                &BindingPattern::Name(p.binder.name.clone()),
                t.clone(),
                &mut body,
            )?;
            outer.remove(&p.binder.name);
        }
        self.loops.push(Loop {
            outer,
            parameters: params,
            breaks: vec![],
        });
        let t = self.block(&l.body, &mut body)?;
        if t != Ty::Never {
            self.no_live(&body, &self.loops.last().unwrap().outer)?
        }
        let c = self.loops.pop().unwrap();
        let Some(result) = c.breaks.first().cloned() else {
            return Ok(Ty::Never);
        };
        for t in c.breaks {
            self.expect(&t, &result)?
        }
        Ok(result)
    }
    fn expr(&mut self, t: &Term, env: &mut Env) -> Result<Ty> {
        self.position += 1;
        if let Term::Path(p) = super::ungroup(t)
            && let Some(token) = p.segments.first()
        {
            self.location = Some((token.span.start.r + 1, token.span.start.c + 1));
        }
        match super::ungroup(t) {
            Term::Unit => Ok(Ty::Unit),
            Term::Tuple(ts) => Ok(Ty::Tuple(
                ts.iter()
                    .map(|t| self.expr(t, env))
                    .collect::<Result<_>>()?,
            )),
            Term::Path(_) => {
                let n = name(t).unwrap();
                if matches!(n.as_str(), "true" | "false") {
                    return Ok(scalar("bool"));
                }
                if env.contains_key(&n) {
                    return self.consume(&n, env);
                }
                if matches!(
                    self.state.environment.get(&n),
                    Some(crate::effect::Value::StaticBytes { .. })
                ) {
                    return Ok(scalar("StaticBytes"));
                }
                if self.ptx
                    && matches!(
                        n.as_str(),
                        "tid_x"
                            | "tid_y"
                            | "tid_z"
                            | "ntid_x"
                            | "ntid_y"
                            | "ntid_z"
                            | "ctaid_x"
                            | "ctaid_y"
                            | "ctaid_z"
                    )
                {
                    return Ok(scalar("i32"));
                }
                if matches!(n.as_str(), "IO::stdin" | "IO::stdout" | "IO::stderr") {
                    if !self.io {
                        return Err(err("standard descriptor requires IO"));
                    }
                    return Ok(scalar("FileDescriptor"));
                }
                if self.state.resolve_builtin_alias(&n) == "IO::cu_ctx_synchronize" {
                    return self.call(&n, &[], env);
                }
                if self.state.statement_functions.contains_key(&n)
                    || self.state.constructors.contains_key(&n)
                {
                    return self.call(&n, &[], env);
                }
                Err(err(format!("unknown value `{n}` at {}", self.site())))
            }
            Term::IntegerLiteral(s) => {
                for suffix in ["i32", "i64", "f32", "u8"] {
                    if s.ends_with(suffix) {
                        return self.numeric(t, suffix);
                    }
                }
                Err(err("literal requires numeric suffix"))
            }
            Term::StringLiteral(_) => Ok(scalar("StaticBytes")),
            Term::CharLiteral(_) => Ok(scalar("u8")),
            Term::Application { callee, arguments } => {
                if let Term::IntegerLiteral(_) = callee.as_ref()
                    && arguments.len() == 1
                {
                    return self.numeric(
                        t,
                        &name(&arguments[0]).ok_or_else(|| err("invalid literal suffix"))?,
                    );
                }
                let n = name(callee)
                    .ok_or_else(|| err("callee must be a declared function/builtin"))?;
                self.call(
                    &n,
                    &super::normalize_numeric_literal_arguments(arguments),
                    env,
                )
            }
            Term::Block(b) => self.block(b, env),
            Term::If(b) => self.branch(b, env),
            Term::Loop(l) => self.loop_expr(l, env),
            Term::StructLiteral { path, fields } => {
                let n = name(&Term::Path(path.clone())).unwrap();
                let s = self
                    .state
                    .structs
                    .get(&n)
                    .ok_or_else(|| err("unknown struct"))?;
                if s.is_rc {
                    return Err(err(
                        "legacy struct(rc) construction is unavailable; use explicit Rc",
                    ));
                }
                if fields.len() != s.fields.len() {
                    return Err(err("struct fields mismatch"));
                }
                let mut seen = HashSet::new();
                for f in fields {
                    if !seen.insert(&f.name) {
                        return Err(err("duplicate field"));
                    }
                    let field = s
                        .fields
                        .iter()
                        .find(|x| x.name == f.name)
                        .ok_or_else(|| err("unknown field"))?;
                    let expected = self.ty(&field.ty)?;
                    let actual = self.expr(&f.value, env)?;
                    self.expect(&actual, &expected)?;
                }
                Ok(Ty::Named(n, vec![]))
            }
            Term::FieldAccess { receiver, field } => {
                let Ty::Named(n, _) = self.expr(receiver, env)? else {
                    return Err(err("projection requires a struct"));
                };
                let s = self
                    .state
                    .structs
                    .get(&n)
                    .ok_or_else(|| err("unknown struct"))?;
                for f in &s.fields {
                    if f.name != *field {
                        self.discard(&self.ty(&f.ty)?)?
                    }
                }
                self.ty(&s
                    .fields
                    .iter()
                    .find(|f| f.name == *field)
                    .ok_or_else(|| err("unknown field"))?
                    .ty)
            }
            Term::Match(m) => {
                let ty = self.expr(&m.scrutinee, env)?;
                let mut branches = vec![];
                let mut covered = HashSet::new();
                let mut total = false;
                for arm in &m.arms {
                    let mut b = env.clone();
                    self.pattern(&arm.pattern, &ty, &mut b)?;
                    match &arm.pattern {
                        Pattern::Constructor { path, .. } => {
                            covered.insert(name(&Term::Path(path.clone())).unwrap());
                        }
                        _ => total = true,
                    }
                    let t = self.expr(&arm.result, &mut b)?;
                    if t != Ty::Never {
                        self.no_live(&b, env)?;
                        branches.push((b, t));
                    }
                }
                if !total {
                    let Ty::Named(n, _) = &ty else {
                        return Err(err("nonexhaustive match"));
                    };
                    if self
                        .state
                        .constructors
                        .iter()
                        .any(|(key, c)| c.type_name == *n && !covered.contains(key))
                    {
                        return Err(err("nonexhaustive match loses owner"));
                    }
                }
                let Some((first, result)) = branches.first() else {
                    return Ok(Ty::Never);
                };
                for (other, t) in &branches {
                    self.expect(t, result)?;
                    let mut e = env.clone();
                    self.merge(&mut e, first, other)?
                }
                for (n, b) in env.iter_mut() {
                    b.moved = first[n].moved.clone();
                }
                Ok(result.clone())
            }
            _ => Err(err(
                "references, strings, proof captures and methods are unavailable in owned units",
            )),
        }
    }
    fn pattern(&self, p: &Pattern, t: &Ty, env: &mut Env) -> Result<()> {
        match p {
            Pattern::Wildcard => self.discard(t),
            Pattern::Bind(n) => self.bind(&BindingPattern::Name(n.clone()), t.clone(), env),
            Pattern::Constructor { path, subpatterns } => {
                let key = name(&Term::Path(path.clone())).unwrap();
                let c = self
                    .state
                    .constructors
                    .get(&key)
                    .ok_or_else(|| err("unknown constructor"))?;
                let Ty::Named(n, args) = t else {
                    return Err(err("constructor type mismatch"));
                };
                if *n != c.type_name || subpatterns.len() != c.parameters.len() {
                    return Err(err("constructor pattern mismatch"));
                }
                let mut subst = HashMap::new();
                let mut types = args.iter();
                for (p, param) in subpatterns.iter().zip(&c.parameters) {
                    let ty = self.ty(&param.ty)?;
                    if ty == Ty::Type {
                        if let Some(n) = &param.name {
                            subst.insert(
                                n.clone(),
                                types
                                    .next()
                                    .ok_or_else(|| err("missing type argument"))?
                                    .clone(),
                            );
                        }
                        self.pattern(p, &Ty::Type, env)?;
                    } else {
                        self.pattern(p, &substitute(&ty, &subst), env)?
                    }
                }
                Ok(())
            }
        }
    }
    fn call(&mut self, n: &str, args: &[Term], env: &mut Env) -> Result<Ty> {
        if let Some(f) = self.state.statement_functions.get(n) {
            if args.len() != f.parameters.len() {
                return Err(err("function argument count mismatch"));
            }
            if f.effect.as_deref() == Some("PTX") && !self.ptx {
                return Err(err("PTX helper cannot be called on host"));
            }
            if f.effect.as_deref() == Some("IO") && !self.io {
                return Err(err("IO argument/call in a value function"));
            }
            let mut subst = HashMap::new();
            for (p, a) in f.parameters.iter().zip(args) {
                let expected = substitute(&self.ty(&p.ty)?, &subst);
                if expected == Ty::Type {
                    subst.insert(p.name.clone(), self.ty(a)?);
                } else {
                    let actual = self.expr(a, env)?;
                    self.expect(&actual, &expected)?
                }
            }
            for parameter in self.signature_constraints(f)? {
                let t = subst
                    .get(&parameter)
                    .ok_or_else(|| err("missing scalar element type argument"))?;
                if !matches!(t,Ty::Scalar(n) if matches!(n.as_str(),"i32"|"i64"|"f32"|"u8"))
                    && !matches!(t,Ty::Named(n,_) if self.scalar_parameters.contains(n))
                {
                    return Err(err("array element type argument must be i32/i64/f32/u8"));
                }
            }
            return Ok(substitute(&self.ty(&f.result_ty)?, &subst));
        }
        if let Some(c) = self.state.constructors.get(n) {
            if c.is_rc {
                return Err(err(
                    "legacy type(rc) construction is unavailable; use explicit Rc",
                ));
            }
            if args.len() != c.parameters.len() {
                return Err(err("constructor arity"));
            }
            let mut subst = HashMap::new();
            let mut types = vec![];
            for (p, a) in c.parameters.iter().zip(args) {
                let ty = substitute(&self.ty(&p.ty)?, &subst);
                if ty == Ty::Type {
                    let t = self.ty(a)?;
                    types.push(t.clone());
                    if let Some(n) = &p.name {
                        subst.insert(n.clone(), t);
                    }
                } else {
                    let actual = self.expr(a, env)?;
                    self.expect(&actual, &ty)?
                }
            }
            return Ok(Ty::Named(c.type_name.clone(), types));
        }
        let id = self.state.resolve_builtin_alias(n);
        if matches!(
            id,
            "array_new"
                | "arrayvl_new"
                | "array_get"
                | "array_set"
                | "array_len"
                | "array_clone"
                | "array_free"
                | "arrayvl_resize"
        ) && args
            .iter()
            .any(|a| super::term_uses_io_builtin(a, self.state, &mut HashSet::new()))
        {
            return Err(err(
                "evaluate IO arguments in an explicit IO binding before owned memory operations",
            ));
        }

        if matches!(id, "rc_new" | "rc_share" | "rc_read" | "rc_release")
            || id.starts_with("rc_read:")
        {
            let typed_read = id.strip_prefix("rc_read:");
            let (payload, value) = if let Some(n) = typed_read {
                if args.len() != 1 {
                    return Err(err("typed RC read arity"));
                }
                (Ty::Named(n.into(), vec![]), &args[0])
            } else {
                if args.len() != 2 {
                    return Err(err("RC builtin requires a payload type and value"));
                }
                (self.ty(&args[0])?, &args[1])
            };
            self.rc_payload(&payload, &mut HashSet::new())?;
            let handle = Ty::Named("Rc".into(), vec![payload.clone()]);
            let actual = self.expr(value, env)?;
            self.expect(&actual, if id == "rc_new" { &payload } else { &handle })?;
            return Ok(match id {
                "rc_new" => handle,
                "rc_share" => Ty::Tuple(vec![handle.clone(), handle]),
                "rc_release" => Ty::Unit,
                _ => {
                    if typed_read.is_none() && self.linear(&payload) {
                        return Err(err(
                            "rc_read requires a copyable payload; use its type-specific read",
                        ));
                    }
                    Ty::Tuple(vec![handle, payload])
                }
            });
        }
        if matches!(id, "static_bytes_len" | "static_bytes_get") {
            if args.len() != if id == "static_bytes_len" { 1 } else { 2 } {
                return Err(err("static bytes builtin arity"));
            }
            let source = self.expr(&args[0], env)?;
            self.expect(&source, &scalar("StaticBytes"))?;
            if id == "static_bytes_get" {
                let index = self.expr(&args[1], env)?;
                self.expect(&index, &scalar("i32"))?;
                return Ok(scalar("u8"));
            }
            return Ok(scalar("i32"));
        }
        if matches!(id, "array_new" | "arrayvl_new") {
            if args.len() != 2 {
                return Err(err("new expects element and length"));
            }
            let e = name(&args[0]).ok_or_else(|| err("invalid element type"))?;
            let e = self.state.resolve_builtin_alias(&e).to_owned();
            if !matches!(e.as_str(), "i32" | "i64" | "f32" | "u8")
                && !self.scalar_parameters.contains(&e)
            {
                return Err(err("element must be i32/i64/f32/u8"));
            }
            let len = self.expr(&args[1], env)?;
            self.expect(&len, &scalar("i32"))?;
            self.nonnegative(&args[1])?;
            return Ok(Ty::Array(
                e,
                if id == "array_new" {
                    Some(self.length(&args[1])?)
                } else {
                    None
                },
            ));
        }
        if matches!(
            id,
            "array_get"
                | "array_set"
                | "array_len"
                | "array_clone"
                | "array_free"
                | "arrayvl_resize"
        ) {
            let arity = match id {
                "array_set" => 3,
                "array_get" | "arrayvl_resize" => 2,
                _ => 1,
            };
            if args.len() != arity {
                return Err(err("array builtin arity"));
            }
            let owner = self.expr(&args[0], env)?;
            let Ty::Array(e, len) = &owner else {
                return Err(err("array builtin requires owner"));
            };
            match id {
                "array_get" | "array_set" => {
                    let i = self.expr(&args[1], env)?;
                    if i != scalar("i32") && i != scalar("i64") {
                        return Err(err("index must be i32/i64"));
                    }
                    let index = super::lower_i64_expr(&args[1], self.state)
                        .ok()
                        .and_then(|v| match v {
                            crate::ir::I64Expr::Literal(n) => Some(n),
                            _ => None,
                        })
                        .or_else(|| {
                            super::lower_i32_expr(&args[1], self.state)
                                .ok()
                                .and_then(|v| match v {
                                    crate::ir::I32Expr::Literal(n) => Some(n as i64),
                                    _ => None,
                                })
                        });
                    if index.is_some_and(|i| i < 0 || len.is_some_and(|n| i >= n as i64)) {
                        return Err(err("index is statically out of bounds"));
                    }
                    if id == "array_set" {
                        let t = self.expr(&args[2], env)?;
                        self.expect(&t, &self.element(e))?;
                        return Ok(owner);
                    }
                    return Ok(Ty::Tuple(vec![owner.clone(), self.element(e)]));
                }
                "array_len" => return Ok(Ty::Tuple(vec![owner, scalar("i32")])),
                "array_clone" => return Ok(Ty::Tuple(vec![owner.clone(), owner])),
                "array_free" => return Ok(Ty::Unit),
                "arrayvl_resize" => {
                    if len.is_some() {
                        return Err(err("resize requires ArrayVL"));
                    }
                    let t = self.expr(&args[1], env)?;
                    self.expect(&t, &scalar("i32"))?;
                    self.nonnegative(&args[1])?;
                    return Ok(owner);
                }
                _ => unreachable!(),
            }
        }
        if matches!(id, "bool_not" | "bool_and" | "bool_or") {
            let expected = if id == "bool_not" { 1 } else { 2 };
            if args.len() != expected {
                return Err(err("boolean builtin arity"));
            }
            let first = self.expr(&args[0], env)?;
            self.expect(&first, &scalar("bool"))?;
            if args.len() == 2 {
                let before = env.clone();
                let mut evaluated = env.clone();
                let second = self.expr(&args[1], &mut evaluated)?;
                self.expect(&second, &scalar("bool"))?;
                self.merge(env, &before, &evaluated)?;
            }
            return Ok(scalar("bool"));
        }
        if let Some(p) = scalar_primitive(id) {
            if args.len() != p.arity() {
                return Err(err("scalar builtin arity"));
            }
            let (input, output) = match p {
                ScalarPrimitive::Binary { ty, .. } | ScalarPrimitive::Unary { ty, .. } => {
                    (scalar_ty(ty), scalar_ty(ty))
                }
                ScalarPrimitive::Comparison { ty, .. } => (scalar_ty(ty), scalar("bool")),
                ScalarPrimitive::Conversion { source, dest } => {
                    (scalar_ty(source), scalar_ty(dest))
                }
            };
            for a in args {
                let t = self.expr(a, env)?;
                self.expect(&t, &input)?
            }
            return Ok(output);
        }
        if matches!(id, "device_get" | "device_set") {
            if !self.ptx || args.len() != if id == "device_get" { 2 } else { 3 } {
                return Err(err(
                    "device access requires PTX, view, index and optional value",
                ));
            }
            let owner = self.expr(&args[0], env)?;
            let Ty::Named(n, types) = &owner else {
                return Err(err("device access requires view"));
            };
            if n != "DeviceView" || types.len() != 1 {
                return Err(err("device access requires view"));
            }
            let index = self.expr(&args[1], env)?;
            self.expect(&index, &scalar("i32"))?;
            if id == "device_set" {
                let value = self.expr(&args[2], env)?;
                self.expect(&value, &types[0])?;
                return Ok(owner);
            }
            return Ok(Ty::Tuple(vec![owner.clone(), types[0].clone()]));
        }
        if id.starts_with("IO::cu_")
            || matches!(
                id,
                "IO::arrayvlptx_new"
                    | "IO::arrayvl_to_ptx"
                    | "IO::arrayvl_from_ptx"
                    | "IO::device_free"
            )
        {
            if !self.io {
                return Err(err("CUDA requires IO"));
            }
            if id == "IO::arrayvlptx_new" {
                if args.len() != 2 {
                    return Err(err("device allocation requires element and length"));
                }
                let e = self.ty(&args[0])?;
                let t = Ty::Named("ArrayVLPTX".into(), vec![e]);
                self.valid_type(&t, &HashSet::new())?;
                let len = self.expr(&args[1], env)?;
                self.expect(&len, &scalar("i32"))?;
                return Ok(Ty::Tuple(vec![scalar("i32"), t]));
            }
            let ts = args
                .iter()
                .map(|a| self.expr(a, env))
                .collect::<Result<Vec<_>>>()?;
            let contract = match id {
                "IO::cu_init" => (vec![scalar("i32")], scalar("i32")),
                "IO::cu_device_get" => (
                    vec![scalar("i32")],
                    Ty::Tuple(vec![scalar("i32"), scalar("i32")]),
                ),
                "IO::cu_ctx_create_v2" => (
                    vec![scalar("i32"), scalar("i32")],
                    Ty::Tuple(vec![scalar("i32"), scalar("i64")]),
                ),
                "IO::cu_module_load_data" => (
                    vec![scalar("StaticBytes")],
                    Ty::Tuple(vec![scalar("i32"), scalar("i64")]),
                ),
                "IO::cu_module_get_function" => (
                    vec![scalar("i64"), scalar("StaticBytes")],
                    Ty::Tuple(vec![scalar("i32"), scalar("i64")]),
                ),
                "IO::cu_ctx_synchronize" => (vec![], scalar("i32")),
                "IO::device_free" => {
                    if !matches!(ts.as_slice(), [Ty::Named(n, _)] if n == "ArrayVLPTX") {
                        return Err(err("device_free requires device owner"));
                    }
                    return Ok(Ty::Unit);
                }
                "IO::arrayvl_to_ptx" | "IO::arrayvl_from_ptx" => {
                    if ts.len() != 3 {
                        return Err(err("transfer requires two owners and length"));
                    }
                    let (host, device) = if id == "IO::arrayvl_to_ptx" {
                        (&ts[0], &ts[1])
                    } else {
                        (&ts[1], &ts[0])
                    };
                    let Ty::Array(e, _) = host else {
                        return Err(err("transfer host owner"));
                    };
                    self.expect(device, &Ty::Named("ArrayVLPTX".into(), vec![scalar(e)]))?;
                    self.expect(&ts[2], &scalar("i32"))?;
                    return Ok(Ty::Tuple(vec![ts[0].clone(), ts[1].clone(), scalar("i32")]));
                }
                "IO::cu_launch_kernel" => {
                    if ts.len() != 8 || !matches!(&ts[1], Ty::Named(n, _) if n == "ArrayVLPTX") {
                        return Err(err(
                            "launch requires function, device owner, grid xyz and block xyz",
                        ));
                    }
                    self.expect(&ts[0], &scalar("i64"))?;
                    for t in &ts[2..] {
                        self.expect(t, &scalar("i32"))?;
                    }
                    return Ok(Ty::Tuple(vec![ts[1].clone(), scalar("i32")]));
                }
                _ => return Err(err("unsupported owned CUDA operation")),
            };
            self.expect(&Ty::Tuple(ts), &Ty::Tuple(contract.0))?;
            return Ok(contract.1);
        }
        if id == "file_descriptor_code" {
            if args.len() != 1 {
                return Err(err("file_descriptor_code arity"));
            }
            let fd = self.expr(&args[0], env)?;
            self.expect(&fd, &scalar("FileDescriptor"))?;
            return Ok(scalar("i32"));
        }
        if id == "IO::arg" {
            if !self.io || args.len() != 1 {
                return Err(err("arg requires IO and index"));
            }
            let index = self.expr(&args[0], env)?;
            self.expect(&index, &scalar("i32"))?;
            return Ok(Ty::Named("String".into(), vec![]));
        }
        if id == "IO::sys_open" {
            if !self.io || args.len() != 3 {
                return Err(err("open requires IO and path, flags, mode"));
            }
            let path = self.expr(&args[0], env)?;
            self.expect(&path, &Ty::Named("PathBuf".into(), vec![]))?;
            for a in &args[1..] {
                let t = self.expr(a, env)?;
                self.expect(&t, &scalar("i32"))?;
            }
            return Ok(Ty::Tuple(vec![path, scalar("FileDescriptor")]));
        }
        if id == "IO::panic" {
            if !self.io || args.len() != 1 {
                return Err(err("panic requires IO and message"));
            }
            let msg = self.expr(&args[0], env)?;
            if msg != scalar("StaticBytes") && msg != Ty::Named("String".into(), vec![]) {
                return Err(err("panic requires StaticBytes or String"));
            }
            return Ok(Ty::Never);
        }
        if matches!(id, "IO::sys_read" | "IO::sys_write") {
            if !self.io || args.len() != 3 {
                return Err(err("byte IO requires IO and fd, buffer, length"));
            }
            let fd = self.expr(&args[0], env)?;
            self.expect(&fd, &scalar("FileDescriptor"))?;
            let owner = self.expr(&args[1], env)?;
            if !matches!(&owner, Ty::Array(e, _) if e == "u8")
                && !(id == "IO::sys_write" && owner == scalar("StaticBytes"))
            {
                return Err(err(
                    "byte IO requires an owned u8 array (or StaticBytes for write)",
                ));
            }
            let len = self.expr(&args[2], env)?;
            self.expect(&len, &scalar("i32"))?;
            return Ok(if owner == scalar("StaticBytes") {
                scalar("i32")
            } else {
                Ty::Tuple(vec![owner, scalar("i32")])
            });
        }
        if id == "IO::sys_close" {
            if !self.io || args.len() != 1 {
                return Err(err("close requires IO and fd"));
            }
            let fd = self.expr(&args[0], env)?;
            self.expect(&fd, &scalar("FileDescriptor"))?;
            return Ok(Ty::Unit);
        }
        if id == "IO::sys_exit" {
            if !self.io || args.len() != 1 {
                return Err(err("sys_exit requires IO and one argument"));
            }
            let t = self.expr(&args[0], env)?;
            self.expect(&t, &scalar("i32"))?;
            return Ok(Ty::Never);
        }
        Err(err(format!(
            "builtin `{id}` unavailable in owned unit; legacy IO/reference bridges are forbidden"
        )))
    }
}
fn substitute(t: &Ty, s: &HashMap<String, Ty>) -> Ty {
    match t {
        Ty::Named(n, a) if a.is_empty() => s.get(n).cloned().unwrap_or_else(|| t.clone()),
        Ty::Named(n, a) => Ty::Named(n.clone(), a.iter().map(|t| substitute(t, s)).collect()),
        Ty::Tuple(ts) => Ty::Tuple(ts.iter().map(|t| substitute(t, s)).collect()),
        Ty::Array(e, n) => Ty::Array(
            match s.get(e) {
                Some(Ty::Scalar(s)) => s.clone(),
                _ => e.clone(),
            },
            *n,
        ),
        _ => t.clone(),
    }
}
pub(super) fn check(state: &LoweringState) -> Result<()> {
    fn contains_view(t: &Term, state: &LoweringState) -> bool {
        match super::ungroup(t) {
            Term::Path(_) => {
                name(t).is_some_and(|n| state.resolve_builtin_alias(&n) == "DeviceView")
            }
            Term::Application { callee, arguments } => {
                contains_view(callee, state) || arguments.iter().any(|t| contains_view(t, state))
            }
            Term::Tuple(ts) => ts.iter().any(|t| contains_view(t, state)),
            _ => false,
        }
    }
    if state
        .structs
        .values()
        .any(|s| s.fields.iter().any(|f| contains_view(&f.ty, state)))
        || state.constructors.values().any(|c| {
            matches!(c.type_name.as_str(), "DeviceView" | "ArrayVLPTX")
                || c.parameters.iter().any(|p| contains_view(&p.ty, state))
        })
    {
        return Err(err(
            "DeviceView cannot be constructed or stored in user aggregates",
        ));
    }

    let mut fs = state.statement_functions.iter().collect::<Vec<_>>();
    fs.sort_by_key(|(n, _)| *n);
    for (n, f) in fs {
        let mut c = Checker {
            state,
            function: n.clone(),
            position: 0,
            location: None,
            loops: vec![],
            io: f.effect.as_deref() == Some("IO"),
            ptx: f.effect.as_deref() == Some("PTX"),
            scalar_parameters: HashSet::new(),
        };
        c.scalar_parameters = c.signature_constraints(f)?;
        let parameters = f
            .parameters
            .iter()
            .filter(|p| c.ty(&p.ty).is_ok_and(|t| t == Ty::Type))
            .map(|p| p.name.clone())
            .collect::<HashSet<_>>();
        for t in f
            .parameters
            .iter()
            .map(|p| &p.ty)
            .chain(std::iter::once(&f.result_ty))
        {
            c.valid_type(&c.ty(t)?, &parameters)?;
        }
        let mut env = Env::new();
        for p in &f.parameters {
            let ty = c.ty(&p.ty)?;
            c.bind(&BindingPattern::Name(p.name.clone()), ty, &mut env)?
        }
        let t = c.block(&f.body, &mut env)?;
        c.expect(&t, &c.ty(&f.result_ty)?)?;
        if t != Ty::Never {
            c.no_live(&env, &Env::new())?
        }
    }
    Ok(())
}

pub(super) fn linear_type(t: &Term, state: &LoweringState) -> Result<bool> {
    let c = Checker {
        state,
        function: String::new(),
        position: 0,
        location: None,
        loops: vec![],
        io: false,
        ptx: false,
        scalar_parameters: HashSet::new(),
    };
    Ok(c.linear(&c.ty(t)?))
}
