//! Static metadata provenance for checked Copy bindings. This analysis never
//! evaluates runtime scalar expressions, traps, allocation or IO statements.
use super::*;
use std::sync::Arc;
mod equations;
mod loops;
use super::super::return_provenance::StorageEvidence;
use equations::Evaluation;

// Blocks and calls inherit frontend bindings and write only their own names.
#[derive(Default)]
struct Values<'a> {
    parent: Option<&'a Values<'a>>,
    bindings: BTreeMap<String, FrontendValue>,
}

impl Values<'_> {
    fn from_bindings(env: &Env) -> Self {
        Self {
            parent: None,
            bindings: env
                .iter()
                .map(|(name, binding)| (name.clone(), binding.frontend.clone()))
                .collect(),
        }
    }

    fn child(&self) -> Values<'_> {
        Values {
            parent: Some(self),
            bindings: BTreeMap::new(),
        }
    }

    fn get(&self, name: &str) -> Option<&FrontendValue> {
        self.bindings
            .get(name)
            .or_else(|| self.parent.and_then(|parent| parent.get(name)))
    }

    fn type_substitutions(&self) -> HashMap<String, Ty> {
        let mut seen = HashSet::new();
        let mut types = HashMap::new();
        let mut scope = Some(self);
        while let Some(current) = scope {
            for (name, value) in &current.bindings {
                if seen.insert(name.as_str())
                    && let FrontendValue::Type(ty) = value
                {
                    types.insert(name.clone(), ty.clone());
                }
            }
            scope = current.parent;
        }
        types
    }
}

impl Checker<'_> {
    /// Bound symbolic nodes by declared finite fields. A recursive nominal
    /// boundary never creates an additional path or a new owner capability.
    pub(super) fn constrain_frontend(
        &self,
        value: FrontendValue,
        ty: &Ty,
        active: &mut HashSet<Ty>,
    ) -> FrontendValue {
        use FrontendValue as V;
        if !active.insert(ty.clone()) {
            return V::Unknown;
        }
        let result = match (value, ty) {
            (V::Bottom, _) => V::Bottom,
            (v @ V::Type(_), Ty::Type | Ty::Kind(_)) => v,
            (V::Array(proof), Ty::Array(element, _)) => V::Array(match proof {
                StorageEvidence::Known(value) => StorageEvidence::Known(Box::new(
                    self.constrain_frontend(*value, element, active),
                )),
                other => other,
            }),
            (V::Tuple(fields), Ty::Tuple(types)) if fields.len() == types.len() => V::Tuple(
                fields
                    .into_iter()
                    .zip(types)
                    .map(|(v, t)| self.constrain_frontend(v, t, active))
                    .collect(),
            ),
            (V::Rc(value), Ty::Named(n, args)) if n == "Rc" && args.len() == 1 => {
                V::Rc(Box::new(self.constrain_frontend(*value, &args[0], active)))
            }
            (V::Struct(mut values), Ty::Named(n, _)) if self.state.structs.contains_key(n) => {
                V::Struct(
                    self.state.structs[n]
                        .fields
                        .iter()
                        .map(|f| {
                            let value = values.remove(&f.name).unwrap_or_default();
                            let value = self
                                .ty(&f.ty)
                                .map(|ty| self.constrain_frontend(value, &ty, active))
                                .unwrap_or_default();
                            (f.name.clone(), value)
                        })
                        .collect(),
                )
            }
            (V::Variants(variants), Ty::Named(n, arguments)) => V::Variants(
                Arc::unwrap_or_clone(variants)
                    .into_iter()
                    .filter_map(|(tag, values)| {
                        let constructor = self
                            .state
                            .constructors
                            .get(&tag)
                            .filter(|c| &c.type_name == n)?;
                        if values.len() != constructor.parameters.len() {
                            return None;
                        }
                        Some((tag, {
                            let mut arguments = arguments.iter();
                            let mut substitutions = HashMap::new();
                            values
                                .into_iter()
                                .zip(&constructor.parameters)
                                .map(|(v, p)| {
                                    if super::super::source_syntax::is_frontend_type_parameter(
                                        &p.ty,
                                    ) {
                                        let Some(ty) = arguments.next() else {
                                            return V::Unknown;
                                        };
                                        if let Some(name) = &p.name {
                                            substitutions.insert(name.clone(), ty.clone());
                                        }
                                        V::Type(ty.clone())
                                    } else {
                                        self.ty(&p.ty)
                                            .map(|ty| {
                                                self.constrain_frontend(
                                                    v,
                                                    &super::substitute(&ty, &substitutions),
                                                    active,
                                                )
                                            })
                                            .unwrap_or_default()
                                    }
                                })
                                .collect()
                        }))
                    })
                    .collect::<BTreeMap<_, _>>()
                    .into(),
            ),
            _ => V::Unknown,
        };
        active.remove(ty);
        result
    }
    pub(super) fn dependent_signature(
        &self,
        name: &str,
        function: &super::super::declarations::StatementFunction,
    ) -> Result<Vec<(String, usize, Vec<String>)>> {
        let dependencies = super::super::source_types::dependent_parameters(function);
        for (key, index, fields) in &dependencies {
            fn contains(ty: &Ty, key: &str) -> bool {
                match ty {
                    Ty::Named(n, args) => n == key || args.iter().any(|ty| contains(ty, key)),
                    Ty::Tuple(fields) => fields.iter().any(|ty| contains(ty, key)),
                    Ty::Array(ty, _) => contains(ty, key),
                    _ => false,
                }
            }
            for (position, p) in function.parameters.iter().enumerate() {
                if contains(&self.annotation_ty_in(&p.ty, name)?, key) && *index >= position {
                    return Err(err("dependent field type requires an earlier parameter"));
                }
            }
            let parameter = function
                .parameters
                .get(*index)
                .ok_or_else(|| err("dependent type must refer to a function parameter"))?;
            let mut ty = self.annotation_ty_in(&parameter.ty, name)?;
            if self.linear(&ty) {
                return Err(err("dependent type field requires a Copy parameter"));
            }
            for field in fields {
                let Ty::Named(name, _) = ty else {
                    return Err(err("dependent type field requires a struct"));
                };
                self.member(&name, field)?;
                let declaration = self
                    .state
                    .structs
                    .get(&name)
                    .ok_or_else(|| err("dependent type field requires a struct"))?;
                let field = declaration
                    .fields
                    .iter()
                    .find(|f| &f.name == field)
                    .ok_or_else(|| err("unknown dependent type field"))?;
                ty = self.member_ty(&field.ty, &name, None)?;
            }
            if ty != Ty::Type {
                return Err(err("dependent type field must have Type kind"));
            }
        }
        Ok(dependencies)
    }
    pub(super) fn frontend_projection(
        mut value: FrontendValue,
        fields: &[String],
    ) -> FrontendValue {
        for field in fields {
            value = match value {
                FrontendValue::Struct(values) => values.get(field).cloned().unwrap_or_default(),
                _ => FrontendValue::Unknown,
            };
        }
        value
    }
    pub(super) fn set_frontend_projection(value: &mut FrontendValue, fields: &[String], ty: Ty) {
        let Some((first, rest)) = fields.split_first() else {
            *value = FrontendValue::Type(ty);
            return;
        };
        if !matches!(value, FrontendValue::Struct(_)) {
            *value = FrontendValue::Struct(BTreeMap::new());
        }
        let FrontendValue::Struct(values) = value else {
            unreachable!()
        };
        Self::set_frontend_projection(values.entry(first.clone()).or_default(), rest, ty);
    }
    pub(super) fn needs_metadata(&self, ty: &Ty, active: &mut HashSet<String>) -> bool {
        match ty {
            Ty::Type | Ty::Kind(_) => true,
            Ty::Array(element, _) => self.needs_metadata(element, active),
            Ty::Tuple(fields) => fields.iter().any(|t| self.needs_metadata(t, active)),
            Ty::Named(name, arguments) if name == "Rc" && arguments.len() == 1 => {
                self.needs_metadata(&arguments[0], active)
            }
            Ty::Named(name, _) if active.insert(name.clone()) => {
                let result = self.state.structs.get(name).is_some_and(|s| {
                    s.fields.iter().any(|f| {
                        self.ty(&f.ty)
                            .is_ok_and(|ty| self.needs_metadata(&ty, active))
                    })
                }) || self
                    .state
                    .constructors
                    .values()
                    .filter(|c| &c.type_name == name)
                    .any(|c| {
                        c.parameters.iter().any(|p| {
                            self.ty(&p.ty)
                                .is_ok_and(|ty| self.needs_metadata(&ty, active))
                        })
                    });
                active.remove(name);
                result
            }
            _ => false,
        }
    }
    pub(super) fn binding_frontend_value(&self, term: &Term, ty: &Ty, env: &Env) -> FrontendValue {
        if !self.needs_metadata(ty, &mut HashSet::new()) {
            return FrontendValue::Unknown;
        }
        self.frontend_value(term, env)
    }
    pub(super) fn initializer_frontend(&self, name: &str) -> FrontendValue {
        let Some(function) = self
            .state
            .statement_functions
            .get(name)
            .filter(|f| f.parameters.is_empty())
        else {
            return FrontendValue::Unknown;
        };
        let mut evaluation = Evaluation::default();
        let scope = Values {
            bindings: self.state.frontend_snapshot.cloned().unwrap_or_default(),
            ..Values::default()
        };
        let value = loop {
            evaluation.begin_pass();
            let value = self.frontend_call(name, &[], &scope, &mut evaluation);
            if !evaluation.changed {
                break value;
            }
        };
        self.ty(&function.result_ty)
            .map(|ty| self.constrain_frontend(value, &ty, &mut HashSet::new()))
            .unwrap_or_default()
    }
    pub(super) fn frontend_value(&self, term: &Term, env: &Env) -> FrontendValue {
        let values = Values::from_bindings(env);
        let mut evaluation = Evaluation::default();
        loop {
            evaluation.begin_pass();
            let value = self.frontend_term(term, &values, &mut evaluation);
            if !evaluation.changed {
                return value;
            }
        }
    }
    fn frontend_term(
        &self,
        term: &Term,
        env: &Values<'_>,
        active: &mut Evaluation,
    ) -> FrontendValue {
        use FrontendValue as V;
        if super::super::source_syntax::is_type_universe_annotation(super::super::ungroup(term)) {
            return self.ty(term).map(V::Type).unwrap_or_default();
        }
        match super::super::ungroup(term) {
            Term::Path(_) => {
                let n = name(term).unwrap();
                env.get(&n)
                    .or_else(|| {
                        self.state
                            .frontend_snapshot
                            .and_then(|snapshot| snapshot.get(&n))
                    })
                    .cloned()
                    .unwrap_or_else(|| {
                        if self.state.statement_functions.contains_key(&n)
                            || self.state.constructors.contains_key(&n)
                        {
                            self.frontend_call(&n, &[], env, active)
                        } else {
                            if let Some((_, types)) = self.state.traits
                                && let Some(identity) = types.type_constructor(&n)
                            {
                                return V::Type(Ty::Constructor(identity));
                            }
                            if matches!(self.state.resolve_builtin_alias(&n), "Rc" | "LeakBox") {
                                return V::Type(Ty::Constructor(
                                    if self.state.resolve_builtin_alias(&n) == "Rc" {
                                        TypeConstructor::Rc
                                    } else {
                                        TypeConstructor::LeakBox
                                    },
                                ));
                            }
                            self.ty(term).map(V::Type).unwrap_or_default()
                        }
                    })
            }
            Term::Tuple(fields) => V::Tuple(
                fields
                    .iter()
                    .map(|t| self.frontend_term(t, env, active))
                    .collect(),
            ),
            Term::StructLiteral { fields, .. } => V::Struct(
                fields
                    .iter()
                    .map(|field| {
                        (
                            field.name.clone(),
                            self.frontend_term(&field.value, env, active),
                        )
                    })
                    .collect(),
            ),
            Term::FieldAccess { receiver, field } => {
                match self.frontend_term(receiver, env, active) {
                    V::Struct(fields) => fields.get(field).cloned().unwrap_or_default(),
                    _ => V::Unknown,
                }
            }
            Term::Application { callee, arguments } => name(callee)
                .map(|n| {
                    self.frontend_call(
                        &n,
                        &super::super::normalize_numeric_literal_arguments(arguments),
                        env,
                        active,
                    )
                })
                .unwrap_or_default(),
            Term::Block(block) => self.frontend_block(block, env, active),
            Term::If(branch) => self.frontend_branch(branch, env, active),
            Term::Loop(loop_) => self.frontend_loop(loop_, env, active).1.unwrap_or_default(),
            _ => V::Unknown,
        }
    }
    fn frontend_branch(
        &self,
        branch: &neco_rs_parser::IfStatement,
        env: &Values<'_>,
        active: &mut Evaluation,
    ) -> FrontendValue {
        self.frontend_normal_branch(branch, env, active)
            .unwrap_or_default()
    }
    fn frontend_block(
        &self,
        block: &Block,
        env: &Values<'_>,
        active: &mut Evaluation,
    ) -> FrontendValue {
        self.frontend_normal_block(block, env, active)
            .unwrap_or_default()
    }
    /// Resolve only a static trait target. Ordinary calls keep their existing
    /// metadata interpretation; constructors here require known Type children.
    fn frontend_dispatch_target(
        &self,
        term: &Term,
        env: &Values<'_>,
        active: &mut Evaluation,
    ) -> FrontendValue {
        use FrontendValue as V;
        if let Term::Application { callee, arguments } = super::super::ungroup(term) {
            if let V::Type(Ty::Constructor(constructor)) = self.frontend_term(callee, env, active) {
                let fields = arguments
                    .iter()
                    .map(
                        |argument| match self.frontend_dispatch_target(argument, env, active) {
                            V::Type(ty) => Some(ty),
                            _ => None,
                        },
                    )
                    .collect::<Option<Vec<_>>>();
                return fields
                    .map(|fields| V::Type(Ty::Named(constructor.name().into(), fields)))
                    .unwrap_or_default();
            }
            if let Some(n) = name(callee)
                && env.get(&n).is_none()
                && !self.state.statement_functions.contains_key(&n)
                && self
                    .state
                    .frontend_snapshot
                    .is_none_or(|snapshot| !snapshot.contains_key(&n))
            {
                let builtin = self.state.resolve_builtin_alias(&n);
                if matches!(
                    builtin,
                    "ArrayVL" | "Array" | "OwnedSlots" | "ArrayVLPTX" | "DeviceView" | "SharedView"
                ) {
                    let Some(first) = arguments.first() else {
                        return V::Unknown;
                    };
                    let V::Type(element) = self.frontend_dispatch_target(first, env, active) else {
                        return V::Unknown;
                    };
                    let Ok(shape) = self.ty(term) else {
                        return V::Unknown;
                    };
                    return match shape {
                        Ty::Array(_, len) => V::Type(Ty::Array(Box::new(element), len)),
                        Ty::Named(n, xs) if xs.len() == 1 => V::Type(Ty::Named(n, vec![element])),
                        _ => V::Unknown,
                    };
                }
            }
        }
        self.frontend_term(term, env, active)
    }
    fn frontend_call(
        &self,
        name: &str,
        arguments: &[Term],
        env: &Values<'_>,
        active: &mut Evaluation,
    ) -> FrontendValue {
        if let Some((traits, types)) = self.state.traits
            && traits.abstract_methods.contains_key(name)
        {
            let Some(target) = arguments.first() else {
                return FrontendValue::Unknown;
            };
            let FrontendValue::Type(target) = self.frontend_dispatch_target(target, env, active)
            else {
                return FrontendValue::Unknown;
            };
            let Ok(target) = types.resolve(&target) else {
                return FrontendValue::Unknown;
            };
            let Ok(Some((identity, inferred))) = traits.resolve_call(name, &[target], types) else {
                return FrontendValue::Unknown;
            };
            // Static dispatch adds impl binders before method-local binders.
            // These bindings exist only in this metadata interpretation; they
            // are neither source aliases nor runtime Type operands.
            let mut scoped = env.child();
            let mut mapped = Vec::new();
            for (index, ty) in inferred.iter().enumerate() {
                let Ok(ty) = types.to_source(ty) else {
                    return FrontendValue::Unknown;
                };
                let key = format!("$impl$type${index}");
                scoped.bindings.insert(key.clone(), FrontendValue::Type(ty));
                mapped.push(super::super::traits::source_term(&Ty::Named(key, vec![])));
            }
            mapped.extend_from_slice(&arguments[1..]);
            return self.frontend_call(&identity.name, &mapped, &scoped, active);
        }
        // A normalized function declaration overrides the builtin call identity.
        // RC provenance describes metadata in a payload, not an owner.
        if !self.state.statement_functions.contains_key(name) {
            if let Some(constructor) = self.state.constructors.get(name) {
                if constructor.parameters.len() != arguments.len() {
                    return FrontendValue::Unknown;
                }
                let fields = arguments
                    .iter()
                    .map(|a| self.frontend_term(a, env, active))
                    .collect();
                return FrontendValue::Variants(BTreeMap::from([(name.to_owned(), fields)]).into());
            }
            let builtin = self.state.resolve_builtin_alias(name);
            if matches!(builtin, "array_new" | "arrayvl_new") {
                return FrontendValue::Array(StorageEvidence::Empty);
            }
            if let Some(array) = arguments.first() {
                let input = self.frontend_term(array, env, active);
                if let FrontendValue::Array(proof) = input {
                    let array = FrontendValue::Array(proof.clone());
                    return match builtin {
                        "array_set" if arguments.len() == 3 => {
                            let value = self.frontend_term(&arguments[2], env, active);
                            let value = if value == FrontendValue::Unknown {
                                StorageEvidence::Unknown
                            } else {
                                StorageEvidence::Known(Box::new(value))
                            };
                            FrontendValue::Array(
                                proof.merge(&value, |l, r| Some(Box::new(l.widen(r)))),
                            )
                        }
                        "array_share_get" | "array_get" => FrontendValue::Tuple(vec![
                            array,
                            match proof {
                                StorageEvidence::Known(value) => *value,
                                _ => FrontendValue::Unknown,
                            },
                        ]),
                        "array_share_clone" | "array_clone" => {
                            FrontendValue::Tuple(vec![array.clone(), array])
                        }
                        "array_len" => FrontendValue::Tuple(vec![array, FrontendValue::Unknown]),
                        "arrayvl_resize" | "array_validate_prefix" => array,
                        _ => FrontendValue::Unknown,
                    };
                }
            }
            let rc_position = usize::from(!builtin.starts_with("rc_read:"));
            if (matches!(
                builtin,
                "rc_new" | "rc_read" | "rc_read_shared" | "rc_share"
            ) || builtin.starts_with("rc_read:"))
                && arguments.len() == rc_position + 1
            {
                let value = self.frontend_term(&arguments[rc_position], env, active);
                return match (builtin, value) {
                    ("rc_new", value) => FrontendValue::Rc(Box::new(value)),
                    (read, FrontendValue::Rc(payload))
                        if matches!(read, "rc_read" | "rc_read_shared")
                            || read.starts_with("rc_read:") =>
                    {
                        FrontendValue::Tuple(vec![FrontendValue::Rc(payload.clone()), *payload])
                    }
                    ("rc_share", value @ FrontendValue::Rc(_)) => {
                        FrontendValue::Tuple(vec![value.clone(), value])
                    }
                    _ => FrontendValue::Unknown,
                };
            }
        }
        let Some(function) = self.state.statement_functions.get(name) else {
            return FrontendValue::Unknown;
        };
        if !self
            .ty(&function.result_ty)
            .is_ok_and(|ty| self.needs_metadata(&ty, &mut HashSet::new()))
            || function.parameters.len() != arguments.len()
        {
            return FrontendValue::Unknown;
        }
        // Only metadata shapes are substituted. Scalar/runtime parameters are
        // Unknown, so no runtime input can choose a compile-time Type here.
        let mut scoped = env.child();
        for (parameter, argument) in function.parameters.iter().zip(arguments) {
            let parameter_ty = self.ty(&parameter.ty);
            let value = if parameter_ty
                .as_ref()
                .is_ok_and(|ty| self.needs_metadata(ty, &mut HashSet::new()))
            {
                let value = self.frontend_term(argument, env, active);
                if !matches!(value, FrontendValue::Type(_) | FrontendValue::Bottom)
                    && matches!(parameter_ty, Ok(Ty::Type))
                {
                    let substitutions = env.type_substitutions();
                    self.ty(argument)
                        .map(|ty| FrontendValue::Type(super::substitute(&ty, &substitutions)))
                        .unwrap_or_default()
                } else {
                    value
                }
            } else {
                FrontendValue::Unknown
            };
            let value = parameter_ty
                .as_ref()
                .map(|ty| self.constrain_frontend(value.clone(), ty, &mut HashSet::new()))
                .unwrap_or_default();
            scoped.bindings.insert(parameter.name.clone(), value);
        }
        let values = function
            .parameters
            .iter()
            .map(|p| scoped.bindings[&p.name].clone())
            .collect::<Vec<_>>();
        if values.contains(&FrontendValue::Bottom) {
            return FrontendValue::Bottom;
        }
        let captures = self
            .state
            .capture_names
            .iter()
            .map(|(n, _)| n)
            .chain(
                self.state
                    .frontend_snapshot
                    .into_iter()
                    .flat_map(|s| s.keys()),
            )
            .map(|n| (n.clone(), scoped.get(n).cloned().unwrap_or_default()))
            .collect();
        let Some(id) = active.intern(name, values, captures, arguments) else {
            return FrontendValue::Unknown;
        };
        // Interning has already checked recursive growth, arguments and captures.
        // Shared subcalls in a recursive parser can occur on many paths. Solve
        // each equation once per pass and revisit it after any result widens.
        if active.nodes[id].running || active.nodes[id].evaluated {
            return active.nodes[id].result.clone();
        }
        active.nodes[id].running = true;
        active.stack.push(id);
        active.returns.push(None);
        let normal = self.frontend_normal_block(&function.body, &scoped, active);
        let returned = active.returns.pop().unwrap();
        let value = match (normal, returned) {
            (Some(a), Some(b)) => a.widen(&b),
            (a, b) => a.or(b).unwrap_or(FrontendValue::Bottom),
        };
        let value = self
            .ty(&function.result_ty)
            .map(|ty| self.constrain_frontend(value, &ty, &mut HashSet::new()))
            .unwrap_or_default();
        active.nodes[id].running = false;
        active.nodes[id].evaluated = true;
        assert_eq!(active.stack.pop(), Some(id));
        let next = active.nodes[id].result.widen(&value);
        if next != active.nodes[id].result {
            active.nodes[id].result = next;
            active.changed = true;
        }
        active.nodes[id].result.clone()
    }
    fn frontend_bind(
        pattern: &BindingPattern,
        value: FrontendValue,
        env: &mut BTreeMap<String, FrontendValue>,
    ) {
        match pattern {
            BindingPattern::Name(name) => {
                env.insert(name.clone(), value);
            }
            BindingPattern::Wildcard => (),
            BindingPattern::Tuple(patterns) => {
                let fields = match value {
                    FrontendValue::Tuple(fields) => fields,
                    _ => vec![],
                };
                for (i, pattern) in patterns.iter().enumerate() {
                    Self::frontend_bind(pattern, fields.get(i).cloned().unwrap_or_default(), env);
                }
            }
            BindingPattern::Struct { fields, .. } => {
                let values = match value {
                    FrontendValue::Struct(values) => values,
                    _ => BTreeMap::new(),
                };
                for (name, pattern) in fields {
                    Self::frontend_bind(
                        pattern,
                        values.get(name).cloned().unwrap_or_default(),
                        env,
                    );
                }
            }
        }
    }
    pub(super) fn bind_frontend_value(
        &self,
        pattern: &BindingPattern,
        value: FrontendValue,
        env: &mut Env,
    ) {
        let mut values = BTreeMap::new();
        Self::frontend_bind(pattern, value, &mut values);
        for (name, value) in values {
            if let Some(binding) = env.get_mut(&name) {
                binding.frontend = value;
            }
        }
    }
    pub(super) fn bind_pattern_frontend(
        &self,
        pattern: &Pattern,
        value: FrontendValue,
        env: &mut Env,
    ) {
        match pattern {
            Pattern::Bind(name) => {
                if let Some(binding) = env.get_mut(name) {
                    // A nominal's erased type/kind argument is fixed by its
                    // checked type, independently of an unknown runtime tag.
                    if value != FrontendValue::Unknown
                        || !matches!(binding.ty, Ty::Type | Ty::Kind(_))
                    {
                        binding.frontend = value;
                    }
                }
            }
            Pattern::Tuple(ps) => {
                let vs = match value {
                    FrontendValue::Tuple(vs) => vs,
                    _ => vec![],
                };
                for (i, p) in ps.iter().enumerate() {
                    self.bind_pattern_frontend(p, vs.get(i).cloned().unwrap_or_default(), env);
                }
            }
            Pattern::Struct { fields, .. } => {
                let vs = match value {
                    FrontendValue::Struct(vs) => vs,
                    _ => BTreeMap::new(),
                };
                for (n, p) in fields {
                    self.bind_pattern_frontend(p, vs.get(n).cloned().unwrap_or_default(), env);
                }
            }
            Pattern::Wildcard => (),
            Pattern::Constructor { path, subpatterns } => {
                let key = super::super::simple_path_segments(path).map(|p| p.join("::"));
                let fields = match value {
                    FrontendValue::Variants(variants) => key
                        .and_then(|key| variants.get(&key).cloned())
                        .unwrap_or_default(),
                    _ => vec![],
                };
                for (index, p) in subpatterns.iter().enumerate() {
                    self.bind_pattern_frontend(
                        p,
                        fields.get(index).cloned().unwrap_or_default(),
                        env,
                    );
                }
            }
        }
    }
    pub(super) fn local_annotation(&self, term: &Term, env: &Env) -> Result<Ty> {
        fn resolve(checker: &Checker<'_>, ty: Ty, env: &Env) -> Result<Ty> {
            Ok(match ty {
                Ty::Named(name, args) if name.starts_with("$field:") && args.is_empty() => {
                    let mut path = name.trim_start_matches("$field:").split('.');
                    let root = path
                        .next()
                        .ok_or_else(|| err("local field annotation root"))?;
                    let fields: Vec<_> = path.map(str::to_owned).collect();
                    let binding = env.get(root).ok_or_else(|| {
                        err("local field annotation requires an initialized binding")
                    })?;
                    if checker.linear(&binding.ty) {
                        return Err(err("local field annotation requires a Copy binding"));
                    }
                    let mut current = binding.ty.clone();
                    for field in &fields {
                        let Ty::Named(ref name, _) = current else {
                            return Err(err("local field annotation requires a struct"));
                        };
                        checker.member(name, field)?;
                        let declaration = checker
                            .state
                            .structs
                            .get(name)
                            .ok_or_else(|| err("unknown local field annotation struct"))?;
                        let field = declaration
                            .fields
                            .iter()
                            .find(|f| &f.name == field)
                            .ok_or_else(|| err("unknown local field annotation field"))?;
                        current = checker.member_ty(&field.ty, name, None)?;
                    }
                    let FrontendValue::Type(ty) =
                        Checker::frontend_projection(binding.frontend.clone(), &fields)
                    else {
                        return Err(err("local field annotation requires lexical Type evidence"));
                    };
                    if matches!(ty, Ty::Constructor(_) | Ty::Kind(_)) {
                        return Err(err("local field annotation requires Type kind"));
                    }
                    ty
                }
                Ty::Named(name, args) => Ty::Named(
                    name,
                    args.into_iter()
                        .map(|t| resolve(checker, t, env))
                        .collect::<Result<_>>()?,
                ),
                Ty::Tuple(fields) => Ty::Tuple(
                    fields
                        .into_iter()
                        .map(|t| resolve(checker, t, env))
                        .collect::<Result<_>>()?,
                ),
                Ty::Array(element, n) => Ty::Array(Box::new(resolve(checker, *element, env)?), n),
                other => other,
            })
        }
        let scope = env.iter().map(|(n, b)| (n.clone(), b.ty.clone())).collect();
        let term = self.state.return_graph.annotation(
            term,
            self.state.statement_functions,
            &scope,
            self.state.builtin_aliases,
            &|ty| !self.linear(ty),
        );
        resolve(self, self.annotation_ty(&term)?, env)
    }
    /// A field type argument must be a projection from an initialized Copy
    /// binding. Evaluating an inline call here would skip its runtime effects.
    pub(super) fn value_type_argument(&self, term: &Term, env: &Env) -> Result<Ty> {
        let value = self.unchecked_value_type_argument(term, env)?;
        if !self.ptx {
            if matches!(value, Ty::Type | Ty::Kind(_) | Ty::Constructor(_)) {
                return Err(err("Type argument requires Type[0] kind"));
            }
            self.valid_type(&value, &self.kind_parameters.keys().cloned().collect())?;
        }
        Ok(value)
    }
    fn unchecked_value_type_argument(&self, term: &Term, env: &Env) -> Result<Ty> {
        if self.ptx {
            return self.ty(term);
        }
        match super::super::ungroup(term) {
            Term::Path(_)
                if name(term).is_some_and(|n| env.get(&n).is_some_and(|b| b.ty == Ty::Type)) =>
            {
                match self.frontend_value(term, env) {
                    FrontendValue::Type(ty) => Ok(ty),
                    _ => Err(err(
                        "Type binding requires static frontend value provenance",
                    )),
                }
            }
            Term::FieldAccess { .. } => {
                let mut receiver = term;
                let mut fields = vec![];
                while let Term::FieldAccess {
                    receiver: next,
                    field,
                } = super::super::ungroup(receiver)
                {
                    fields.push(field);
                    receiver = next;
                }
                let binding = name(receiver).and_then(|n| env.get(&n)).ok_or_else(|| {
                    err("field type argument requires an initialized Copy binding")
                })?;
                if self.linear(&binding.ty) {
                    return Err(err("field type argument requires a Copy binding"));
                }
                let mut ty = binding.ty.clone();
                for field in fields.into_iter().rev() {
                    let Ty::Named(ref name, _) = ty else {
                        return Err(err("field type argument requires a struct"));
                    };
                    self.member(name, field)?;
                    let declaration = self
                        .state
                        .structs
                        .get(name)
                        .ok_or_else(|| err("field type argument requires a struct"))?;
                    let declaration = declaration
                        .fields
                        .iter()
                        .find(|f| &f.name == field)
                        .ok_or_else(|| err("unknown field type argument"))?;
                    ty = self.member_ty(&declaration.ty, name, None)?;
                }
                if ty != Ty::Type {
                    return Err(err("field type argument must have Type kind"));
                }
                match self.frontend_value(term, env) {
                    FrontendValue::Type(ty) => Ok(ty),
                    _ => Err(err(
                        "field type argument requires static frontend value provenance",
                    )),
                }
            }
            _ => self.ty(term),
        }
    }
}
