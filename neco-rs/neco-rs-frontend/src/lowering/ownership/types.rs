use super::*;
use crate::lowering::source_types::{TypeParseSite, parse_type, parse_type_reporting};

// Follow only observed syntax children; synthetic and alias-expanded types have no child site.
fn annotation_argument(term: Option<&Term>, index: usize) -> Option<&Term> {
    match crate::lowering::ungroup(term?) {
        Term::Application { arguments, .. } => arguments.get(index),
        _ => None,
    }
}

impl Checker<'_> {
    pub(super) fn parse_annotation(&self, t: &Term) -> Result<Ty> {
        self.parse_type_term(t, Some(&self.function), true)
    }
    pub(super) fn parse_callee_annotation(&self, t: &Term, callee: &str) -> Result<Ty> {
        self.parse_type_term(t, Some(callee), false)
    }
    fn parse_type_term(
        &self,
        t: &Term,
        kind_function: Option<&str>,
        report_builtin: bool,
    ) -> Result<Ty> {
        parse_type_reporting(
            t,
            self.state.builtin_aliases,
            &|error, term, expected, site| match (site, kind_function) {
                (TypeParseSite::Builtin, _) if report_builtin => {
                    self.builtin_type_error(error, Some(term), expected, None)
                }
                (TypeParseSite::KindArrow, Some(function)) => self.function_type_annotation_error(
                    error,
                    function,
                    Some(term),
                    expected,
                    None,
                    "kind annotation rejected here",
                ),
                _ => error,
            },
        )
    }
    // Member terms belong to their declaration even when checked in a
    // different function or package. Keep the caller's original normalization.
    pub(super) fn parse_member_type(
        &self,
        t: &Term,
        nominal: &str,
        constructor: Option<neco_rs_parser::Span>,
    ) -> Result<Ty> {
        let aliases = self.state.builtin_aliases;
        match self.state.traits {
            Some((_, types)) => types.parse_checked_member_type(t, aliases, nominal, constructor),
            None => parse_type(t, aliases),
        }
    }
    pub(super) fn member_ty(
        &self,
        t: &Term,
        nominal: &str,
        constructor: Option<neco_rs_parser::Span>,
    ) -> Result<Ty> {
        self.normalize_parsed_type(self.parse_member_type(t, nominal, constructor))
    }
    pub(super) fn ty(&self, t: &Term) -> Result<Ty> {
        self.normalize_parsed_type(self.parse_type_term(t, None, true))
    }
    pub(super) fn annotation_ty(&self, t: &Term) -> Result<Ty> {
        self.annotation_ty_in(t, &self.function)
    }
    pub(super) fn annotation_ty_in(&self, t: &Term, function: &str) -> Result<Ty> {
        self.normalize_parsed_type(self.parse_type_term(t, Some(function), true))
    }
    fn normalize_parsed_type(&self, parsed: Result<Ty>) -> Result<Ty> {
        match parsed {
            Err(Error::Unsupported(message))
                if message.starts_with("ownership: unsupported owned type ") =>
            {
                Err(err(format!(
                    "{}: {}",
                    self.site(),
                    message.trim_start_matches("ownership: ")
                )))
            }
            Ok(ty) => Ok(self
                .state
                .traits
                .map(|(_, types)| {
                    types.normalize_kinds_with(
                        &ty,
                        &self.kind_parameters.keys().cloned().collect(),
                        &self.kind_parameters,
                    )
                })
                .unwrap_or(ty)),
            result => result,
        }
    }
    pub(super) fn constructor_argument(
        &self,
        term: &Term,
        arity: crate::lowering::source_types::FrontendKind,
        env: &Env,
    ) -> Result<Ty> {
        if let crate::lowering::source_types::FrontendKind::Universe(level) = arity {
            if let Some(binding) = name(term).and_then(|n| env.get(&n)) {
                if binding.ty
                    != Ty::Kind(crate::lowering::source_types::FrontendKind::Universe(level))
                {
                    return Err(self.argument_kind_error(
                        "type argument universe mismatch",
                        term,
                        &Ty::Kind(arity.clone()),
                        &binding.ty,
                    ));
                }
                return match self.frontend_value(term, env) {
                    FrontendValue::Type(value) => Ok(value),
                    _ => Err(err("universe argument requires static frontend evidence")),
                };
            }
            let value = self.ty(term)?;
            let actual = match &value {
                Ty::Type => crate::lowering::source_types::FrontendKind::Universe(1),
                Ty::Kind(crate::lowering::source_types::FrontendKind::Universe(n)) => {
                    crate::lowering::source_types::FrontendKind::successor(*n)?
                }
                _ => return Err(err("type argument universe mismatch")),
            };
            if actual != crate::lowering::source_types::FrontendKind::Universe(level) {
                return Err(self.argument_kind_error(
                    "type argument universe mismatch",
                    term,
                    &Ty::Kind(arity.clone()),
                    &Ty::Kind(actual),
                ));
            }
            return Ok(value);
        }
        if let Some((root, fields)) = crate::lowering::source_types::dependent_path(term) {
            let binding = env
                .get(&root)
                .ok_or_else(|| err("constructor field requires an initialized Copy binding"))?;
            if self.linear(&binding.ty) {
                return Err(err("constructor field requires a Copy binding"));
            }
            let mut ty = binding.ty.clone();
            for field in &fields {
                let Ty::Named(name, _) = ty else {
                    return Err(err("constructor field requires a struct"));
                };
                self.member(&name, field)?;
                let declaration = self
                    .state
                    .structs
                    .get(&name)
                    .ok_or_else(|| err("constructor field requires a struct"))?;
                let field = declaration
                    .fields
                    .iter()
                    .find(|f| &f.name == field)
                    .ok_or_else(|| err("unknown constructor field"))?;
                ty = self.member_ty(&field.ty, &name, None)?;
            }
            if ty != Ty::Kind(arity.clone()) {
                return Err(self.argument_kind_error(
                    "constructor field kind mismatch",
                    term,
                    &Ty::Kind(arity.clone()),
                    &ty,
                ));
            }
            let FrontendValue::Type(value @ Ty::Constructor(_)) = self.frontend_value(term, env)
            else {
                return Err(err(
                    "constructor field requires static frontend value provenance",
                ));
            };
            return Ok(value);
        }
        let key =
            name(term).ok_or_else(|| err("type constructor argument requires a checked path"))?;
        if let Some(binding) = env.get(&key) {
            if binding.ty == Ty::Kind(arity.clone()) {
                if let FrontendValue::Type(value) = self.frontend_value(term, env) {
                    return Ok(value);
                }
                if self.kind_parameters.get(&key) == Some(&arity) {
                    return Ok(Ty::Named(key, vec![]));
                }
                return Err(err(
                    "type constructor binding requires static frontend value provenance",
                ));
            }
            return Err(self.argument_kind_error(
                "type constructor argument is shadowed by a value of a different kind",
                term,
                &Ty::Kind(arity.clone()),
                &binding.ty,
            ));
        }
        if self.state.statement_functions.contains_key(&key)
            || self.state.structs.contains_key(&key)
            || self
                .state
                .constructors
                .values()
                .any(|constructor| constructor.type_name == key)
        {
            if !self.state.statement_functions.contains_key(&key)
                && let Some((_, types)) = self.state.traits
                && let Some(identity) = types.type_constructor(&key)
            {
                let actual = self.constructor_kind(&identity)?;
                if actual != arity {
                    return Err(self.argument_kind_error(
                        "type constructor argument kind mismatch",
                        term,
                        &Ty::Kind(arity.clone()),
                        &Ty::Kind(actual),
                    ));
                }
                return Ok(Ty::Constructor(identity));
            }
            return Err(err(
                "type constructor argument requires a builtin type constructor identity",
            ));
        }
        let identity = match self.state.resolve_builtin_alias(&key) {
            "Rc" => TypeConstructor::Rc,
            "LeakBox" => TypeConstructor::LeakBox,
            _ => return Err(err("unsupported type constructor argument")),
        };
        let actual = self.constructor_kind(&identity)?;
        if actual != arity {
            return Err(self.argument_kind_error(
                "type constructor argument kind mismatch",
                term,
                &Ty::Kind(arity),
                &Ty::Kind(actual),
            ));
        }
        Ok(Ty::Constructor(identity))
    }
    pub(super) fn constructor_kind(
        &self,
        identity: &TypeConstructor,
    ) -> Result<crate::lowering::source_types::FrontendKind> {
        if let Some((_, types)) = self.state.traits {
            types.constructor_kind(identity)
        } else if matches!(identity, TypeConstructor::Rc | TypeConstructor::LeakBox) {
            Ok(crate::lowering::source_types::FrontendKind::unary())
        } else {
            Err(err("constructor declaration registry unavailable"))
        }
    }
    pub(super) fn signature_constraints(
        &self,
        function: &str,
        f: &crate::lowering::declarations::StatementFunction,
    ) -> Result<HashSet<String>> {
        fn collect(c: &Checker<'_>, t: &Ty, out: &mut HashSet<String>) -> Result<()> {
            match t {
                Ty::Array(e, _) => {
                    if let Ty::Named(n, args) = e.as_ref()
                        && args.is_empty()
                        && !c.state.structs.contains_key(n)
                    {
                        out.insert(n.clone());
                    }
                    collect(c, e, out)?;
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
                                    .then_some(p.name.as_deref())
                                    .flatten()
                            })
                            .collect::<Vec<_>>();
                        for p in &constructor.parameters {
                            if let Ty::Array(element, _) = c.member_ty(&p.ty, n, constructor.span)?
                                && let Some(index) = generic_names
                                    .iter()
                                    .position(|parameter| matches!(element.as_ref(), Ty::Named(n, args) if args.is_empty() && *parameter == n))
                                && let Some(Ty::Named(argument, parameters)) = ts.get(index)
                                && parameters.is_empty()
                                && !matches!(argument.as_str(), "i32" | "i64" | "u32" | "u64" | "f32" | "u8")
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
            collect(self, &self.annotation_ty_in(t, function)?, &mut out)?
        }
        Ok(out)
    }
    pub(super) fn valid_type(&self, t: &Ty, parameters: &HashSet<String>) -> Result<()> {
        self.valid_type_at(t, parameters, None)
    }
    pub(super) fn valid_type_at(
        &self,
        t: &Ty,
        parameters: &HashSet<String>,
        term: Option<&Term>,
    ) -> Result<()> {
        match t {
            Ty::Scalar(n)
                if self.ptx && matches!(n.as_str(), "FileDescriptor" | "StandardDescriptor") =>
            {
                return Err(self.builtin_annotation_error(
                    "file descriptors are CPU-only and unavailable in PTX",
                    term,
                    "CPU target for file descriptors",
                    Some("PTX target".into()),
                ));
            }
            Ty::Named(n, args) => {
                let declared_kind = self.kind_parameters.get(n).cloned().or_else(|| {
                    let (_, declarations) = self.state.traits?;
                    let constructor = declarations.type_constructor(n)?;
                    declarations.constructor_kind(&constructor).ok()
                });
                if let Some(mut kind) = declared_kind {
                    let declared = kind.clone();
                    for (index, argument) in args.iter().enumerate() {
                        let argument_term = annotation_argument(term, index);
                        let crate::lowering::source_types::FrontendKind::Arrow(domain, result) =
                            kind
                        else {
                            return Err(self.annotation_kind_error(
                                "type parameter application kind/arity mismatch",
                                term,
                                n,
                                Some(format!("{} type arguments", declared.arity())),
                                Some(format!("{} type arguments", args.len())),
                            ));
                        };
                        if *domain == crate::lowering::source_types::FrontendKind::Universe(0) {
                            self.valid_type_at(argument, parameters, argument_term)?;
                            if matches!(argument, Ty::Constructor(_) | Ty::Type | Ty::Kind(_)) {
                                // Preserve the original refusal without resolving a constructor for display.
                                let actual = match argument {
                                    Ty::Type => Some("Type[1]".into()),
                                    Ty::Kind(
                                        crate::lowering::source_types::FrontendKind::Universe(
                                            level,
                                        ),
                                    ) => level.checked_add(1).map(|n| format!("Type[{n}]")),
                                    _ => None,
                                };
                                return Err(self.annotation_kind_error(
                                    "type argument kind mismatch",
                                    argument_term,
                                    n,
                                    Some(type_display::render_kind(&domain)),
                                    actual,
                                ));
                            }
                        } else {
                            let actual = match argument {
                                Ty::Type => {
                                    crate::lowering::source_types::FrontendKind::Universe(1)
                                }
                                Ty::Kind(
                                    crate::lowering::source_types::FrontendKind::Universe(level),
                                ) => {
                                    crate::lowering::source_types::FrontendKind::successor(*level)?
                                }
                                Ty::Constructor(id) => self.constructor_kind(id)?,
                                Ty::Named(name, arguments) if arguments.is_empty() => {
                                    if let Some(kind) = self.kind_parameters.get(name) {
                                        kind.clone()
                                    } else {
                                        let constructor = match name.as_str() {
                                            "Rc" => TypeConstructor::Rc,
                                            "LeakBox" => TypeConstructor::LeakBox,
                                            _ => self.state.traits.and_then(|(_, d)| d.type_constructor(name))
                                                .ok_or_else(|| self.annotation_kind_error("type argument requires a declared constructor", argument_term, n, Some(type_display::render_kind(&domain)), None))?,
                                        };
                                        self.constructor_kind(&constructor)?
                                    }
                                }
                                _ => {
                                    return Err(self.annotation_kind_error(
                                        "type argument requires constructor kind",
                                        argument_term,
                                        n,
                                        Some(type_display::render_kind(&domain)),
                                        None,
                                    ));
                                }
                            };
                            if actual != *domain {
                                return Err(self.annotation_kind_error(
                                    "type argument kind mismatch",
                                    argument_term,
                                    n,
                                    Some(type_display::render_kind(&domain)),
                                    Some(type_display::render_kind(&actual)),
                                ));
                            }
                        }
                        kind = *result;
                    }
                    if kind != crate::lowering::source_types::FrontendKind::Universe(0) {
                        return Err(self.annotation_kind_error(
                            "type parameter application kind/arity mismatch",
                            term,
                            n,
                            Some(format!("{} type arguments", declared.arity())),
                            Some(format!("{} type arguments", args.len())),
                        ));
                    }
                    return Ok(());
                }
                if n == "SharedView"
                    && !matches!(args.as_slice(), [Ty::Scalar(e)] if matches!(e.as_str(), "i32" | "f32"))
                {
                    return Err(self.builtin_annotation_error(
                        "SharedView supports only i32/f32 elements",
                        term,
                        "SharedView i32 or SharedView f32",
                        Some(type_display::render(t)),
                    ));
                }
                if matches!(n.as_str(), "ArrayVLPTX" | "DeviceView" | "SharedView") {
                    if (matches!(n.as_str(), "DeviceView" | "SharedView") && !self.ptx)
                        || (n == "ArrayVLPTX" && self.ptx)
                    {
                        return Err(self.builtin_annotation_error(
                            "device owner/view cannot cross the host/PTX boundary",
                            term,
                            if n == "ArrayVLPTX" {
                                "CPU target for device owners"
                            } else {
                                "PTX target for device views"
                            },
                            Some(if self.ptx { "PTX target" } else { "CPU target" }.into()),
                        ));
                    }
                    if args.len() != 1
                        || !matches!(&args[0], Ty::Scalar(e) if matches!(e.as_str(), "i32" | "i64" | "u32" | "u64" | "f32" | "u8"))
                    {
                        return Err(self.builtin_annotation_error(
                            "device element must be i32/i64/u32/u64/f32/u8",
                            term,
                            "one i32/i64/u32/u64/f32/u8 element type",
                            Some(type_display::render(t)),
                        ));
                    }
                    return Ok(());
                }
                if n == "OwnedSlots" {
                    if let Some((index, argument)) = args
                        .iter()
                        .enumerate()
                        .find(|(_, ty)| matches!(ty, Ty::Type | Ty::Kind(_) | Ty::Constructor(_)))
                    {
                        return Err(self.builtin_payload_kind_error(
                            "OwnedSlots element requires Type[0] kind",
                            annotation_argument(term, index),
                            argument,
                        ));
                    }
                    if args.len() != 1 || self.ptx {
                        return Err(self.builtin_annotation_error(
                            "OwnedSlots requires one CPU element type",
                            term,
                            "1 CPU element type",
                            Some(format!(
                                "{} type arguments on {}",
                                args.len(),
                                if self.ptx { "PTX" } else { "CPU" }
                            )),
                        ));
                    }
                    self.valid_type_at(&args[0], parameters, annotation_argument(term, 0))?;
                    return Ok(());
                }
                if n == "LeakBox" {
                    if let Some((index, argument)) = args
                        .iter()
                        .enumerate()
                        .find(|(_, ty)| matches!(ty, Ty::Type | Ty::Kind(_) | Ty::Constructor(_)))
                    {
                        return Err(self.builtin_payload_kind_error(
                            "LeakBox payload requires Type[0] kind",
                            annotation_argument(term, index),
                            argument,
                        ));
                    }
                    if args.len() != 1 || self.ptx {
                        return Err(self.builtin_annotation_error(
                            "LeakBox requires one concrete CPU payload type",
                            term,
                            "1 concrete CPU payload type",
                            Some(format!(
                                "{} type arguments on {}",
                                args.len(),
                                if self.ptx { "PTX" } else { "CPU" }
                            )),
                        ));
                    }
                    self.leak_payload(&args[0], &mut HashSet::new())?;
                }
                if n == "Rc" {
                    if let Some((index, argument)) = args
                        .iter()
                        .enumerate()
                        .find(|(_, ty)| matches!(ty, Ty::Type | Ty::Kind(_) | Ty::Constructor(_)))
                    {
                        return Err(self.builtin_payload_kind_error(
                            "Rc payload requires Type[0] kind",
                            annotation_argument(term, index),
                            argument,
                        ));
                    }
                    if args.len() != 1 {
                        return Err(self.builtin_annotation_error(
                            "Rc requires one concrete payload type",
                            term,
                            "1 concrete payload type",
                            Some(format!("{} type arguments", args.len())),
                        ));
                    }
                    self.rc_payload(&args[0], &mut HashSet::new())?;
                }
                if n != "Rc"
                    && n != "LeakBox"
                    && !parameters.contains(n)
                    && !self.state.structs.contains_key(n)
                    && !self.state.constructors.values().any(|c| c.type_name == *n)
                {
                    return Err(err(format!("unknown type `{n}`")));
                }
                for (index, a) in args.iter().enumerate() {
                    self.valid_type_at(a, parameters, annotation_argument(term, index))?
                }
            }
            Ty::Tuple(ts) => {
                for (index, t) in ts.iter().enumerate() {
                    let child = term.and_then(|term| match crate::lowering::ungroup(term) {
                        Term::Tuple(fields) => fields.get(index),
                        _ => None,
                    });
                    self.valid_type_at(t, parameters, child)?
                }
            }
            Ty::Array(e, _) => {
                if !matches!(e.as_ref(), Ty::Scalar(n) if matches!(n.as_str(), "i32" | "i64" | "u32" | "u64" | "f32" | "u8"))
                    && !matches!(e.as_ref(), Ty::Named(n, args) if matches!(n.as_str(), "LeakBox" | "Rc") && args.len() == 1 && !self.ptx)
                    && !matches!(e.as_ref(), Ty::Named(n, args) if args.is_empty() && parameters.contains(n))
                {
                    return Err(self.builtin_annotation_error(
                        "unsupported array element type",
                        annotation_argument(term, 0),
                        "i32/i64/u32/u64/f32/u8, CPU Rc/LeakBox, or a scalar type parameter",
                        Some(type_display::render(e)),
                    ));
                }
                self.valid_type_at(e, parameters, annotation_argument(term, 0))?;
            }
            _ => {}
        }
        Ok(())
    }
    pub(super) fn rc_payload(&self, t: &Ty, seen: &mut HashSet<String>) -> Result<()> {
        if let Some((traits, types)) = self.state.traits {
            let parameters = self.kind_parameters.keys().cloned().collect();
            if let Ok(resolved) = types.resolve_checked(t, &parameters)
                && traits
                    .rc_payload_obligations(&self.function, types)
                    .contains(&resolved)
            {
                return Ok(());
            }
        }
        // A lexical type parameter never inherits the payload properties of a
        // same-spelled nominal declaration (or builtin constructor).
        if let Ty::Named(name, _) = t
            && self.kind_parameters.contains_key(name)
        {
            return Err(err(
                "RC payload type parameter requires RcPayload constraint",
            ));
        }
        match t {
            Ty::Scalar(n) if n == "FileDescriptor" => Err(err("FileDescriptor is not RcPayload")),
            Ty::Unit | Ty::Type | Ty::Scalar(_) => Ok(()),
            Ty::Tuple(ts) => {
                for t in ts {
                    self.rc_payload(t, seen)?;
                }
                Ok(())
            }
            Ty::Named(n, _) if matches!(n.as_str(), "ArrayVLPTX" | "DeviceView" | "SharedView") => {
                Err(err(
                    "RC payload cannot contain device owners or views; release device owners explicitly with IO::device_free",
                ))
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
                        self.rc_payload(&self.member_ty(&f.ty, n, None)?, seen)?;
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
                            let ty = self.member_ty(&p.ty, n, c.span)?;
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
    pub(super) fn leak_payload(&self, t: &Ty, seen: &mut HashSet<String>) -> Result<()> {
        match t {
            Ty::Unit => Ok(()),
            Ty::Scalar(n)
                if matches!(
                    n.as_str(),
                    "i32" | "i64" | "u32" | "u64" | "f32" | "u8" | "bool"
                ) =>
            {
                Ok(())
            }
            Ty::Tuple(ts) => {
                for t in ts {
                    self.leak_payload(t, seen)?;
                }
                Ok(())
            }
            Ty::Named(n, args) if n == "LeakBox" && args.len() == 1 => {
                if seen.contains(&format!("{:?}", args[0])) {
                    Ok(())
                } else {
                    self.leak_payload(&args[0], seen)
                }
            }
            Ty::Named(n, args) if n != "Rc" => {
                let key = format!("{t:?}");
                if !seen.insert(key.clone()) {
                    return Err(err("recursive by-value LeakBox payload"));
                }
                if seen.len() > 128 {
                    return Err(err("LeakBox payload nesting is too deep"));
                }
                if let Some(s) = self.state.structs.get(n) {
                    if s.is_rc {
                        return Err(err("LeakBox payload contains a resource"));
                    }
                    for f in &s.fields {
                        self.leak_payload(&self.member_ty(&f.ty, n, None)?, seen)?;
                    }
                } else {
                    let cs: Vec<_> = self
                        .state
                        .constructors
                        .values()
                        .filter(|c| c.type_name == *n)
                        .collect();
                    if cs.is_empty() {
                        return Err(err("LeakBox payload must be concrete"));
                    }
                    for c in cs {
                        if c.is_rc {
                            return Err(err("LeakBox payload contains a resource"));
                        }
                        let mut subst = HashMap::new();
                        let mut arguments = args.iter();
                        for p in &c.parameters {
                            let ty = self.member_ty(&p.ty, n, c.span)?;
                            if ty == Ty::Type {
                                let a = arguments
                                    .next()
                                    .ok_or_else(|| err("LeakBox payload type arity"))?;
                                subst.insert(
                                    p.name
                                        .clone()
                                        .ok_or_else(|| err("unnamed type parameter"))?,
                                    a.clone(),
                                );
                            } else {
                                self.leak_payload(&substitute(&ty, &subst), seen)?;
                            }
                        }
                        if arguments.next().is_some() {
                            return Err(err("LeakBox payload type arity"));
                        }
                    }
                }
                seen.remove(&key);
                Ok(())
            }
            _ => Err(err(
                "LeakBox payload cannot contain owned storage or unknown types",
            )),
        }
    }
}
