//! Signature-only dispatch entries are resolved before SSA/PTX emission.
//! Their empty AST block is storage for the shared signature structure, never a body.
use super::super::declarations::StatementFunction;
use super::super::source_types::ConcreteType;
use super::*;
use neco_rs_parser::{ArrowTerm, Block, FunctionDeclaration, Statement, TypedBinder};
use std::collections::HashMap;

mod generic;
#[derive(Debug)]
struct Implementation {
    identity: DeclarationIdentity,
    target: ResolvedSourceType,
    methods: HashMap<String, String>,
    parameters: Vec<String>,
    premises: Vec<(DeclarationIdentity, ResolvedSourceType)>,
}
#[derive(Debug, Default)]
pub(in crate::lowering) struct Implementations {
    pub declarations: HashMap<String, FunctionDeclaration>,
    pub source_paths: HashMap<String, std::path::PathBuf>,
    pub identities: HashMap<String, DeclarationIdentity>,
    pub abstract_methods: HashMap<String, (DeclarationIdentity, String)>,
    constraints: HashMap<String, Vec<(DeclarationIdentity, SourceType)>>,
    implementations: Vec<Implementation>,
    scopes: HashMap<String, Scope>,
    parameters: HashMap<String, HashSet<String>>,
}
pub(super) fn standard_contract(id: &DeclarationIdentity, name: &str) -> bool {
    id.package == "std_core"
        && id.name == name
        && (if name == "RcPayload" {
            id.module == ["primitive", "rc"]
        } else {
            id.module == ["clone"]
        })
}
fn array_clone_type(t: &ResolvedSourceType) -> bool {
    matches!(t, ResolvedSourceType::Array(e, _) if matches!(e.as_ref(), ResolvedSourceType::Scalar(n) if matches!(n.as_str(), "i32" | "i64" | "u32" | "u64" | "f32" | "u8")) || matches!(e.as_ref(), ResolvedSourceType::LeakBox(_)))
}
fn path(name: &str) -> Term {
    let (_, syntax) = neco_rs_parser::parse_source("#fn placeholder : () { placeholder }").unwrap();
    let syntax = syntax.unwrap();
    let Item::Function(f) = &syntax.items[0] else {
        unreachable!()
    };
    let Term::Path(p) = f.body.tail.as_deref().unwrap() else {
        unreachable!()
    };
    let token = p.segments[0].clone();
    Term::Path(PathExpression {
        span: None,
        token_keyword_package: None,
        segments: vec![{
            let mut token = token;
            token.lexeme = name.into();
            token
        }],
    })
}
pub(in crate::lowering) fn source_term(t: &SourceType) -> Term {
    match t {
        SourceType::Unit => Term::Unit,
        SourceType::Type => Term::Application {
            callee: Box::new(path("Type")),
            arguments: vec![Term::IntegerLiteral("0".into())],
        },
        SourceType::Scalar(n) => path(n),
        SourceType::Named(n, xs) => {
            if xs.is_empty() {
                path(n)
            } else {
                Term::Application {
                    callee: Box::new(path(n)),
                    arguments: xs.iter().map(source_term).collect(),
                }
            }
        }
        SourceType::Tuple(xs) => Term::Tuple(xs.iter().map(source_term).collect()),
        SourceType::Array(t, n) => Term::Application {
            callee: Box::new(path(if n.is_some() { "Array" } else { "ArrayVL" })),
            arguments: std::iter::once(source_term(t))
                .chain(n.map(|n| Term::IntegerLiteral(n.to_string().into())))
                .collect(),
        },
        SourceType::Constructor(c) => path(c.name()),
        SourceType::Never => path("Never"),
        SourceType::Kind(_) => unreachable!("traits only support Type[0]"),
    }
}
fn signature_term(t: &ContractType, types: &TypeDeclarations) -> Result<Term> {
    Ok(match t {
        ContractType::Value(t) => source_term(&checked_source(t, types)?),
        ContractType::Tuple(xs) => Term::Tuple(
            xs.iter()
                .map(|x| signature_term(x, types))
                .collect::<Result<_>>()?,
        ),
        ContractType::Function {
            name,
            parameter,
            result,
        } => Term::Arrow(ArrowTerm {
            parameter: match name {
                Some(name) => ArrowParameter::Binder(TypedBinder {
                    span: None,
                    name: name.clone(),
                    ty: Box::new(signature_term(parameter, types)?),
                }),
                None => ArrowParameter::Domain(Box::new(signature_term(parameter, types)?)),
            },
            result: Box::new(signature_term(result, types)?),
        }),
    })
}
fn checked_source(t: &ResolvedSourceType, types: &TypeDeclarations) -> Result<SourceType> {
    use ResolvedSourceType as R;
    Ok(match t {
        R::Type => SourceType::Type,
        R::Kind(n) => SourceType::Kind(n.clone()),
        R::Unit => SourceType::Unit,
        R::Never => SourceType::Never,
        R::Scalar(n) => SourceType::Scalar(n.clone()),
        R::Constructor(c) => SourceType::Constructor(c.clone()),
        R::Parameter(n, xs) => SourceType::Named(
            n.clone(),
            xs.iter()
                .map(|x| checked_source(x, types))
                .collect::<Result<_>>()?,
        ),
        R::Nominal(id, xs) => SourceType::Named(
            types.identity(*id)?.qualified(),
            xs.iter()
                .map(|x| checked_source(x, types))
                .collect::<Result<_>>()?,
        ),
        R::Tuple(xs) => SourceType::Tuple(
            xs.iter()
                .map(|x| checked_source(x, types))
                .collect::<Result<_>>()?,
        ),
        R::Array(x, n) => SourceType::Array(Box::new(checked_source(x, types)?), *n),
        R::OwnedSlots(x)
        | R::Rc(x)
        | R::LeakBox(x)
        | R::DeviceOwner(x)
        | R::SharedView(x)
        | R::DeviceView(x) => SourceType::Named(
            match t {
                R::OwnedSlots(_) => "OwnedSlots",
                R::Rc(_) => "Rc",
                R::LeakBox(_) => "LeakBox",
                R::DeviceOwner(_) => "ArrayVLPTX",
                R::SharedView(_) => "SharedView",
                _ => "DeviceView",
            }
            .into(),
            vec![checked_source(x, types)?],
        ),
    })
}
// Keep method-local binders disjoint from free impl parameters before
// substituting the implemented target into a contract signature.
fn hygienic_signature(t: &ContractType) -> ContractType {
    fn rename(t: &ResolvedSourceType, names: &HashMap<String, String>) -> ResolvedSourceType {
        if let ResolvedSourceType::Parameter(n, xs) = t {
            return ResolvedSourceType::Parameter(
                names.get(n).unwrap_or(n).clone(),
                xs.iter().map(|x| rename(x, names)).collect(),
            );
        }
        generic::map(t, &|x| rename(x, names))
    }
    fn visit(t: &ContractType, names: &HashMap<String, String>, next: &mut usize) -> ContractType {
        match t {
            ContractType::Value(t) => ContractType::Value(rename(t, names)),
            ContractType::Tuple(xs) => {
                ContractType::Tuple(xs.iter().map(|x| visit(x, names, next)).collect())
            }
            ContractType::Function {
                name,
                parameter,
                result,
            } => {
                let parameter = visit(parameter, names, next);
                let mut inner = names.clone();
                let name = if matches!(&parameter, ContractType::Value(ResolvedSourceType::Type))
                    && let Some(name) = name
                {
                    let fresh = format!("$method$type${next}");
                    *next += 1;
                    inner.insert(name.clone(), fresh.clone());
                    Some(fresh)
                } else {
                    name.clone()
                };
                ContractType::Function {
                    name,
                    parameter: Box::new(parameter),
                    result: Box::new(visit(result, &inner, next)),
                }
            }
        }
    }
    visit(t, &HashMap::new(), &mut 0)
}
fn same_signature(a: &ContractType, b: &ContractType) -> bool {
    fn rename(t: &ResolvedSourceType, names: &HashMap<String, String>) -> ResolvedSourceType {
        use ResolvedSourceType as R;
        match t {
            R::Parameter(n, xs) => R::Parameter(
                names.get(n).unwrap_or(n).clone(),
                xs.iter().map(|x| rename(x, names)).collect(),
            ),
            R::Nominal(id, xs) => R::Nominal(*id, xs.iter().map(|x| rename(x, names)).collect()),
            R::Tuple(xs) => R::Tuple(xs.iter().map(|x| rename(x, names)).collect()),
            R::Array(x, n) => R::Array(Box::new(rename(x, names)), *n),
            R::OwnedSlots(x) => R::OwnedSlots(Box::new(rename(x, names))),
            R::Rc(x) => R::Rc(Box::new(rename(x, names))),
            R::LeakBox(x) => R::LeakBox(Box::new(rename(x, names))),
            R::DeviceOwner(x) => R::DeviceOwner(Box::new(rename(x, names))),
            R::SharedView(x) => R::SharedView(Box::new(rename(x, names))),
            R::DeviceView(x) => R::DeviceView(Box::new(rename(x, names))),
            _ => t.clone(),
        }
    }
    fn eq(a: &ContractType, b: &ContractType, names: &HashMap<String, String>) -> bool {
        match (a, b) {
            (ContractType::Value(a), ContractType::Value(b)) => rename(a, names) == *b,
            (ContractType::Tuple(a), ContractType::Tuple(b)) => {
                a.len() == b.len() && a.iter().zip(b).all(|(a, b)| eq(a, b, names))
            }
            (
                ContractType::Function {
                    name: an,
                    parameter: a,
                    result: ar,
                },
                ContractType::Function {
                    name: bn,
                    parameter: b,
                    result: br,
                },
            ) => {
                if !eq(a, b, names) {
                    return false;
                }
                let mut inner = names.clone();
                if matches!(a.as_ref(), ContractType::Value(ResolvedSourceType::Type))
                    && let (Some(a), Some(b)) = (an, bn)
                {
                    inner.insert(a.clone(), b.clone());
                }
                eq(ar, br, &inner)
            }
            _ => false,
        }
    }
    eq(a, b, &HashMap::new())
}
impl Implementations {
    fn contract(
        ns: &Namespace<'_>,
        scope: &Scope,
        p: &PathExpression,
    ) -> Result<DeclarationIdentity> {
        let (Item::Trait(d), at) = ns.resolve(scope, p)? else {
            return Err(error("expected a trait contract"));
        };
        Ok(DeclarationIdentity {
            package: at[0].clone(),
            module: ns.physical_scopes[&at][1..].to_vec(),
            name: d.name.name.clone(),
        })
    }
    pub(super) fn build(
        ns: &Namespace<'_>,
        contracts: &[TraitContract],
        types: &TypeDeclarations,
    ) -> Result<Self> {
        let mut result = Self::default();
        for contract in contracts {
            let scope = ns
                .physical_scopes
                .iter()
                .find(|(_, physical)| {
                    physical[0] == contract.identity.package
                        && physical[1..] == contract.identity.module
                })
                .unwrap()
                .0;
            let Item::Trait(original) = ns.items[scope]
                .iter()
                .find(|i| matches!(i,Item::Trait(d) if d.name.name==contract.identity.name))
                .unwrap()
            else {
                unreachable!()
            };
            for method in &original.methods {
                if method
                    .effect
                    .as_ref()
                    .is_some_and(|e| !matches!(e.lexeme.as_str(), "IO" | "PTX"))
                {
                    return Err(error("unsupported method effect"));
                }
                let name = format!(
                    "$trait${}${}",
                    contract.identity.qualified(),
                    method.token_ident.lexeme
                );
                let ty = Term::Arrow(ArrowTerm {
                    parameter: ArrowParameter::Binder(TypedBinder {
                        span: None,
                        name: contract.parameter.clone(),
                        ty: Box::new(source_term(&SourceType::Type)),
                    }),
                    result: Box::new(signature_term(
                        &contract.methods[&method.token_ident.lexeme],
                        types,
                    )?),
                });
                let mut ty = ty;
                let mut cursor = &mut ty;
                let mut index = 0;
                while let Term::Arrow(a) = cursor {
                    if let ArrowParameter::Domain(domain) = &a.parameter {
                        a.parameter = ArrowParameter::Binder(TypedBinder {
                            span: None,
                            name: format!("$arg{index}"),
                            ty: domain.clone(),
                        });
                    }
                    index += 1;
                    cursor = &mut a.result;
                }
                let f = FunctionDeclaration {
                    token_keyword_pub: None,
                    name: neco_rs_parser::DeclaredName {
                        span: Some(method.token_ident.span),
                        name: name.clone(),
                        suffixes: vec![],
                    },
                    ty,
                    effect: method.effect.clone(),
                    requirements: vec![],
                    body: Block {
                        span: None,
                        statement_spans: vec![],
                        statements: vec![],
                        tail: None,
                    },
                };
                result.abstract_methods.insert(
                    name.clone(),
                    (contract.identity.clone(), method.token_ident.lexeme.clone()),
                );
                result.identities.insert(
                    name.clone(),
                    DeclarationIdentity {
                        name: name.clone(),
                        ..contract.identity.clone()
                    },
                );
                result.constraints.insert(
                    name.clone(),
                    vec![(
                        contract.identity.clone(),
                        SourceType::Named(contract.parameter.clone(), vec![]),
                    )],
                );
                result.declarations.insert(name, f);
            }
        }
        // These wrappers are compiler-owned and selected only after a concrete
        // structural Copy/array contract check. They use ordinary call lowering.
        if let Some(copy) = contracts
            .iter()
            .find(|c| standard_contract(&c.identity, "Copy"))
        {
            for (name, body, requirement) in [
                ("$clone$copy", "(x,x)", copy.identity.clone()),
                (
                    "$clone$array",
                    "$array_clone x",
                    DeclarationIdentity {
                        name: "Clone".into(),
                        ..copy.identity.clone()
                    },
                ),
            ] {
                let text = format!("#fn helper : (t : Type[0]) -> (x : t) -> (t,t) {{ {body} }}");
                // '$' names are internal AST identities, not source identifiers.
                let (_, parsed) = neco_rs_parser::parse_source(
                    &text.replace("$array_clone", "array_clone_internal"),
                )
                .unwrap();
                let Item::Function(mut f) = parsed.unwrap().items.remove(0) else {
                    unreachable!()
                };
                if name == "$clone$array" {
                    f.body.tail = Some(Box::new(Term::Application {
                        callee: Box::new(path("$array_clone")),
                        arguments: vec![path("x")],
                    }));
                }
                f.name.name = name.into();
                result.identities.insert(
                    name.into(),
                    DeclarationIdentity {
                        name: name.into(),
                        ..copy.identity.clone()
                    },
                );
                result
                    .parameters
                    .insert(name.into(), HashSet::from(["t".into()]));
                result.constraints.insert(
                    name.into(),
                    vec![(requirement, SourceType::Named("t".into(), vec![]))],
                );
                result.declarations.insert(name.into(), f);
            }
        }
        for (scope, items) in &ns.items {
            for item in items {
                if let Item::Function(f) = item {
                    let mut parameters = HashSet::new();
                    let mut ty = super::super::ungroup(&f.ty);
                    while let Term::Arrow(a) = ty {
                        if let ArrowParameter::Binder(b) = &a.parameter
                            && type_zero(&b.ty)
                        {
                            parameters.insert(b.name.clone());
                        }
                        ty = super::super::ungroup(&a.result);
                    }
                    result.parameters.insert(f.name.name.clone(), parameters);
                    result.scopes.insert(f.name.name.clone(), scope.clone());
                    result.constraints.insert(
                        f.name.name.clone(),
                        Self::requirements(ns, scope, f, types)?,
                    );
                }
                let Item::Implementation(d) = item else {
                    continue;
                };
                let identity = Self::contract(ns, scope, &d.path)?;
                let contract = contracts
                    .iter()
                    .find(|c| c.identity == identity)
                    .ok_or_else(|| error("unknown implemented contract"))?;
                if standard_contract(&identity, "RcPayload") {
                    return Err(error("RcPayload is a compiler-owned structural constraint"));
                }
                let mut bindings = BTreeMap::new();
                for b in &d.parameters {
                    if !type_zero(&b.ty) || bindings.insert(b.name.clone(), true).is_some() {
                        return Err(error("implementation requires distinct Type[0] binders"));
                    }
                }
                let parameters: HashSet<_> = bindings.keys().cloned().collect();
                let source = source_type(ns, scope, &d.target, &bindings)?;
                let target = types.resolve_checked(&source, &parameters)?;
                if parameters.is_empty() {
                    types.resolve(&source)?;
                }
                if !parameters.is_empty() {
                    if !matches!(
                        target,
                        ResolvedSourceType::Nominal(_, _)
                            | ResolvedSourceType::Array(_, _)
                            | ResolvedSourceType::Rc(_)
                            | ResolvedSourceType::LeakBox(_)
                            | ResolvedSourceType::OwnedSlots(_)
                            | ResolvedSourceType::DeviceOwner(_)
                            | ResolvedSourceType::SharedView(_)
                            | ResolvedSourceType::DeviceView(_)
                    ) {
                        return Err(error(
                            "generic implementation target requires a nominal or builtin constructor head",
                        ));
                    }
                    for n in &parameters {
                        if !generic::proper_part(
                            &ResolvedSourceType::Parameter(n.clone(), vec![]),
                            &target,
                        ) {
                            return Err(error("unconstrained implementation binder"));
                        }
                    }
                    if standard_contract(&identity, "Copy")
                        || (standard_contract(&identity, "Clone")
                            && (types.is_copy(&target, &parameters) || array_clone_type(&target)))
                    {
                        return Err(error(
                            "generic Copy/Clone conflicts with compiler-managed structural contracts",
                        ));
                    }
                }
                let mut premises = Vec::new();
                let mut requirements = Vec::new();
                for r in &d.requirements {
                    let id = Self::contract(ns, scope, &r.path)?;
                    let t = source_type(ns, scope, &r.target, &bindings)?;
                    let resolved = types.resolve_checked(&t, &parameters)?;
                    if !generic::proper_part(&resolved, &target) {
                        return Err(error(
                            "implementation premise must be a proper structural part of its target",
                        ));
                    }
                    if premises.contains(&(id.clone(), resolved.clone())) {
                        return Err(error("duplicate trait constraint"));
                    }
                    premises.push((id.clone(), resolved));
                    requirements.push((id, t));
                }
                if matches!(
                    target,
                    ResolvedSourceType::Type
                        | ResolvedSourceType::Kind(_)
                        | ResolvedSourceType::Constructor(_)
                        | ResolvedSourceType::Never
                ) {
                    return Err(error("implementation target must be a concrete value type"));
                }
                if standard_contract(&identity, "Copy") && !types.is_copy(&target, &HashSet::new())
                {
                    return Err(error(
                        "Copy implementation requires structurally Copy payloads",
                    ));
                }
                if standard_contract(&identity, "Clone") && types.is_copy(&target, &HashSet::new())
                {
                    return Err(error(
                        "manual Clone conflicts with the standard value-copy Clone",
                    ));
                }
                let local_type = match &target {
                    ResolvedSourceType::Nominal(id, _) => types.identity(*id)?.package == scope[0],
                    _ => false,
                };
                if identity.package != scope[0] && !local_type {
                    return Err(error(
                        "orphan implementation: trait or target type must belong to this package",
                    ));
                }
                if result.implementations.iter().any(|entry| {
                    entry.identity == identity && generic::overlaps(&entry.target, &target)
                }) {
                    return Err(error("duplicate trait implementation"));
                }
                let mut methods = HashMap::new();
                for method in &d.methods {
                    let m = &method.name.name;
                    if method.token_keyword_pub.is_some()
                        || !method.name.suffixes.is_empty()
                        || !method.requirements.is_empty()
                    {
                        return Err(error(
                            "implementation methods cannot have visibility, suffixes or extra constraints",
                        ));
                    }
                    let expected = contract
                        .methods
                        .get(m)
                        .ok_or_else(|| error(format!("extra implementation method `{m}`")))?;
                    let expected_term = signature_term(&hygienic_signature(expected), types)?;
                    let mut term = expected_term;
                    substitute_term(&mut term, &contract.parameter, &source_term(&source));
                    // Resolve the substituted signature using canonical names as well as local aliases.
                    let expected = canonical_signature(&term, types, &parameters)?;
                    let actual = signature(ns, scope, &method.ty, &bindings, types)?;
                    if !same_signature(&expected, &actual) {
                        return Err(error(format!(
                            "implementation signature mismatch for `{m}`"
                        )));
                    }
                    let abstract_name = format!("$trait${}${}", identity.qualified(), m);
                    if method.effect != result.declarations[&abstract_name].effect {
                        // Token spans are declaration-site data, not effect identity.
                        if method.effect.as_ref().map(|e| &e.lexeme)
                            != result.declarations[&abstract_name]
                                .effect
                                .as_ref()
                                .map(|e| &e.lexeme)
                        {
                            return Err(error("implementation method effect mismatch"));
                        }
                    }
                    let name = format!(
                        "$impl${}${}${m}",
                        identity.qualified(),
                        result.implementations.len()
                    );
                    if methods.insert(m.clone(), name.clone()).is_some() {
                        return Err(error("duplicate implementation method"));
                    }
                    // Resolve the containing parsed file by declaration reference,
                    // before cloning/renaming. Equal names or token positions in
                    // different files do not identify the same declaration.
                    if let Some(file) = ns.source_files.iter().find(|file| {
                        file.syntax
                            .items
                            .iter()
                            .any(|candidate| std::ptr::eq(candidate, *item))
                    }) {
                        result.source_paths.insert(name.clone(), file.path.clone());
                    }
                    let mut f = method.clone();
                    f.name.name = name.clone();
                    f.ty = signature_term(&actual, types)?;
                    for b in d.parameters.iter().rev() {
                        f.ty = Term::Arrow(ArrowTerm {
                            parameter: ArrowParameter::Binder(b.clone()),
                            result: Box::new(f.ty),
                        });
                    }
                    let mut body_parameters = parameters.clone();
                    let mut signature = &f.ty;
                    while let Term::Arrow(a) = signature {
                        if let ArrowParameter::Binder(b) = &a.parameter
                            && type_zero(&b.ty)
                        {
                            body_parameters.insert(b.name.clone());
                        }
                        signature = &a.result;
                    }
                    result.parameters.insert(name.clone(), body_parameters);
                    result
                        .constraints
                        .insert(name.clone(), requirements.clone());
                    result.identities.insert(
                        name.clone(),
                        DeclarationIdentity {
                            package: scope[0].clone(),
                            module: ns.physical_scopes[scope][1..].to_vec(),
                            name: name.clone(),
                        },
                    );
                    result.scopes.insert(name.clone(), scope.clone());
                    result.declarations.insert(name, f);
                }
                if methods.len() != contract.methods.len() {
                    return Err(error("missing implementation methods"));
                }
                result.implementations.push(Implementation {
                    identity,
                    target,
                    methods,
                    parameters: d.parameters.iter().map(|b| b.name.clone()).collect(),
                    premises,
                });
            }
        }
        for (name, requirements) in &result.constraints {
            for (id, t) in requirements {
                if standard_contract(id, "Copy") {
                    let bound = result.parameters.get(name).cloned().unwrap_or_default();
                    let resolved = types.resolve_checked(t, &bound)?;
                    if !types.is_copy(&resolved, &bound) {
                        return Err(error("Copy constraint has an ownership-bearing payload"));
                    }
                }
                if standard_contract(id, "RcPayload") && types.resolve(t).is_err() {
                    let bound = result.parameters.get(name).cloned().unwrap_or_default();
                    let resolved = types.resolve_checked(t, &bound)?;
                    let leaves = bound
                        .iter()
                        .map(|n| ResolvedSourceType::Parameter(n.clone(), vec![]))
                        .collect::<Vec<_>>();
                    if !types.is_rc_payload(&resolved, &leaves) {
                        return Err(error(
                            "RcPayload constraint contains mutable or unsupported storage",
                        ));
                    }
                }
                if types.resolve(t).is_ok() {
                    let t = types.resolve_checked(t, &HashSet::new())?;
                    if !result.satisfies(id, &t, types) {
                        return Err(error("unsatisfied concrete trait constraint"));
                    }
                }
            }
        }
        // All method/function bodies, including unused declarations, use scoped contract lookup.
        let scopes = result.scopes.clone();
        for (name, f) in &mut result.declarations {
            if let Some(scope) = scopes.get(name) {
                let mut bound = HashSet::new();
                let mut ty = super::super::ungroup(&f.ty);
                while let Term::Arrow(a) = ty {
                    if let ArrowParameter::Binder(b) = &a.parameter {
                        bound.insert(b.name.clone());
                    }
                    ty = super::super::ungroup(&a.result);
                }
                rewrite_block(&mut f.body, ns, scope, &result.abstract_methods, &bound)?;
            }
        }
        Ok(result)
    }
    fn requirements(
        ns: &Namespace<'_>,
        scope: &Scope,
        f: &FunctionDeclaration,
        types: &TypeDeclarations,
    ) -> Result<Vec<(DeclarationIdentity, SourceType)>> {
        let mut bindings = BTreeMap::new();
        let mut ty = super::super::ungroup(&f.ty);
        while let Term::Arrow(a) = ty {
            if let ArrowParameter::Binder(b) = &a.parameter {
                bindings.insert(b.name.clone(), type_zero(&b.ty));
            }
            ty = super::super::ungroup(&a.result);
        }
        let mut out = vec![];
        for r in &f.requirements {
            let id = Self::contract(ns, scope, &r.path)?;
            let t = source_type(ns, scope, &r.target, &bindings)?;
            types.resolve_checked(
                &t,
                &bindings
                    .iter()
                    .filter_map(|(n, v)| v.then_some(n.clone()))
                    .collect(),
            )?;
            if out.contains(&(id.clone(), t.clone())) {
                return Err(error("duplicate trait constraint"));
            }
            out.push((id, t));
        }
        Ok(out)
    }
    fn satisfies(
        &self,
        id: &DeclarationIdentity,
        t: &ResolvedSourceType,
        types: &TypeDeclarations,
    ) -> bool {
        if standard_contract(id, "RcPayload") {
            return types.is_rc_payload(t, &[]);
        }
        if standard_contract(id, "Copy") {
            return types.is_copy(t, &HashSet::new());
        }
        if standard_contract(id, "Clone")
            && (types.is_copy(t, &HashSet::new()) || array_clone_type(t))
        {
            return true;
        }
        self.satisfies_with(id, t, types, &[])
    }
    fn satisfies_with(
        &self,
        id: &DeclarationIdentity,
        t: &ResolvedSourceType,
        types: &TypeDeclarations,
        assumptions: &[(DeclarationIdentity, ResolvedSourceType)],
    ) -> bool {
        if assumptions.iter().any(|(i, a)| {
            a == t && (i == id || (standard_contract(id, "Clone") && standard_contract(i, "Copy")))
        }) {
            return true;
        }
        let copy: Vec<_> = assumptions
            .iter()
            .filter(|(i, _)| standard_contract(i, "Copy"))
            .map(|(_, t)| t.clone())
            .collect();
        if (standard_contract(id, "Copy") || standard_contract(id, "Clone"))
            && types.is_copy_with_obligations(t, &HashSet::new(), &copy)
        {
            return true;
        }
        if standard_contract(id, "Clone") && array_clone_type(t) {
            return true;
        }
        if standard_contract(id, "RcPayload") {
            let payload = assumptions
                .iter()
                .filter(|(i, _)| standard_contract(i, "RcPayload"))
                .map(|(_, t)| t.clone())
                .collect::<Vec<_>>();
            return types.is_rc_payload(t, &payload);
        }
        self.implementations.iter().any(|entry| {
            if entry.identity != *id {
                return false;
            }
            let mut bindings = HashMap::new();
            generic::matches(&entry.target, t, &mut bindings)
                && entry.premises.iter().all(|(i, p)| {
                    self.satisfies_with(i, &generic::substitute(p, &bindings), types, assumptions)
                })
        })
    }
    pub fn rc_payload_obligations(
        &self,
        name: &str,
        types: &TypeDeclarations,
    ) -> Vec<ResolvedSourceType> {
        let parameters = self.parameters.get(name).cloned().unwrap_or_default();
        self.constraints
            .get(name)
            .into_iter()
            .flatten()
            .filter(|(id, _)| standard_contract(id, "RcPayload"))
            .filter_map(|(_, t)| types.resolve_checked(t, &parameters).ok())
            .collect()
    }
    pub fn copy_obligations(
        &self,
        name: &str,
        types: &TypeDeclarations,
    ) -> Vec<ResolvedSourceType> {
        let parameters = self.parameters.get(name).cloned().unwrap_or_default();
        self.constraints
            .get(name)
            .into_iter()
            .flatten()
            .filter_map(|(id, t)| {
                if standard_contract(id, "Copy") {
                    types.resolve_checked(t, &parameters).ok()
                } else {
                    None
                }
            })
            .collect()
    }
    pub fn copy_parameters(&self, name: &str) -> HashSet<String> {
        self.constraints
            .get(name)
            .into_iter()
            .flatten()
            .filter_map(|(id, t)| {
                if standard_contract(id, "Copy")
                    && let SourceType::Named(n, xs) = t
                    && xs.is_empty()
                {
                    return Some(n.clone());
                }
                None
            })
            .collect()
    }
    pub fn rewrite_functions(
        &self,
        packages: &[ParsedPackage],
        functions: &mut HashMap<String, StatementFunction>,
    ) -> Result<()> {
        let ns = Namespace::new(packages);
        for (name, f) in functions {
            if let Some(scope) = self.scopes.get(name) {
                rewrite_block(
                    &mut f.body,
                    &ns,
                    scope,
                    &self.abstract_methods,
                    &f.parameters.iter().map(|p| p.name.clone()).collect(),
                )?;
            }
        }
        Ok(())
    }
    pub fn check_call(
        &self,
        caller: &str,
        callee: &str,
        substitutions: &HashMap<String, SourceType>,
        types: &TypeDeclarations,
    ) -> Result<()> {
        for (id, t) in self.constraints.get(callee).into_iter().flatten() {
            let t = super::super::ownership::substitute(t, substitutions);
            let empty = HashSet::new();
            let parameters = self.parameters.get(caller).unwrap_or(&empty);
            let resolved = types
                .resolve_checked(&t, parameters)
                .map_err(|_| error("unconstrained type variable in trait call"))?;
            let assumptions = self
                .constraints
                .get(caller)
                .into_iter()
                .flatten()
                .map(|(i, c)| Ok((i.clone(), types.resolve_checked(c, parameters)?)))
                .collect::<Result<Vec<_>>>()?;
            if !self.satisfies_with(id, &resolved, types, &assumptions) {
                if types.resolve(&t).is_err() {
                    return Err(error("unconstrained type variable in trait call"));
                }
                return Err(error(format!(
                    "unsatisfied trait constraint `{}` for {t:?}",
                    id.qualified()
                )));
            }
        }
        Ok(())
    }
    pub fn is_generic_method(&self, name: &str) -> bool {
        self.implementations
            .iter()
            .any(|e| !e.parameters.is_empty() && e.methods.values().any(|n| n == name))
    }
    pub fn symbolic_call_arguments(
        &self,
        abstract_name: &str,
        implementation: &str,
        arguments: &[SourceType],
        types: &TypeDeclarations,
    ) -> Result<Vec<SourceType>> {
        if !self.abstract_methods.contains_key(abstract_name)
            || implementation.starts_with("$clone$")
        {
            return Ok(arguments.to_vec());
        }
        let entry = self
            .implementations
            .iter()
            .find(|e| e.methods.values().any(|n| n == implementation))
            .ok_or_else(|| error("missing symbolic implementation"))?;
        fn project(
            pattern: &SourceType,
            value: &SourceType,
            parameters: &[String],
            out: &mut HashMap<String, SourceType>,
        ) -> Result<()> {
            use SourceType as S;
            if let S::Named(n, xs) = pattern
                && xs.is_empty()
                && parameters.contains(n)
            {
                out.entry(n.clone()).or_insert_with(|| value.clone());
                return Ok(());
            }
            let children = match pattern {
                S::Named(_, xs) | S::Tuple(xs) => xs.as_slice(),
                S::Array(x, _) => std::slice::from_ref(x.as_ref()),
                _ => &[],
            };
            // An opaque symbolic root denotes the whole input, including its
            // parts. Reuse that dependency for projections instead of inventing
            // fresh roots or replacing it with concrete specialization values.
            if matches!(value, S::Named(n, xs) if xs.is_empty() && (n.starts_with("@parameter.") || n.starts_with("@function.parameter.")))
            {
                for child in children {
                    project(child, value, parameters, out)?;
                }
                return Ok(());
            }
            let values = match value {
                S::Named(_, xs) | S::Tuple(xs) => xs.as_slice(),
                S::Array(x, _) => std::slice::from_ref(x.as_ref()),
                _ => &[],
            };
            if children.len() != values.len() {
                return Err(error("symbolic implementation target shape mismatch"));
            }
            for (p, v) in children.iter().zip(values) {
                project(p, v, parameters, out)?;
            }
            Ok(())
        }
        let mut bindings = HashMap::new();
        project(
            &checked_source(&entry.target, types)?,
            &arguments[0],
            &entry.parameters,
            &mut bindings,
        )?;
        let mut result = entry
            .parameters
            .iter()
            .map(|n| {
                bindings
                    .get(n)
                    .cloned()
                    .ok_or_else(|| error("missing symbolic implementation parameter"))
            })
            .collect::<Result<Vec<_>>>()?;
        result.extend_from_slice(&arguments[1..]);
        Ok(result)
    }
    pub fn resolve_call(
        &self,
        name: &str,
        arguments: &[ConcreteType],
        types: &TypeDeclarations,
    ) -> Result<Option<(DeclarationIdentity, Vec<ConcreteType>)>> {
        let Some((id, method)) = self.abstract_methods.get(name) else {
            return Ok(None);
        };
        let target = arguments
            .first()
            .ok_or_else(|| error("missing explicit trait method type argument"))?;
        let target = types.resolve_checked(&types.to_source(target)?, &HashSet::new())?;
        if standard_contract(id, "Clone") {
            let name = if types.is_copy(&target, &HashSet::new()) {
                Some("$clone$copy")
            } else if array_clone_type(&target) {
                Some("$clone$array")
            } else {
                None
            };
            if let Some(name) = name {
                return Ok(Some((self.identities[name].clone(), arguments.to_vec())));
            }
        }
        let (entry, bindings) = self
            .implementations
            .iter()
            .find_map(|entry| {
                let mut bindings = HashMap::new();
                (entry.identity == *id && generic::matches(&entry.target, &target, &mut bindings))
                    .then_some((entry, bindings))
            })
            .ok_or_else(|| error("missing concrete trait implementation"))?;
        if !entry
            .premises
            .iter()
            .all(|(id, t)| self.satisfies(id, &generic::substitute(t, &bindings), types))
        {
            return Err(error("unsatisfied implementation premise"));
        }
        let name = &entry.methods[method];
        let mut actual_arguments = entry
            .parameters
            .iter()
            .map(|n| types.resolve(&checked_source(&bindings[n], types)?))
            .collect::<Result<Vec<_>>>()?;
        actual_arguments.extend_from_slice(&arguments[1..]);
        Ok(Some((self.identities[name].clone(), actual_arguments)))
    }
}
fn canonical_signature(
    t: &Term,
    types: &TypeDeclarations,
    parameters: &HashSet<String>,
) -> Result<ContractType> {
    Ok(match super::super::ungroup(t) {
        Term::Arrow(a) => {
            let (n, t) = match &a.parameter {
                ArrowParameter::Binder(b) => (Some(b.name.clone()), &b.ty),
                ArrowParameter::Domain(t) => (None, t),
            };
            let p = canonical_signature(t, types, parameters)?;
            let mut inner = parameters.clone();
            if type_zero(t)
                && let Some(n) = &n
            {
                inner.insert(n.clone());
            }
            ContractType::Function {
                name: n,
                parameter: Box::new(p),
                result: Box::new(canonical_signature(&a.result, types, &inner)?),
            }
        }
        Term::Tuple(xs) => ContractType::Tuple(
            xs.iter()
                .map(|x| canonical_signature(x, types, parameters))
                .collect::<Result<_>>()?,
        ),
        _ => ContractType::Value(types.resolve_checked(
            &super::super::source_types::parse_type(t, &HashMap::new())?,
            parameters,
        )?),
    })
}
fn rewrite_block(
    b: &mut Block,
    ns: &Namespace<'_>,
    scope: &Scope,
    methods: &HashMap<String, (DeclarationIdentity, String)>,
    bound: &HashSet<String>,
) -> Result<()> {
    fn term(
        t: &mut Term,
        ns: &Namespace<'_>,
        scope: &Scope,
        methods: &HashMap<String, (DeclarationIdentity, String)>,
        bound: &HashSet<String>,
    ) -> Result<()> {
        match t {
            Term::Path(p) => {
                if p.token_keyword_package.is_none()
                    && p.segments
                        .first()
                        .is_some_and(|s| bound.contains(&s.lexeme))
                {
                    return Ok(());
                }
                if p.segments.len() >= 2 {
                    let mut prefix = p.clone();
                    let method = prefix.segments.pop().unwrap().lexeme;
                    if let Ok(id) = Implementations::contract(ns, scope, &prefix) {
                        let name = format!("$trait${}${method}", id.qualified());
                        if !methods.contains_key(&name) {
                            return Err(error("unknown trait method"));
                        }
                        let span = p.span;
                        *t = path(&name);
                        if let Term::Path(p) = t {
                            p.span = span;
                        }
                    }
                }
            }
            Term::Tuple(xs) => {
                for x in xs {
                    term(x, ns, scope, methods, bound)?;
                }
            }
            Term::Group(t) | Term::TypedBinder(TypedBinder { ty: t, .. }) => {
                term(t, ns, scope, methods, bound)?
            }
            Term::Application { callee, arguments } => {
                term(callee, ns, scope, methods, bound)?;
                for a in arguments {
                    term(a, ns, scope, methods, bound)?;
                }
            }
            Term::MethodCall { receiver, .. } | Term::FieldAccess { receiver, .. } => {
                term(receiver, ns, scope, methods, bound)?
            }
            Term::StructLiteral { fields, .. } => {
                for field in fields {
                    term(&mut field.value, ns, scope, methods, bound)?;
                }
            }
            Term::Arrow(a) => {
                let mut inner = bound.clone();
                match &mut a.parameter {
                    ArrowParameter::Binder(b) => {
                        term(&mut b.ty, ns, scope, methods, bound)?;
                        inner.insert(b.name.clone());
                    }
                    ArrowParameter::Domain(t) => term(t, ns, scope, methods, bound)?,
                };
                term(&mut a.result, ns, scope, methods, &inner)?;
            }
            Term::Forall(a) => {
                term(&mut a.binder.ty, ns, scope, methods, bound)?;
                let mut inner = bound.clone();
                inner.insert(a.binder.name.clone());
                term(&mut a.body, ns, scope, methods, &inner)?;
            }
            Term::Block(b) => rewrite_block(b, ns, scope, methods, bound)?,
            Term::If(b) => branch(b, ns, scope, methods, bound)?,
            Term::Loop(l) => loop_body(l, ns, scope, methods, bound)?,
            Term::Match(m) => {
                term(&mut m.scrutinee, ns, scope, methods, bound)?;
                for a in &mut m.arms {
                    let mut inner = bound.clone();
                    pattern(&a.pattern, &mut inner);
                    if let Some(guard) = &mut a.guard {
                        term(guard, ns, scope, methods, &inner)?;
                    }
                    term(&mut a.result, ns, scope, methods, &inner)?;
                }
            }
            _ => (),
        }
        Ok(())
    }
    fn pattern(p: &neco_rs_parser::Pattern, bound: &mut HashSet<String>) {
        match p {
            neco_rs_parser::Pattern::Bind(n) => {
                bound.insert(n.clone());
            }
            neco_rs_parser::Pattern::Struct { fields, .. } => {
                for (_, p) in fields {
                    pattern(p, bound);
                }
            }
            neco_rs_parser::Pattern::Tuple(subpatterns)
            | neco_rs_parser::Pattern::Constructor { subpatterns, .. } => {
                for p in subpatterns {
                    pattern(p, bound);
                }
            }
            _ => (),
        }
    }
    fn branch(
        b: &mut neco_rs_parser::IfStatement,
        ns: &Namespace<'_>,
        scope: &Scope,
        methods: &HashMap<String, (DeclarationIdentity, String)>,
        bound: &HashSet<String>,
    ) -> Result<()> {
        term(&mut b.condition, ns, scope, methods, bound)?;
        rewrite_block(&mut b.then_block, ns, scope, methods, bound)?;
        match &mut b.else_branch {
            Some(neco_rs_parser::ElseBranch::Block(b)) => {
                rewrite_block(b, ns, scope, methods, bound)?
            }
            Some(neco_rs_parser::ElseBranch::If(b)) => branch(b, ns, scope, methods, bound)?,
            None => (),
        }
        Ok(())
    }
    fn loop_body(
        l: &mut neco_rs_parser::LoopStatement,
        ns: &Namespace<'_>,
        scope: &Scope,
        methods: &HashMap<String, (DeclarationIdentity, String)>,
        bound: &HashSet<String>,
    ) -> Result<()> {
        let mut inner = bound.clone();
        for p in &mut l.parameters {
            term(&mut p.binder.ty, ns, scope, methods, bound)?;
            term(&mut p.initial, ns, scope, methods, bound)?;
            inner.insert(p.binder.name.clone());
        }
        rewrite_block(&mut l.body, ns, scope, methods, &inner)
    }
    let mut inner = bound.clone();
    for s in &mut b.statements {
        match s {
            Statement::Let(l) => {
                if !l.inferred {
                    term(&mut l.ty, ns, scope, methods, &inner)?;
                }
                term(&mut l.value, ns, scope, methods, &inner)?;
                super::ContractUses::binding(&l.binder, &mut inner);
            }
            Statement::Return(t) | Statement::Expression(t) | Statement::Break(Some(t)) => {
                term(t, ns, scope, methods, &inner)?
            }
            Statement::Continue(ts) => {
                for t in ts {
                    term(t, ns, scope, methods, &inner)?;
                }
            }
            Statement::If(b) => branch(b, ns, scope, methods, &inner)?,
            Statement::Loop(l) => loop_body(l, ns, scope, methods, &inner)?,
            _ => (),
        }
    }
    if let Some(t) = &mut b.tail {
        term(t, ns, scope, methods, &inner)?;
    }
    Ok(())
}
fn substitute_term(t: &mut Term, name: &str, value: &Term) {
    let _ = walk_term(t, &mut |t| {
        if matches!(t,Term::Path(p) if p.token_keyword_package.is_none()&&p.segments.len()==1&&p.segments[0].lexeme==name)
        {
            *t = value.clone();
        }
        Ok(())
    });
}
fn walk_block(b: &mut Block, f: &mut impl FnMut(&mut Term) -> Result<()>) -> Result<()> {
    for s in &mut b.statements {
        match s {
            Statement::Let(l) => {
                walk_term(&mut l.ty, f)?;
                walk_term(&mut l.value, f)?;
            }
            Statement::Return(t) | Statement::Expression(t) | Statement::Break(Some(t)) => {
                walk_term(t, f)?
            }
            Statement::Continue(ts) => {
                for t in ts {
                    walk_term(t, f)?;
                }
            }
            Statement::If(b) => walk_if(b, f)?,
            Statement::Loop(l) => walk_loop(l, f)?,
            Statement::Item(_) | Statement::Break(None) => (),
        }
    }
    if let Some(t) = &mut b.tail {
        walk_term(t, f)?;
    }
    Ok(())
}
fn walk_if(
    b: &mut neco_rs_parser::IfStatement,
    f: &mut impl FnMut(&mut Term) -> Result<()>,
) -> Result<()> {
    walk_term(&mut b.condition, f)?;
    walk_block(&mut b.then_block, f)?;
    match &mut b.else_branch {
        Some(neco_rs_parser::ElseBranch::Block(b)) => walk_block(b, f)?,
        Some(neco_rs_parser::ElseBranch::If(b)) => walk_if(b, f)?,
        None => (),
    }
    Ok(())
}
fn walk_loop(
    l: &mut neco_rs_parser::LoopStatement,
    f: &mut impl FnMut(&mut Term) -> Result<()>,
) -> Result<()> {
    for p in &mut l.parameters {
        walk_term(&mut p.binder.ty, f)?;
        walk_term(&mut p.initial, f)?;
    }
    walk_block(&mut l.body, f)
}
fn walk_term(t: &mut Term, f: &mut impl FnMut(&mut Term) -> Result<()>) -> Result<()> {
    match t {
        Term::Tuple(xs) => {
            for x in xs {
                walk_term(x, f)?;
            }
        }
        Term::Group(t) | Term::TypedBinder(TypedBinder { ty: t, .. }) => walk_term(t, f)?,
        Term::Application { callee, arguments } => {
            walk_term(callee, f)?;
            for a in arguments {
                walk_term(a, f)?;
            }
        }
        Term::MethodCall { receiver, .. } | Term::FieldAccess { receiver, .. } => {
            walk_term(receiver, f)?
        }
        Term::StructLiteral { fields, .. } => {
            for field in fields {
                walk_term(&mut field.value, f)?;
            }
        }
        Term::Arrow(a) => {
            match &mut a.parameter {
                ArrowParameter::Binder(b) => walk_term(&mut b.ty, f)?,
                ArrowParameter::Domain(t) => walk_term(t, f)?,
            };
            walk_term(&mut a.result, f)?;
        }
        Term::Forall(a) => {
            walk_term(&mut a.binder.ty, f)?;
            walk_term(&mut a.body, f)?;
        }
        Term::Block(b) => walk_block(b, f)?,
        Term::If(b) => walk_if(b, f)?,
        Term::Loop(l) => walk_loop(l, f)?,
        Term::Match(m) => {
            walk_term(&mut m.scrutinee, f)?;
            for a in &mut m.arms {
                if let Some(guard) = &mut a.guard {
                    walk_term(guard, f)?;
                }
                walk_term(&mut a.result, f)?;
            }
        }
        _ => (),
    }
    f(t)
}
