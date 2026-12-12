//! Constructor provenance for runtime demand. Unknown scalar values remain
//! unknown: this walks checked identities without evaluating source code.
use super::*;
use neco_rs_parser::BindingPattern;
use std::collections::BTreeMap;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
enum Shape {
    #[default]
    Unknown,
    Variant(super::super::symbol::DeclarationIdentity, usize, Vec<Shape>),
    Tuple(Vec<Shape>),
    Struct(BTreeMap<String, Shape>),
}
impl CheckedFunction {
    pub fn with_demand(
        mut self,
        declarations: &super::super::source_types::TypeDeclarations,
        origins: &std::collections::HashMap<
            super::super::symbol::DeclarationIdentity,
            super::super::return_provenance::Origin,
        >,
    ) -> crate::Result<Self> {
        let mut demand = Demand {
            checked: &self,
            selected: Default::default(),
            origins,
        };
        demand.demand_node(self.root(), &mut BTreeMap::new(), declarations)?;
        self.selected_matches = demand.selected;
        Ok(self)
    }
}
struct Demand<'a> {
    checked: &'a CheckedFunction,
    origins: &'a std::collections::HashMap<
        super::super::symbol::DeclarationIdentity,
        super::super::return_provenance::Origin,
    >,
    selected: std::collections::HashMap<CheckedNodeId, usize>,
}
impl Demand<'_> {
    fn demand_node(
        &mut self,
        id: CheckedNodeId,
        env: &mut BTreeMap<String, Shape>,
        declarations: &super::super::source_types::TypeDeclarations,
    ) -> crate::Result<Shape> {
        let node = &self.checked.nodes()[id.0];
        if let Some(ResolvedCall::Constructor {
            declaration,
            variant,
        }) = self.checked.call(id).cloned()
        {
            let fields = node
                .children
                .iter()
                .map(|child| self.demand_node(*child, env, declarations))
                .collect::<crate::Result<_>>()?;
            return Ok(Shape::Variant(declaration, variant, fields));
        }
        if let Some(ResolvedCall::Function(declaration)) = self.checked.call(id) {
            let fields = node
                .children
                .iter()
                .map(|child| self.demand_node(*child, &mut env.clone(), declarations))
                .collect::<crate::Result<Vec<_>>>()?;
            if let Some(origin) = self.origins.get(declaration) {
                return Ok(origin_shape(origin, &fields));
            }
            return Ok(Shape::Unknown);
        }
        match &node.kind {
            CheckedNodeKind::Block(_) => {
                let mut scoped = env.clone();
                let mut result = Shape::Unknown;
                for child in &node.children {
                    result = self.demand_node(*child, &mut scoped, declarations)?;
                }
                Ok(result)
            }
            CheckedNodeKind::Statement(Statement::Let(binding)) => {
                let shape = self.demand_node(node.children[0], env, declarations)?;
                bind(&binding.binder, shape, env);
                Ok(Shape::Unknown)
            }
            CheckedNodeKind::Branch(_) => {
                self.demand_node(node.children[0], &mut env.clone(), declarations)?;
                let mut shapes = Vec::new();
                for child in self
                    .checked
                    .demanded_children(id, declarations)
                    .into_iter()
                    .skip(1)
                {
                    shapes.push(self.demand_node(child, &mut env.clone(), declarations)?);
                }
                Ok(same(&shapes))
            }
            CheckedNodeKind::Loop(_) => {
                // Loop-carried bindings require a fixed point; no initial-state
                // constructor proof may escape into a subsequent iteration.
                let mut unknown = env.keys().map(|n| (n.clone(), Shape::Unknown)).collect();
                for child in &node.children {
                    self.demand_node(*child, &mut unknown, declarations)?;
                }
                Ok(Shape::Unknown)
            }
            CheckedNodeKind::Expression(term) => match super::super::ungroup(term) {
                Term::Path(path) if self.checked.call(id).is_none() => {
                    let name = path
                        .segments
                        .iter()
                        .map(|s| s.lexeme.as_str())
                        .collect::<Vec<_>>()
                        .join("::");
                    Ok(env.get(&name).cloned().unwrap_or_default())
                }
                Term::Block(_) | Term::If(_) | Term::Loop(_) => {
                    self.demand_node(node.children[0], env, declarations)
                }
                Term::Tuple(_) => Ok(Shape::Tuple(
                    node.children
                        .iter()
                        .map(|child| self.demand_node(*child, env, declarations))
                        .collect::<crate::Result<_>>()?,
                )),
                Term::StructLiteral { fields, .. } => {
                    let mut result = BTreeMap::new();
                    for (field, child) in fields.iter().zip(&node.children) {
                        result.insert(
                            field.name.clone(),
                            self.demand_node(*child, env, declarations)?,
                        );
                    }
                    Ok(Shape::Struct(result))
                }
                Term::FieldAccess { field, .. } => {
                    match self.demand_node(node.children[0], env, declarations)? {
                        Shape::Struct(fields) => Ok(fields.get(field).cloned().unwrap_or_default()),
                        _ => Ok(Shape::Unknown),
                    }
                }
                Term::Match(_) => {
                    let value = self.demand_node(node.children[0], env, declarations)?;
                    let patterns = self.checked.patterns(id).unwrap();
                    let mut selected = None;
                    for (index, pattern) in patterns.iter().enumerate() {
                        if self.checked.has_match_guards(id) {
                            break;
                        }
                        match matches(pattern, &value, declarations)? {
                            Some(true) => {
                                selected = Some(index);
                                break;
                            }
                            Some(false) => (),
                            None => break,
                        }
                    }
                    if let Some(index) = selected {
                        self.selected.insert(id, index);
                    }
                    let mut shapes = Vec::new();
                    let arms = match self.selected.get(&id) {
                        Some(index) => vec![(*index, node.children[*index + 1])],
                        None => node.children.iter().skip(1).copied().enumerate().collect(),
                    };
                    for (index, child) in arms {
                        let mut scoped = env.clone();
                        pattern_bind(&patterns[index], &value, &mut scoped, declarations)?;
                        if let Some(Some(guard)) = self.checked.match_guards(id).get(index) {
                            self.demand_node(*guard, &mut scoped.clone(), declarations)?;
                        }
                        shapes.push(self.demand_node(child, &mut scoped, declarations)?);
                    }
                    Ok(same(&shapes))
                }
                _ => {
                    for child in &node.children {
                        self.demand_node(*child, &mut env.clone(), declarations)?;
                    }
                    Ok(Shape::Unknown)
                }
            },
            _ => {
                for child in &node.children {
                    self.demand_node(*child, env, declarations)?;
                }
                Ok(Shape::Unknown)
            }
        }
    }
}
fn origin_shape(origin: &super::super::return_provenance::Origin, arguments: &[Shape]) -> Shape {
    use super::super::return_provenance::{Field, Origin as O};
    match origin {
        O::Parameters(indices) => same(
            &indices
                .iter()
                .map(|i| arguments.get(*i).cloned().unwrap_or_default())
                .collect::<Vec<_>>(),
        ),
        O::Projected(places) => same(
            &places
                .iter()
                .map(|(i, path)| {
                    let mut shape = arguments.get(*i).cloned().unwrap_or_default();
                    for field in path {
                        shape = match (shape, field) {
                            (Shape::Struct(fields), Field::Name(n)) => {
                                fields.get(n).cloned().unwrap_or_default()
                            }
                            (Shape::Tuple(fields), Field::Index(i)) => {
                                fields.get(*i).cloned().unwrap_or_default()
                            }
                            _ => Shape::Unknown,
                        };
                    }
                    shape
                })
                .collect::<Vec<_>>(),
        ),
        O::Struct(fields) => Shape::Struct(
            fields
                .iter()
                .map(|(n, v)| (n.clone(), origin_shape(v, arguments)))
                .collect(),
        ),
        O::Tuple(fields) => {
            Shape::Tuple(fields.iter().map(|v| origin_shape(v, arguments)).collect())
        }
        _ => Shape::Unknown,
    }
}
fn same(shapes: &[Shape]) -> Shape {
    shapes
        .first()
        .filter(|first| shapes.iter().all(|s| s == *first))
        .cloned()
        .unwrap_or_default()
}
fn bind(pattern: &BindingPattern, value: Shape, env: &mut BTreeMap<String, Shape>) {
    match pattern {
        BindingPattern::Name(name) => {
            env.insert(name.clone(), value);
        }
        BindingPattern::Wildcard => (),
        BindingPattern::Tuple(patterns) => {
            for (index, pattern) in patterns.iter().enumerate() {
                let value = match &value {
                    Shape::Tuple(fields) => fields.get(index).cloned().unwrap_or_default(),
                    _ => Shape::Unknown,
                };
                bind(pattern, value, env);
            }
        }
        BindingPattern::Struct { fields, .. } => {
            for (name, pattern) in fields {
                let field = match &value {
                    Shape::Struct(fields) => fields.get(name).cloned().unwrap_or_default(),
                    _ => Shape::Unknown,
                };
                bind(pattern, field, env);
            }
        }
    }
}
fn matches(
    pattern: &ResolvedPattern,
    value: &Shape,
    declarations: &super::super::source_types::TypeDeclarations,
) -> crate::Result<Option<bool>> {
    match pattern {
        ResolvedPattern::Product { fields, names } => {
            let values = match value {
                Shape::Tuple(vs) if names.is_empty() => vs.clone(),
                Shape::Struct(vs) => names
                    .iter()
                    .map(|n| vs.get(n).cloned().unwrap_or_default())
                    .collect(),
                _ => vec![Shape::Unknown; fields.len()],
            };
            let mut unknown = false;
            for (p, v) in fields.iter().zip(values) {
                match matches(p, &v, declarations)? {
                    Some(false) => return Ok(Some(false)),
                    None => unknown = true,
                    _ => (),
                }
            }
            Ok((!unknown).then_some(true))
        }
        ResolvedPattern::Wildcard | ResolvedPattern::Binding(_) => Ok(Some(true)),
        ResolvedPattern::Constructor {
            declaration,
            variant,
            fields,
        } => {
            let Shape::Variant(actual, tag, values) = value else {
                return Ok(None);
            };
            if actual != declaration || tag != variant {
                return Ok(Some(false));
            }
            let nominal = declarations.nominal_identity(declaration)?;
            let mut unknown = false;
            for (pattern, slot) in fields
                .iter()
                .zip(declarations.pattern_slots(nominal, *variant)?)
            {
                let result = matches(
                    pattern,
                    &slot
                        .and_then(|i| values.get(i))
                        .cloned()
                        .unwrap_or_default(),
                    declarations,
                )?;
                match result {
                    Some(false) => return Ok(Some(false)),
                    None => unknown = true,
                    _ => (),
                }
            }
            Ok((!unknown).then_some(true))
        }
    }
}
fn pattern_bind(
    pattern: &ResolvedPattern,
    value: &Shape,
    env: &mut BTreeMap<String, Shape>,
    declarations: &super::super::source_types::TypeDeclarations,
) -> crate::Result<()> {
    match pattern {
        ResolvedPattern::Product { fields, names } => {
            for (i, p) in fields.iter().enumerate() {
                let v = match value {
                    Shape::Tuple(vs) if names.is_empty() => vs.get(i),
                    Shape::Struct(vs) => names.get(i).and_then(|n| vs.get(n)),
                    _ => None,
                }
                .cloned()
                .unwrap_or_default();
                pattern_bind(p, &v, env, declarations)?;
            }
        }
        ResolvedPattern::Wildcard => (),
        ResolvedPattern::Binding(name) => {
            env.insert(name.clone(), value.clone());
        }
        ResolvedPattern::Constructor {
            declaration,
            variant,
            fields,
        } => {
            let nominal = declarations.nominal_identity(declaration)?;
            for (pattern, slot) in fields
                .iter()
                .zip(declarations.pattern_slots(nominal, *variant)?)
            {
                let field = match value {
                    Shape::Variant(actual, tag, values)
                        if actual == declaration && tag == variant =>
                    {
                        slot.and_then(|i| values.get(i))
                            .cloned()
                            .unwrap_or_default()
                    }
                    _ => Shape::Unknown,
                };
                pattern_bind(pattern, &field, env, declarations)?;
            }
        }
    }
    Ok(())
}
