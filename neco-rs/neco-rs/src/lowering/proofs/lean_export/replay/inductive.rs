use super::{
    Declaration, DeclarationKind, Expansion, Replay, ReplayExpression, array, global_name, ids,
    spend_occurrences, universe,
};
use crate::lowering::proofs::inductives::mentions_replayed_family;
use crate::lowering::proofs::kernel::{
    Elimination, Expr, KResult, Kernel, KernelContext, Level, NaturalNumbers, Projection, Sort, apply,
    fresh_for_comparison, spine, substitute,
};
use neco_rs_json::{JsonEntry, JsonValue};
use std::collections::BTreeSet;
use std::sync::Arc;

mod equality;
mod nested;

type Binder = (u64, Expr);
type WrapBinder = fn(u64, Arc<Expr>, Arc<Expr>) -> Expr;

struct Constructor {
    name: u32,
    ty: Expr,
    fields: Vec<Binder>,
    recursive_fields: Vec<RecursiveField>,
    fields_determined_by_indices_or_proof: bool,
    result_indices: Vec<Expr>,
    minor: Binder,
    motive_on_value: Expr,
}

struct RecursiveField {
    id: u64,
    arguments: Vec<Binder>,
    indices: Vec<Expr>,
}

impl RecursiveField {
    fn on_child(&self, function: Expr, binder: WrapBinder) -> Expr {
        let child = apply_binders(Expr::Var(self.id), &self.arguments);
        wrap(
            binder,
            &self.arguments,
            apply(apply_terms(function, &self.indices), child),
        )
    }
}

struct CheckedFields {
    fields: Vec<Binder>,
    recursive_fields: Vec<RecursiveField>,
    result_indices: Vec<Expr>,
    fields_determined_by_indices_or_proof: bool,
}

impl Constructor {
    fn branch(&self, recursor: &Expr, prefix: &[Binder]) -> Expr {
        let mut body = apply_binders(Expr::Var(self.minor.0), &self.fields);
        if !self.recursive_fields.is_empty() {
            let recur = apply_binders(recursor.clone(), prefix);
            for field in &self.recursive_fields {
                body = apply(body, field.on_child(recur.clone(), Expr::Lambda));
            }
        }
        body
    }
}

impl Replay<'_> {
    pub(super) fn inductive(&mut self, group: &[JsonEntry]) -> KResult<()> {
        let family = singleton(group, "types")?;
        let family_name = self.name_id(family, "name")?;
        let name = self.display_name(family_name);
        let result = if name == "Eq" {
            self.check_equality(group, family, family_name)
        } else if number(family, "numNested")? > 0 {
            self.check_nested(group, family, family_name)
        } else {
            self.check_inductive(group, family, family_name)
        };
        result.map_err(|error| format!("{name}: {error}"))?;
        self.inductive_constructors
            .insert(family_name, ids(family, "ctors")?);
        Ok(())
    }

    fn compact_inductive_claim_limit(
        &self,
        fields: &[JsonEntry],
        field: &str,
        ordinary_limit: usize,
    ) -> usize {
        // Each claim can repeat the large family telescope, the constructor
        // fields and the motive. Bound its raw graph before giving the shared
        // importer more logical occurrences. Its visit and depth limits are
        // independent of the logical tree size.
        const LIMIT: usize = 8_388_608;
        let size = || {
            let root = number(fields, field).ok()?;
            self.raw_expression_size_bounded(root, super::MAX_COMPACT_INDUCTIVE_TYPE_RAW_NODES)
        };
        if ordinary_limit < LIMIT && size().is_some_and(|size| {
            matches!(size.logical_occurrences_le, [count, 0, 0, 0, 0]
                if count > ordinary_limit as u64 && count <= LIMIT as u64)
        }) {
            LIMIT
        } else {
            ordinary_limit
        }
    }

    fn family_telescope(
        &mut self,
        kernel: &mut Kernel,
        mut tail: Expr,
        parameter_count: usize,
        index_count: usize,
    ) -> KResult<(Vec<Binder>, Level)> {
        let count = parameter_count
            .checked_add(index_count)
            .ok_or("inductive telescope length overflow")?;
        let mut binders: Vec<Binder> = Vec::new();
        let mut scope = None;
        for _ in 0..count {
            if !matches!(tail, Expr::Pi(..)) {
                tail = kernel.whnf_in(&tail, telescope_scope(&mut scope, &binders))?;
            }
            let Expr::Pi(mut id, domain, mut body) = tail else {
                return Err("short inductive telescope".into());
            };
            if let Some(scope) = &mut scope {
                if scope.contains_key(&id) {
                    let fresh = fresh_for_comparison([domain.as_ref(), body.as_ref()], scope)?;
                    body = Arc::new(substitute(&body, id, &Expr::Var(fresh)));
                    id = fresh;
                }
                scope.insert(id, domain.as_ref().clone());
            }
            binders.push((id, Arc::unwrap_or_clone(domain)));
            tail = Arc::unwrap_or_clone(body);
        }
        if !matches!(tail, Expr::Sort(_)) {
            tail = kernel.whnf_in(&tail, telescope_scope(&mut scope, &binders))?;
        }
        let Expr::Sort(Sort::Lean(level)) = tail else {
            return Err("inductive family must end in a Lean sort".into());
        };
        if let Some(scope) = &scope {
            // Derived constructor and motive binders must also avoid identities
            // introduced while normalizing the family's telescope.
            self.next_binder = self.next_binder.max(fresh_for_comparison([], scope)?);
        }
        Ok((binders, level))
    }

    fn check_inductive(
        &mut self,
        group: &[JsonEntry],
        family: &[JsonEntry],
        family_name: u32,
    ) -> KResult<()> {
        let rec = singleton(group, "recs")?;
        let rec_name = self.name_id(rec, "name")?;
        let ctors = objects(group, "ctors")?;
        let rules = objects(rec, "rules")?;
        let mut names = BTreeSet::from([family_name]);
        if !names.insert(rec_name) {
            return Err("inductive and recursor names must be distinct".into());
        }
        let ctor_names = ctors
            .iter()
            .map(|ctor| {
                let name = self.name_id(ctor, "name")?;
                if !names.insert(name) {
                    return Err("constructor declaration names must be distinct".into());
                }
                Ok(name)
            })
            .collect::<KResult<Vec<_>>>()?;
        for name in names {
            self.require_fresh_name(name)?;
        }

        let parameter_count = number(family, "numParams")? as usize;
        let index_count = number(family, "numIndices")? as usize;
        let universe_params = self.parameters(family)?;
        let rec_universes = self.parameters(rec)?;
        flags_false(family, &["isUnsafe"])?;
        let JsonValue::Boolean(reflexive) = super::field(family, "isReflexive")? else {
            return Err("expected boolean isReflexive flag".into());
        };
        let JsonValue::Boolean(recursive) = super::field(family, "isRec")? else {
            return Err("expected boolean isRec flag".into());
        };
        flags_false(rec, &["isUnsafe"])?;
        let JsonValue::Boolean(k_enabled) = super::field(rec, "k")? else {
            return Err("expected boolean recursor k flag".into());
        };
        if number(family, "numNested")? != 0
            || ids(family, "all")? != [family_name]
            || ids(family, "ctors")? != ctor_names
            || ids(rec, "all")? != [family_name]
            || number(rec, "numParams")? as usize != parameter_count
            || number(rec, "numIndices")? as usize != index_count
            || number(rec, "numMotives")? != 1
            || rules.len() != ctors.len()
            || number(rec, "numMinors")? as usize != ctors.len()
        {
            return Err("unsupported or inconsistent inductive metadata".into());
        }

        let (family_ty, family_occurrences, family_type_limit) = self
            .inductive_type(family, &universe_params, super::MAX_EXPANDED_NODES)
            .map_err(|error| format!("family type: {error}"))?;
        let shared_family = family_occurrences > super::MAX_EXPANDED_NODES;
        let mut kernel = self.kernel();
        // The family, constructors and derived recursor share dependent
        // telescopes. Reuse checked judgments even when those telescopes
        // introduce fresh names for the same local bindings.
        kernel.memoize_lean_inductive_judgments();
        let mut context = KernelContext::new();
        kernel.sort(&family_ty, &mut context)?;
        let (mut binders, family_level) =
            self.family_telescope(&mut kernel, family_ty.clone(), parameter_count, index_count)?;
        let indices = binders.split_off(parameter_count);
        let parameters = binders;
        let long_telescope = parameters.len() >= 16;
        let type_limit = if long_telescope {
            super::MAX_UNSHARED_RECURSOR_BODY_NODES
        } else {
            super::MAX_UNSHARED_INDUCTIVE_NODES
        };
        let universe_args: Vec<_> = universe_params
            .iter()
            .map(|&id| Level::variable(universe(id)))
            .collect();
        let family_decl = Declaration::with_shape_limit(
            universe_params.clone(), family_ty, None, family_type_limit,
        )?;
        let family_ref = family_decl.reference(family_name, universe_args.clone())?;
        let family_applied =
            apply_binders(apply_binders(family_ref.clone(), &parameters), &indices);
        self.publish(family_name, family_decl, DeclarationKind::Inductive)?;

        let motive = self.fresh();
        let major = self.fresh();
        let mut constructors = Vec::new();
        for (index, ((ctor, rule), name)) in
            ctors.into_iter().zip(&rules).zip(ctor_names).enumerate()
        {
            flags_false(ctor, &["isUnsafe"])?;
            let field_count = number(ctor, "numFields")? as usize;
            if number(ctor, "cidx")? as usize != index
                || number(ctor, "induct")? != family_name
                || ids(ctor, "levelParams")? != universe_params
                || number(ctor, "numParams")? as usize != parameter_count
                || number(rule, "ctor")? != name
                || number(rule, "nfields")? as usize != field_count
            {
                return Err("inconsistent constructor or recursor rule order and arity".into());
            }
            let constructor_type_limit = if shared_family {
                self.compact_inductive_claim_limit(ctor, "type", type_limit)
            } else {
                type_limit
            };
            let (ty, _, constructor_type_limit) = self
                .expand_inductive_term(ctor, "type", &universe_params, constructor_type_limit, true)
                .map_err(|error| format!("constructor type: {error}"))?;
            kernel.sort(&ty, &mut context)?;
            // Re-expanding pays for itself on long parameter prefixes. The
            // original checked type is still used to publish the constructor.
            let aligned_ty = if long_telescope {
                self.aligned_constructor_type(
                    number(ctor, "type")?,
                    &universe_params,
                    &parameters,
                    constructor_type_limit,
                )?
            } else {
                ty.clone()
            };
            let CheckedFields {
                fields,
                recursive_fields,
                result_indices,
                fields_determined_by_indices_or_proof,
            } = check_constructor(
                &mut kernel,
                aligned_ty,
                &parameters,
                &family_ref,
                &family_level,
                index_count,
                field_count,
            )?;
            let declaration = Declaration::with_shape_limit(
                universe_params.clone(),
                ty.clone(),
                None,
                constructor_type_limit,
            )?;
            let ctor_ref = declaration.reference(name, universe_args.clone())?;
            let ctor_applied = apply_binders(apply_binders(ctor_ref, &parameters), &fields);
            self.publish(name, declaration, DeclarationKind::Constructor)?;
            let motive_on_value = apply(
                apply_terms(Expr::Var(motive), &result_indices),
                ctor_applied,
            );
            let mut minor_binders = fields.clone();
            minor_binders.extend(
                recursive_fields
                    .iter()
                    .map(|field| (self.fresh(), field.on_child(Expr::Var(motive), Expr::Pi))),
            );
            let minor = (
                self.fresh(),
                wrap(Expr::Pi, &minor_binders, motive_on_value.clone()),
            );
            constructors.push(Constructor {
                name,
                ty,
                fields,
                recursive_fields,
                fields_determined_by_indices_or_proof,
                result_indices,
                minor,
                motive_on_value,
            });
        }

        if *recursive
            != constructors
                .iter()
                .any(|ctor| !ctor.recursive_fields.is_empty())
        {
            return Err("isRec flag disagrees with the checked constructor fields".into());
        }
        if *reflexive
            != constructors
                .iter()
                .flat_map(|ctor| &ctor.recursive_fields)
                .any(|field| !field.arguments.is_empty())
        {
            return Err("isReflexive flag disagrees with the checked constructor fields".into());
        }
        let large_elimination = family_level.is_positive()
            || match constructors.as_slice() {
                [] => true,
                [ctor] => ctor.fields_determined_by_indices_or_proof,
                _ => false,
            };
        let motive_level = if large_elimination {
            if rec_universes.get(1..) != Some(&universe_params) {
                return Err("expected a motive universe for the recursor".into());
            }
            Level::variable(universe(rec_universes[0]))
        } else {
            if family_level != Level::number(0) {
                return Err("inductive sort is not known to be Prop or positive".into());
            }
            if rec_universes != universe_params {
                return Err("propositional recursor requires a propositional motive".into());
            }
            Level::number(0)
        };
        let lean_k = if *k_enabled {
            match constructors.as_slice() {
                [ctor] if family_level == Level::number(0) && ctor.fields.is_empty() => {
                    Some(ctor.result_indices.iter().cloned()
                        .zip(indices.iter().map(|(id, _)| Expr::Var(*id)))
                        .collect())
                }
                _ => return Err("Lean K elimination requires a singleton proposition with no constructor fields".into()),
            }
        } else {
            None
        };
        let mut motive_binders = indices.clone();
        motive_binders.push((major, family_applied.clone()));
        let motive_ty = wrap(
            Expr::Pi,
            &motive_binders,
            Expr::Sort(Sort::Lean(motive_level)),
        );
        let mut prefix = parameters;
        prefix.push((motive, motive_ty));
        prefix.extend(constructors.iter().map(|ctor| ctor.minor.clone()));
        let fixed = self.fresh();
        let branches = constructors
            .iter()
            .map(|ctor| {
                if !*recursive {
                    Expr::Var(ctor.minor.0)
                } else {
                    wrap(
                        Expr::Lambda,
                        &ctor.fields,
                        ctor.branch(&Expr::Var(fixed), &prefix),
                    )
                }
            })
            .collect();
        let mut rec_binders = prefix.clone();
        rec_binders.extend(indices.iter().cloned());
        rec_binders.push((major, family_applied));
        let rec_ty = wrap(
            Expr::Pi,
            &rec_binders,
            apply(apply_binders(Expr::Var(motive), &indices), Expr::Var(major)),
        );
        let rec_body = wrap(
            Expr::Lambda,
            &rec_binders,
            Expr::Eliminate(Box::new(Elimination {
                family: Box::new(family_ref.clone()),
                parameters: parameter_count,
                equality: false,
                lean_k,
                lean_large_elimination: large_elimination,
                constructors: constructors
                    .iter()
                    .map(|ctor| (global_name(ctor.name), ctor.ty.clone()))
                    .collect(),
                motive: Box::new(Expr::Var(motive)),
                scrutinee: Box::new(Expr::Var(major)),
                branches,
            })),
        );

        let rec_body = if *recursive {
            Expr::Fix(fixed, Arc::new(rec_ty.clone()), Arc::new(rec_body))
        } else {
            rec_body
        };
        let rec_type_limit = if shared_family {
            self.compact_inductive_claim_limit(rec, "type", type_limit)
        } else {
            type_limit
        };
        let (claimed_ty, type_occurrences, type_limit) = self
            .expand_inductive_term(rec, "type", &rec_universes, rec_type_limit, true)
            .map_err(|error| format!("recursor type: {error}"))?;
        kernel.sort(&claimed_ty, &mut context)?;
        if !kernel.equal(&claimed_ty, &rec_ty)? {
            return Err("recursor type disagrees with the derived type".into());
        }
        // The result type and the telescope recur in the derived body and
        // exported rules. A checked recursor type occupying half the usual
        // body budget can already exhaust it when those types are repeated.
        let default_body_limit = super::MAX_UNSHARED_RECURSOR_BODY_NODES;
        let body_limit = if long_telescope || type_occurrences >= default_body_limit / 2 {
            2 * type_limit
        } else {
            default_body_limit
        };
        let rec_decl = Declaration::with_inductive_body(
            rec_universes.clone(),
            rec_ty,
            rec_body,
            type_limit,
            body_limit,
        )
        .map_err(|error| format!("derived recursor declaration: {error}"))?;
        kernel.check(rec_decl.body.as_ref().unwrap(), &rec_decl.ty, &mut context)?;

        // Exported recursive equations mention the recursor being declared.
        // Compare them with an opaque self reference, so only the separately
        // checked, structurally decreasing body contributes computation.
        let header = Declaration {
            parameters: rec_decl.parameters.clone(),
            ty: Arc::clone(&rec_decl.ty),
            body: None,
        };
        let rec_levels = rec_universes
            .iter()
            .map(|id| Level::variable(universe(*id)))
            .collect();
        let opaque = header.reference(rec_name, rec_levels)?;
        if *recursive {
            self.declarations.insert(rec_name, header);
        }
        for (ctor, rule) in constructors.iter().zip(rules) {
            let mut rule_binders = prefix.clone();
            rule_binders.extend(ctor.fields.iter().cloned());
            let rule_ty = wrap(Expr::Pi, &rule_binders, ctor.motive_on_value.clone());
            let expected_rule = wrap(Expr::Lambda, &rule_binders, ctor.branch(&opaque, &prefix));
            let rule_limit = if shared_family {
                self.compact_inductive_claim_limit(rule, "rhs", body_limit)
            } else {
                body_limit
            };
            let (claimed, _, _) = self
                .expand_inductive_term(rule, "rhs", &rec_universes, rule_limit, true)
                .map_err(|error| format!("recursor rule: {error}"))?;
            kernel
                .check(&claimed, &rule_ty, &mut context)
                .map_err(|error| format!("recursor rule has the wrong type: {error}"))?;
            if !kernel.equal(&claimed, &expected_rule)? {
                return Err("recursor rule disagrees with the derived computation".into());
            }
        }
        if *recursive {
            self.declarations.remove(&rec_name);
        }
        self.publish(rec_name, rec_decl, DeclarationKind::Recursor)?;
        if self.display_name(family_name) == "Nat"
            && parameter_count == 0
            && index_count == 0
            && universe_params.is_empty()
            && family_level == Level::number(1)
            && let [zero, succ] = constructors.as_slice()
            && self.display_name(zero.name) == "Nat.zero"
            && self.display_name(succ.name) == "Nat.succ"
            && zero.fields.is_empty()
            && let [(child, _)] = succ.fields.as_slice()
            && matches!(succ.recursive_fields.as_slice(), [field] if field.id == *child)
        {
            self.natural_numbers = Some(
                NaturalNumbers {
                    family: family_ref,
                    zero: self.declarations[&zero.name].reference(zero.name, vec![])?,
                    successor: self.declarations[&succ.name].reference(succ.name, vec![])?,
                }
                .into(),
            );
        }
        if let [ctor] = constructors.as_slice()
            && !*recursive
            && index_count == 0
        {
            let ordinary = family_level.is_positive() || ctor.fields_determined_by_indices_or_proof;
            // The kernel checks that the field and its telescope prefix
            // are proof-valued before admitting propositional projection.
            let proof_only =
                !ordinary && family_level == Level::number(0) && !ctor.fields.is_empty();
            if !ordinary && !proof_only {
                return Ok(());
            }
            drop(kernel);
            let info = Arc::new(Projection {
                family: global_name(family_name),
                constructor: global_name(ctor.name),
                universes: universe_params.iter().map(|&id| universe(id)).collect(),
                parameters: parameter_count,
                fields: ctor.fields.len(),
                proof_only,
                constructor_type: ctor.ty.clone(),
            });
            // A fieldless structure needs no projections for eta, even
            // when its universe is a parameter.
            if family_level.is_positive() || ctor.fields.is_empty() {
                Arc::make_mut(&mut self.structure_constructors)
                    .insert(info.constructor.clone(), info.clone());
            }
            if ctor.fields.is_empty() {
                Arc::make_mut(&mut self.fieldless_type_heads)
                    .insert(info.family.clone(), info.parameters);
            }
            self.projections.insert(family_name, info);
        }
        Ok(())
    }
}

fn flags_false(fields: &[JsonEntry], flags: &[&str]) -> KResult<()> {
    for flag in flags {
        if super::field(fields, flag)? != &JsonValue::Boolean(false) {
            return Err(format!("unsupported inductive flag {flag}"));
        }
    }
    Ok(())
}

fn objects<'a>(fields: &'a [JsonEntry], key: &str) -> KResult<Vec<&'a [JsonEntry]>> {
    array(fields, key)?.iter().map(super::object).collect()
}

impl Replay<'_> {
    fn aligned_constructor_type(
        &mut self,
        mut id: u32,
        universes: &[u32],
        parameters: &[Binder],
        occurrence_limit: usize,
    ) -> KResult<Expr> {
        let mut expansion = Expansion::inductive_term(occurrence_limit);
        let mut depth = expansion.depth_limit;
        let mut binders = Vec::with_capacity(parameters.len());
        let mut domains = Vec::with_capacity(parameters.len());
        for (parameter, _) in parameters {
            let (domain, body) = loop {
                depth = expansion.descend(depth)?;
                expansion.visit_term()?;
                spend_occurrences(&mut expansion.unshared_nodes, 1)?;
                expansion.materialize_term()?;
                match self.expressions.get(id as usize) {
                    Some(ReplayExpression::Pi { ty, body }) => break (*ty, *body),
                    Some(ReplayExpression::Metadata(inner)) => id = *inner,
                    _ => return Err("missing constructor parameter".into()),
                }
            };
            let domain = self.expression(domain, universes, &mut binders, depth, &mut expansion)?;
            domains.push((*parameter, domain));
            binders.push(*parameter);
            // This expansion owns its memo. The distinct family IDs identify
            // each prefix, and are disjoint from fresh IDs in its descendants.
            expansion.binder_scope = Some(*parameter);
            id = body;
        }
        let mut tail = self.expression(id, universes, &mut binders, depth, &mut expansion)?;
        for (binder, domain) in domains.into_iter().rev() {
            tail = Expr::Pi(binder, Arc::new(domain), Arc::new(tail));
        }
        Ok(tail)
    }
}

fn check_constructor(
    kernel: &mut Kernel,
    mut ty: Expr,
    parameters: &[Binder],
    family: &Expr,
    family_level: &Level,
    index_count: usize,
    field_count: usize,
) -> KResult<CheckedFields> {
    let mut context = KernelContext::new();
    for (parameter, expected) in parameters {
        let Expr::Pi(binder, domain, body) = ty else {
            return Err("missing constructor parameter".into());
        };
        if !kernel.equal_in(&domain, expected, &mut context)? {
            return Err("constructor parameter type disagrees with the family".into());
        }
        context.insert(*parameter, expected.clone());
        ty = if binder == *parameter {
            Arc::unwrap_or_clone(body)
        } else {
            substitute(&body, binder, &Expr::Var(*parameter))
        };
    }
    let (fields, result) = take_pis(ty, field_count)?;
    let Expr::Global(family_name, universes, _, None) = family else {
        return Err("invalid inductive family head".into());
    };
    let result_indices = family_indices(&result, family_name, universes, parameters, index_count)
        .ok_or("constructor must return the family at its uniform parameters")?;
    let mut recursive_fields = Vec::new();
    let mut fields_determined_by_indices_or_proof = true;
    for (id, ty) in &fields {
        if mentions_replayed_family(ty, family_name) {
            let mut arguments = Vec::new();
            let mut result = ty;
            while let Expr::Pi(binder, domain, body) = result {
                if mentions_replayed_family(domain, family_name) {
                    return Err("constructor function field violates strict positivity".into());
                }
                arguments.push((*binder, (**domain).clone()));
                result = body;
            }
            let indices = family_indices(result, family_name, universes, parameters, index_count)
                .ok_or("constructor violates the direct strict positivity restriction")?;
            recursive_fields.push(RecursiveField {
                id: *id,
                arguments,
                indices,
            });
        }
        let Sort::Lean(field_level) = kernel.sort(ty, &mut context)? else {
            return Err("expected Lean constructor field type".into());
        };
        fields_determined_by_indices_or_proof &= field_level == Level::number(0)
            || result_indices
                .iter()
                .any(|index| matches!(index, Expr::Var(var) if id == var));
        if *family_level != Level::number(0) && !field_level.bounded_by(family_level)? {
            return Err("constructor field sort exceeds the family sort".into());
        }
        context.insert(*id, ty.clone());
    }
    Ok(CheckedFields {
        fields,
        recursive_fields,
        result_indices,
        fields_determined_by_indices_or_proof,
    })
}

fn family_indices(
    term: &Expr,
    family: &str,
    universe_args: &[Level],
    parameters: &[Binder],
    index_count: usize,
) -> Option<Vec<Expr>> {
    let (head, args) = spine(term);
    if !matches!(head, Expr::Global(name, levels, _, None) if name == family && levels == universe_args)
        || args.len() != parameters.len() + index_count
        || !args
            .iter()
            .zip(parameters)
            .all(|(arg, (id, _))| matches!(arg, Expr::Var(v) if v == id))
    {
        return None;
    }
    let indices = &args[parameters.len()..];
    if indices
        .iter()
        .any(|index| mentions_replayed_family(index, family))
    {
        return None;
    }
    Some(indices.iter().map(|index| (**index).clone()).collect())
}

fn telescope_scope<'a>(
    scope: &'a mut Option<KernelContext>,
    binders: &[Binder],
) -> &'a mut KernelContext {
    scope.get_or_insert_with(|| {
        let mut context = KernelContext::new();
        for (id, domain) in binders {
            context.insert(*id, domain.clone());
        }
        context
    })
}

fn take_pis(mut ty: Expr, count: usize) -> KResult<(Vec<Binder>, Expr)> {
    let mut binders = Vec::new();
    for _ in 0..count {
        let Expr::Pi(id, domain, body) = ty else {
            return Err("short inductive telescope".into());
        };
        binders.push((id, Arc::unwrap_or_clone(domain)));
        ty = Arc::unwrap_or_clone(body);
    }
    Ok((binders, ty))
}

fn wrap(binder: WrapBinder, binders: &[Binder], result: Expr) -> Expr {
    binders.iter().rev().fold(result, |body, (id, ty)| {
        binder(*id, Arc::new(ty.clone()), Arc::new(body))
    })
}

fn apply_terms(head: Expr, terms: &[Expr]) -> Expr {
    terms.iter().cloned().fold(head, apply)
}

fn apply_binders(head: Expr, binders: &[Binder]) -> Expr {
    binders
        .iter()
        .fold(head, |head, (id, _)| apply(head, Expr::Var(*id)))
}

fn singleton<'a>(fields: &'a [JsonEntry], key: &str) -> KResult<&'a [JsonEntry]> {
    let [entry] = array(fields, key)? else {
        return Err(format!("expected one entry in inductive {key}"));
    };
    super::object(entry)
}

fn number(fields: &[JsonEntry], key: &str) -> KResult<u32> {
    super::integer(super::field(fields, key)?)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lowering::proofs::lean_export::{Binder as ExportBinder, BinderInfo, Expression};

    #[test]
    fn aligned_constructor_keeps_earlier_parameter_references() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        replay.push_expression(Expression::Bound(0));
        replay.push_expression(Expression::Bound(15));
        let mut body = 2;
        for position in (0..16).rev() {
            replay.push_expression(Expression::Pi(ExportBinder {
                name: 0,
                ty: u32::from(position != 0),
                body,
                info: BinderInfo::Default,
            }));
            body += 1;
        }
        replay.push_expression(Expression::Metadata {
            expression: body,
            data: JsonValue::Object(Vec::new()),
        });
        let parameters: Vec<_> = (100..116)
            .map(|id| (id, Expr::Sort(Sort::Lean(Level::number(0)))))
            .collect();
        let aligned = replay
            .aligned_constructor_type(
                body + 1,
                &[],
                &parameters,
                super::super::MAX_UNSHARED_INDUCTIVE_NODES,
            )
            .unwrap();
        let (domains, result) = take_pis(aligned, 16).unwrap();
        assert!(matches!(&domains[0], (100, Expr::Sort(Sort::Lean(_)))));
        for (id, domain) in &domains[1..] {
            assert!(matches!(domain, Expr::Var(previous) if previous + 1 == *id));
        }
        assert!(matches!(result, Expr::Var(100)));
    }
}
