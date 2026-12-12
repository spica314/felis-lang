//! A restricted nested inductive checker for monomorphic data in Type 0.
//! The container schemas are checked from already validated List and Array
//! declarations before their specialized recursors can contribute reduction.
use super::{
    Binder, Declaration, DeclarationKind, Replay, apply_binders, flags_false, global_name, ids,
    number, objects, take_pis, universe, wrap,
};
use crate::lowering::proofs::inductives::mentions_replayed_family;
use crate::lowering::proofs::kernel::{
    Expr, KResult, Kernel, KernelContext, Level, NestedConstructor, NestedMember, NestedRecursors, Sort, apply,
    free, spine,
};
use neco_rs_json::{JsonEntry, JsonValue};
use std::sync::Arc;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Domain {
    Root,
    List,
    Array,
}

struct Domains {
    root: Expr,
    root_name: String,
    list: Option<u32>,
    array: Option<u32>,
}

impl Domains {
    fn classify(&self, term: &Expr) -> Option<Domain> {
        let (head, args) = spine(term);
        let Expr::Global(name, levels, _, None) = head else {
            return None;
        };
        if name == &self.root_name && levels.is_empty() && args.is_empty() {
            return Some(Domain::Root);
        }
        let [argument] = args.as_slice() else {
            return None;
        };
        if levels != &[Level::number(0)]
            || !matches!(argument, Expr::Global(name, levels, _, None) if name == &self.root_name && levels.is_empty())
        {
            return None;
        }
        if self.list.is_some_and(|id| *name == global_name(id)) {
            Some(Domain::List)
        } else if self.array.is_some_and(|id| *name == global_name(id)) {
            Some(Domain::Array)
        } else {
            None
        }
    }
}

struct Constructor {
    name: u32,
    value: Expr,
    parameters: usize,
    fields: Vec<Binder>,
    recursive: Vec<(usize, Domain)>,
}

struct Member {
    domain: Expr,
    constructors: Vec<Constructor>,
}

struct Branch {
    constructor: Constructor,
    minor: usize,
    result: Expr,
    // Each position pairs a constructor field with the derived member it calls.
    recursions: Vec<(usize, usize)>,
}

impl Replay<'_> {
    pub(super) fn check_nested(
        &mut self,
        group: &[JsonEntry],
        family: &[JsonEntry],
        family_name: u32,
    ) -> KResult<()> {
        flags_false(family, &["isUnsafe", "isReflexive"])?;
        if super::super::field(family, "isRec")? != &JsonValue::Boolean(true)
            || number(family, "numParams")? != 0
            || number(family, "numIndices")? != 0
            || ids(family, "all")? != [family_name]
            || !self.parameters(family)?.is_empty()
        {
            return Err("nested replay requires a single monomorphic unindexed family".into());
        }
        let ty = self.term(family, "type", &[])?;
        if !matches!(&ty, Expr::Sort(Sort::Lean(level)) if *level == Level::number(1)) {
            return Err("nested replay requires a family in Lean Type 0".into());
        }
        let family_decl = Declaration::new(vec![], ty, None)?;
        let domains = Domains {
            root: family_decl.reference(family_name, vec![])?,
            root_name: global_name(family_name),
            list: self.checked_inductive_named("List"),
            array: self.checked_inductive_named("Array"),
        };
        self.publish(family_name, family_decl, DeclarationKind::Inductive)?;

        let mut kernel = self.kernel();
        let mut order = vec![Domain::Root];
        let roots = self.nested_root_constructors(
            group,
            family,
            family_name,
            &domains,
            &mut order,
            &mut kernel,
        )?;
        if order.len() - 1 != number(family, "numNested")? as usize {
            return Err(
                "nested container count disagrees with the checked constructor fields".into(),
            );
        }
        let mut members = vec![Member {
            domain: domains.root.clone(),
            constructors: roots,
        }];
        for &domain in &order[1..] {
            members.push(self.nested_container_member(domain, &domains, &mut kernel)?);
        }
        self.derive_nested_recursors(group, family_name, &order, members, &mut kernel)
    }

    fn nested_root_constructors(
        &mut self,
        group: &[JsonEntry],
        family: &[JsonEntry],
        family_name: u32,
        domains: &Domains,
        order: &mut Vec<Domain>,
        kernel: &mut Kernel,
    ) -> KResult<Vec<Constructor>> {
        let expected = ids(family, "ctors")?;
        let ctors = objects(group, "ctors")?;
        if ctors.len() != expected.len() || ctors.is_empty() {
            return Err("inconsistent nested constructor count".into());
        }
        let mut constructors = Vec::new();
        for (index, (ctor, expected_name)) in ctors.into_iter().zip(expected).enumerate() {
            flags_false(ctor, &["isUnsafe"])?;
            let name = self.name_id(ctor, "name")?;
            if name != expected_name
                || number(ctor, "induct")? != family_name
                || number(ctor, "cidx")? as usize != index
                || number(ctor, "numParams")? != 0
                || !self.parameters(ctor)?.is_empty()
            {
                return Err("invalid nested constructor metadata".into());
            }
            let ty = self.term(ctor, "type", &[])?;
            let mut context = KernelContext::new();
            kernel.sort(&ty, &mut context)?;
            let (fields, result) = take_pis(ty.clone(), number(ctor, "numFields")? as usize)?;
            if domains.classify(&result) != Some(Domain::Root) {
                return Err("nested constructor must return its declared family".into());
            }
            let mut recursive = Vec::new();
            for (index, (binder, field)) in fields.iter().enumerate() {
                let Sort::Lean(level) = kernel.sort(field, &mut context)? else {
                    return Err("expected Lean nested constructor field type".into());
                };
                if !level.maximum_matches_bound(&Level::number(1)) {
                    return Err("nested constructor field exceeds Lean Type 0".into());
                }
                if let Some(domain) = domains.classify(field) {
                    recursive.push((index, domain));
                    if !order.contains(&domain) {
                        order.push(domain);
                    }
                    // Array has a List field in the verified container schema.
                    if domain == Domain::Array && !order.contains(&Domain::List) {
                        order.push(Domain::List);
                    }
                } else if mentions_replayed_family(field, &domains.root_name)
                    || recursive
                        .iter()
                        .any(|&(prior, _)| free(field, fields[prior].0))
                {
                    return Err("unsupported nested constructor occurrence".into());
                }
                context.insert(*binder, field.clone());
            }
            let declaration = Declaration::new(vec![], ty, None)?;
            let value = declaration.reference(name, vec![])?;
            self.publish(name, declaration, DeclarationKind::Constructor)?;
            constructors.push(Constructor {
                name,
                value,
                parameters: 0,
                fields,
                recursive,
            });
        }
        Ok(constructors)
    }

    fn checked_inductive_named(&self, expected: &str) -> Option<u32> {
        self.inductive_constructors
            .keys()
            .copied()
            .find(|&id| self.display_name(id) == expected)
    }

    fn nested_container_member(
        &self,
        kind: Domain,
        domains: &Domains,
        kernel: &mut Kernel,
    ) -> KResult<Member> {
        let list = domains
            .list
            .ok_or("nested replay requires a checked List")?;
        let specialize = |id: u32| -> KResult<Expr> {
            let declaration = self
                .declarations
                .get(&id)
                .ok_or("unchecked nested container declaration")?;
            Ok(apply(
                declaration.reference(id, vec![Level::number(0)])?,
                domains.root.clone(),
            ))
        };
        let list_type = specialize(list)?;
        let (family, schemas): (u32, &[(&str, &[Domain])]) = match kind {
            Domain::List => (
                list,
                &[
                    ("List.nil", &[]),
                    ("List.cons", &[Domain::Root, Domain::List]),
                ],
            ),
            Domain::Array => (
                domains
                    .array
                    .ok_or("nested replay requires a checked Array")?,
                &[("Array.mk", &[Domain::List])],
            ),
            Domain::Root => return Err("unexpected nested root container".into()),
        };
        let domain = specialize(family)?;
        let ctors = &self.inductive_constructors[&family];
        if ctors.len() != schemas.len() {
            return Err("nested container has an unexpected constructor set".into());
        }
        let mut constructors = Vec::new();
        for (&name, &(expected_name, field_domains)) in ctors.iter().zip(schemas) {
            if self.display_name(name) != expected_name {
                return Err("nested container has an unexpected constructor name".into());
            }
            let value = specialize(name)?;
            let ty = kernel.infer(&value, &mut KernelContext::new())?;
            let (fields, result) = take_pis(ty, field_domains.len())?;
            if !kernel.equal(&result, &domain)? {
                return Err("nested container constructor has an unexpected result".into());
            }
            for ((_, field), expected) in fields.iter().zip(field_domains) {
                let ty = match expected {
                    Domain::Root => &domains.root,
                    Domain::List => &list_type,
                    Domain::Array => &domain,
                };
                if !kernel.equal(field, ty)? {
                    return Err("nested container constructor has an unexpected field type".into());
                }
            }
            let recursive = field_domains.iter().copied().enumerate().collect();
            constructors.push(Constructor {
                name,
                value,
                parameters: 1,
                fields,
                recursive,
            });
        }
        Ok(Member {
            domain,
            constructors,
        })
    }

    fn derive_nested_recursors(
        &mut self,
        group: &[JsonEntry],
        family_name: u32,
        order: &[Domain],
        members: Vec<Member>,
        kernel: &mut Kernel,
    ) -> KResult<()> {
        let raw_recs = objects(group, "recs")?;
        let root_name = self.display_name(family_name);
        if raw_recs.len() != members.len() {
            return Err("nested recursor count mismatch".into());
        }
        let mut names = Vec::new();
        let mut records = Vec::new();
        for index in 0..members.len() {
            let expected = if index == 0 {
                format!("{root_name}.rec")
            } else {
                format!("{root_name}.rec_{index}")
            };
            let matching = raw_recs
                .iter()
                .find(|fields| {
                    self.name_id(fields, "name")
                        .is_ok_and(|id| self.display_name(id) == expected)
                })
                .ok_or_else(|| format!("missing derived nested recursor {expected}"))?;
            let name = self.name_id(matching, "name")?;
            self.require_fresh_name(name)?;
            names.push(name);
            records.push(*matching);
        }
        let universes = self.parameters(records[0])?;
        let [u] = universes.as_slice() else {
            return Err("nested recursors must have one motive universe".into());
        };
        let universe_name = universe(*u);
        let motive_level = Level::variable(universe_name.clone());
        let mut prefix = Vec::new();
        let mut motives = Vec::new();
        for member in &members {
            let motive = self.fresh();
            let ty = Expr::Pi(
                self.fresh(),
                Arc::new(member.domain.clone()),
                Arc::new(Expr::Sort(Sort::Lean(motive_level.clone()))),
            );
            motives.push(motive);
            prefix.push((motive, ty));
        }
        let mut member_domains = Vec::new();
        let mut all_branches = Vec::new();
        for (index, member) in members.into_iter().enumerate() {
            member_domains.push(member.domain);
            let mut branches = Vec::new();
            for constructor in member.constructors {
                let value = apply_binders(constructor.value.clone(), &constructor.fields);
                let result = apply(Expr::Var(motives[index]), value);
                let mut binders = constructor.fields.clone();
                let mut recursions = Vec::new();
                for &(field, domain) in &constructor.recursive {
                    let target = order
                        .iter()
                        .position(|&d| d == domain)
                        .ok_or("missing nested recursion target")?;
                    recursions.push((field, target));
                    let ih = apply(
                        Expr::Var(motives[target]),
                        Expr::Var(constructor.fields[field].0),
                    );
                    binders.push((self.fresh(), ih));
                }
                let ty = wrap(Expr::Pi, &binders, result.clone());
                let minor = prefix.len();
                prefix.push((self.fresh(), ty));
                branches.push(Branch {
                    constructor,
                    minor,
                    result,
                    recursions,
                });
            }
            all_branches.push(branches);
        }

        let mut opaque = Vec::new();
        let mut checked_types = Vec::new();
        let mut all_rules = Vec::new();
        let mut context = KernelContext::new();
        for (index, (&name, fields)) in names.iter().zip(records).enumerate() {
            flags_false(fields, &["isUnsafe", "k"])?;
            let rules = objects(fields, "rules")?;
            if ids(fields, "all")? != [family_name]
                || self.parameters(fields)? != universes
                || number(fields, "numParams")? != 0
                || number(fields, "numIndices")? != 0
                || number(fields, "numMotives")? as usize != motives.len()
                || number(fields, "numMinors")? as usize != prefix.len() - motives.len()
                || rules.len() != all_branches[index].len()
            {
                return Err("inconsistent nested recursor metadata".into());
            }
            let major = self.fresh();
            let result = apply(Expr::Var(motives[index]), Expr::Var(major));
            let ty = wrap(
                Expr::Pi,
                &prefix,
                Expr::Pi(
                    major,
                    Arc::new(member_domains[index].clone()),
                    Arc::new(result),
                ),
            );
            let claimed = self.term(fields, "type", &universes)?;
            kernel.sort(&claimed, &mut context)?;
            if !kernel.equal(&claimed, &ty)? {
                return Err(format!(
                    "{} type disagrees with the derived nested type",
                    self.display_name(name)
                ));
            }
            let header = Declaration::new(universes.clone(), ty.clone(), None)?;
            opaque.push(header.reference(name, vec![motive_level.clone()])?);
            self.declarations.insert(name, header);
            checked_types.push(ty);
            all_rules.push(rules);
        }

        // The group headers are opaque during checking. Every admitted rule
        // must match the independently derived constructor-field recurrence.
        let mut checked_members = Vec::new();
        for ((ty, branches), rules) in checked_types.into_iter().zip(all_branches).zip(all_rules) {
            let mut constructors = Vec::new();
            for (branch, rule) in branches.into_iter().zip(rules) {
                let ctor = branch.constructor;
                if number(rule, "ctor")? != ctor.name
                    || number(rule, "nfields")? as usize != ctor.fields.len()
                {
                    return Err("nested recursor constructor or rule order mismatch".into());
                }
                let mut binders = prefix.clone();
                binders.extend(ctor.fields.iter().cloned());
                let rule_ty = wrap(Expr::Pi, &binders, branch.result);
                let mut result = apply_binders(Expr::Var(prefix[branch.minor].0), &ctor.fields);
                for &(field, target) in &branch.recursions {
                    let recur = apply_binders(opaque[target].clone(), &prefix);
                    result = apply(result, apply(recur, Expr::Var(ctor.fields[field].0)));
                }
                let expected = wrap(Expr::Lambda, &binders, result);
                let claimed = self.term(rule, "rhs", &universes)?;
                kernel
                    .check(&claimed, &rule_ty, &mut context)
                    .map_err(|error| format!("nested recursor rule has the wrong type: {error}"))?;
                if !kernel.equal(&claimed, &expected)? {
                    return Err(
                        "nested recursor rule disagrees with the derived computation".into(),
                    );
                }
                constructors.push(NestedConstructor {
                    name: global_name(ctor.name),
                    parameters: ctor.parameters,
                    fields: ctor.fields.len(),
                    minor: branch.minor,
                    recursive_fields: branch.recursions,
                });
            }
            checked_members.push(NestedMember {
                ty: Arc::new(ty),
                constructors,
            });
        }
        let recursors = Arc::new(NestedRecursors {
            motive_universe: universe_name,
            prefix_arity: prefix.len(),
            members: checked_members,
        });
        for (index, name) in names.into_iter().enumerate() {
            self.declarations.remove(&name);
            let ty = recursors.members[index].ty.as_ref().clone();
            let body = Expr::LeanNestedRec(recursors.clone(), index, motive_level.clone());
            kernel.check(&body, &ty, &mut context)?;
            let declaration = Declaration::new(universes.clone(), ty, Some(body))?;
            self.publish(name, declaration, DeclarationKind::Recursor)?;
        }
        Ok(())
    }
}
