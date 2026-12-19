//! Declaration and expression replay over the streaming Lean export.
use super::*;

impl<'a> Replay<'a> {
    pub(super) fn new(allowed_axioms: &'a [LeanAxiom]) -> Self {
        Self {
            allowed_axioms,
            options: LeanReplayOptions::default(),
            gaps: None,
            checking_steps: Arc::new(AtomicUsize::new(0)),
            cache_stats: None,
            theorem_stats: None,
            definition_expansion_limit: None,
            names: vec![None],
            name_ids: BTreeMap::new(),
            levels: vec![None],
            expressions: Vec::new(),
            let_expressions: Vec::new(),
            project_expressions: Vec::new(),
            constant_levels: Vec::new(),
            literals: Vec::new(),
            free_binders: BinderMasks::default(),
            declarations: HashMap::new(),
            checked_theorems: Arc::default(),
            delta_priorities: Arc::default(),
            specialized_universes: Arc::default(),
            checked_instances: CheckedInstances::default(),
            inductive_constructors: BTreeMap::new(),
            projections: BTreeMap::new(),
            structure_constructors: Arc::new(BTreeMap::new()),
            fieldless_type_heads: Arc::new(BTreeMap::new()),
            quotient_names: BTreeMap::new(),
            natural_numbers: None,
            lean_numeral_types: Arc::default(),
            projected_natural_operations: Arc::default(),
            string_type: None,
            verified_natural_functions: BTreeMap::new(),
            checked: Vec::new(),
            next_binder: 1,
        }
    }

    pub(super) fn kernel_environment(&self) -> KernelEnvironment {
        KernelEnvironment {
            structure_constructors: self.structure_constructors.clone(),
            lean_numeral_types: self.lean_numeral_types.clone(),
            projected_natural_operations: self.projected_natural_operations.clone(),
            specialized_universes: self.specialized_universes.clone(),
            fieldless_type_heads: self.fieldless_type_heads.clone(),
            checked_theorems: self.checked_theorems.clone(),
            delta_priorities: self.delta_priorities.clone(),
        }
    }

    pub(super) fn kernel(&self) -> ReplayKernel {
        self.kernel_environment().start(
            self.checking_steps.clone(),
            self.cache_stats.clone(),
            self.options.checking_steps,
            self.gaps.as_ref().map(|gaps| gaps.budget_multiplier),
        )
    }

    pub(super) fn checked_boolean_decision(&self) -> Option<String> {
        let id = self.canonical_name_id("Decidable.decide")?;
        self.declarations.get(&id)?.body.as_ref()?;
        Some(global_name(id))
    }

    pub(super) fn checked_boolean_constructors(&self) -> Option<[String; 2]> {
        let (_, Expr::Global(no, _, _, None), Expr::Global(yes, _, _, None)) =
            self.checked_boolean_values().ok()??
        else {
            return None;
        };
        Some([no, yes])
    }

    pub(super) fn checked_boolean_program(&self, witness: &Expr) -> Option<ClosedBooleanProgram> {
        let decision = self.checked_boolean_decision()?;
        if !ClosedBooleanProgram::mentions_decision(witness, &decision) {
            return None;
        }
        Some(ClosedBooleanProgram::new(
            decision,
            self.checked_boolean_constructors()?,
        ))
    }

    pub(super) fn push_expression(&mut self, expression: Expression) {
        // Each side-table index is at most the current expression ID (u32).
        let expression = match expression {
            Expression::Bound(index) => ReplayExpression::Bound(index),
            Expression::Sort(level) => ReplayExpression::Sort(level),
            Expression::Constant { name, levels } => {
                let slot = self.constant_levels.len() as u32;
                self.constant_levels.push(levels);
                ReplayExpression::Constant { name, levels: slot }
            }
            Expression::Apply { function, argument } => {
                ReplayExpression::Apply { function, argument }
            }
            Expression::Lambda(binder) => ReplayExpression::Lambda {
                ty: binder.ty,
                body: binder.body,
            },
            Expression::Pi(binder) => ReplayExpression::Pi {
                ty: binder.ty,
                body: binder.body,
            },
            Expression::Let {
                ty, value, body, ..
            } => {
                let slot = self.let_expressions.len() as u32;
                self.let_expressions.push([ty, value, body]);
                ReplayExpression::Let(slot)
            }
            Expression::Project {
                type_name,
                field,
                structure,
            } => {
                let slot = self.project_expressions.len() as u32;
                self.project_expressions.push([type_name, field, structure]);
                ReplayExpression::Project(slot)
            }
            Expression::Natural(digits) => {
                let slot = self.literals.len() as u32;
                self.literals.push(digits);
                ReplayExpression::Natural(slot)
            }
            Expression::String(value) => {
                let slot = self.literals.len() as u32;
                self.literals.push(value);
                ReplayExpression::String(slot)
            }
            Expression::Metadata { expression, .. } => ReplayExpression::Metadata(expression),
        };
        // The reader has already checked that each child ID precedes this ID.
        let mask = |id: u32| self.free_binders.get(id);
        let under = |body| {
            let body = mask(body);
            (body >> 1) | (body & UNREPRESENTED_BINDER)
        };
        let required = match &expression {
            ReplayExpression::Bound(index) => 1u128 << (*index).min(127),
            ReplayExpression::Apply { function, argument } => mask(*function) | mask(*argument),
            ReplayExpression::Pi { ty, body } | ReplayExpression::Lambda { ty, body } => {
                mask(*ty) | under(*body)
            }
            ReplayExpression::Let(slot) => {
                let [ty, value, body] = self.let_expressions[*slot as usize];
                mask(ty) | mask(value) | under(body)
            }
            ReplayExpression::Project(slot) => {
                let [_, _, structure] = self.project_expressions[*slot as usize];
                mask(structure)
            }
            ReplayExpression::Metadata(expression) => mask(*expression),
            ReplayExpression::Sort(_)
            | ReplayExpression::Constant { .. }
            | ReplayExpression::Natural(_)
            | ReplayExpression::String(_) => 0,
        };
        self.free_binders.push(required);
        self.expressions.push(expression);
    }

    pub(super) fn consume(&mut self, record: Record) -> KResult<()> {
        match record {
            Record::Name(id, name) => {
                let std::collections::btree_map::Entry::Vacant(entry) =
                    self.name_ids.entry(name.clone())
                else {
                    return Err("duplicate Lean name".into());
                };
                entry.insert(id);
                self.names.push(Some(name));
            }
            Record::Level(_, level) => self.levels.push(Some(level)),
            Record::Expression(_, expression) => self.push_expression(expression),
            Record::Declaration { kind, payload } => {
                let fields = object(&payload)?;
                match kind.as_str() {
                    "def" | "thm" | "opaque" => {
                        let name = self.name_id(fields, "name")?;
                        self.definition(&kind, fields, name)
                            .map_err(|error| format!("{}: {error}", self.display_name(name)))?;
                    }
                    "inductive" => self.inductive(fields)?,
                    "quot" => {
                        let name = self.name_id(fields, "name")?;
                        self.quotient(fields, name)
                            .map_err(|error| format!("{}: {error}", self.display_name(name)))?;
                    }
                    "axiom" => {
                        let name = self.name_id(fields, "name")?;
                        self.axiom(fields, name)
                            .map_err(|error| format!("{}: {error}", self.display_name(name)))?;
                    }
                    _ => {
                        let name = self.name_id(fields, "name")?;
                        return Err(format!(
                            "{}: unsupported Lean declaration: {kind}",
                            self.display_name(name)
                        ));
                    }
                }
            }
        }
        Ok(())
    }

    pub(super) fn definition(
        &mut self,
        kind: &str,
        fields: &[JsonEntry],
        name: u32,
    ) -> KResult<()> {
        let expanded = self.expand_definition(kind, fields, name)?;
        let check = expanded.check(
            self.options.checking_steps.is_none(),
            self.theorem_stats.is_some() || self.gaps.is_some(),
            false,
            || self.kernel(),
            |value| self.checked_boolean_program(value),
        );
        self.finish_definition(expanded, check)
    }

    pub(super) fn expand_definition(
        &mut self,
        kind: &str,
        fields: &[JsonEntry],
        name: u32,
    ) -> KResult<ExpandedDefinition> {
        if ids(fields, "all")? != [name] {
            return Err("mutual declaration groups are unsupported".into());
        }
        let mut delta_priority = None;
        let declaration_kind = match kind {
            "def" => {
                if string(field(fields, "safety")?)? != "safe" {
                    return Err("only safe definitions are supported".into());
                }
                delta_priority = Some(match field(fields, "hints")? {
                    JsonValue::String(hint) if hint == "abbrev" => LeanDeltaPriority::Abbrev,
                    JsonValue::String(hint) if hint == "opaque" => LeanDeltaPriority::Opaque,
                    value @ JsonValue::Object(_) => {
                        LeanDeltaPriority::Regular(integer(field(object(value)?, "regular")?)?)
                    }
                    _ => return Err("unsupported definition reducibility hint".into()),
                });
                DeclarationKind::Definition
            }
            "thm" => DeclarationKind::Theorem,
            "opaque" => {
                if field(fields, "isUnsafe")? != &JsonValue::Boolean(false) {
                    return Err("only safe opaque Lean declarations are supported".into());
                }
                DeclarationKind::Opaque
            }
            _ => return Err("unexpected definition kind".into()),
        };
        self.require_fresh_name(name)?;
        let parameters = self.parameters(fields)?;
        let theorem = declaration_kind == DeclarationKind::Theorem;
        let transparent = declaration_kind == DeclarationKind::Definition;
        let occurrence_limit = self
            .options
            .theorem_occurrences
            .map_or(MAX_UNSHARED_THEOREM_NODES, NonZeroUsize::get);
        let ty = if theorem {
            let mut expansion = Expansion::theorem_type();
            let start = (self.cache_stats.is_some() || self.gaps.is_some()).then(Instant::now);
            let mut ty = self.expand_term(fields, "type", &parameters, &mut expansion);
            let occurrence_limited = ty
                .as_ref()
                .is_err_and(|error| error == EXPRESSION_OCCURRENCE_LIMIT);
            let visit_limited = ty.as_ref().is_err_and(|error| error == TERM_VISIT_LIMIT);
            let compact_type = if visit_limited {
                let root = integer(field(fields, "type")?)?;
                self.raw_expression_size_bounded(root, MAX_WIDE_THEOREM_TYPE_RAW_NODES)
            } else {
                None
            };
            let retry_compact = compact_type.is_some_and(|size| {
                matches!(size.logical_occurrences_le, [count, 0, 0, 0, 0]
                    if count <= MAX_COMPACT_THEOREM_TYPE_OCCURRENCES as u64)
            });
            let mut type_occurrence_limit = MAX_UNSHARED_THEOREM_TYPE_NODES;
            let mut type_before_retry = None;
            if (occurrence_limited && expansion.term_nodes != 0) || retry_compact {
                let previous_visits = MAX_EXPANDED_NODES - expansion.term_nodes;
                type_before_retry = Some(LeanTheoremTypeBeforeRetry {
                    term_visits: previous_visits,
                    universe_visits: MAX_EXPANDED_NODES - expansion.universe_nodes,
                    occurrences: type_occurrence_limit - expansion.unshared_nodes,
                });
                expansion = if retry_compact {
                    // Bound physical visits and materializations independently
                    // on a verified compact raw graph, while retaining the
                    // universe budget from the first attempt.
                    Expansion::theorem_type_visit_retry(
                        expansion.universe_nodes,
                        expansion.term_visits,
                    )
                } else {
                    // Retain the remaining physical budgets from the initial
                    // type expansion when the logical occurrence bound failed.
                    Expansion::theorem_type_retry(expansion.term_nodes, expansion.universe_nodes)
                };
                type_occurrence_limit = if retry_compact {
                    MAX_COMPACT_THEOREM_TYPE_OCCURRENCES
                } else {
                    MAX_WIDE_THEOREM_TYPE_OCCURRENCES
                };
                ty = self.expand_term(fields, "type", &parameters, &mut expansion);
            }
            self.theorem_stats = start.map(|start| LeanTheoremReplayStats {
                type_expansion_elapsed: start.elapsed(),
                type_raw_size_after_limit: if occurrence_limited {
                    self.raw_field_size(fields, "type")
                } else {
                    compact_type
                },
                type_before_retry,
                type_expanded: ty.is_ok(),
                type_term_visits: if retry_compact {
                    expansion.term_visits + type_before_retry.map_or(0, |first| first.term_visits)
                } else {
                    MAX_EXPANDED_NODES - expansion.term_nodes
                },
                type_term_materializations: retry_compact
                    .then(|| MAX_EXPANDED_NODES - expansion.term_nodes),
                type_universe_visits: MAX_EXPANDED_NODES - expansion.universe_nodes,
                type_occurrences: type_occurrence_limit - expansion.unshared_nodes,
                type_occurrence_limit,
                body_occurrence_limit: occurrence_limit,
                ..LeanTheoremReplayStats::default()
            });
            ty?
        } else if transparent {
            self.expand_definition_part(fields, &parameters, LeanDefinitionExpansionPart::Type)?
                .0
        } else {
            self.term(fields, "type", &parameters)?
        };
        if theorem && let Some(gaps) = &mut self.gaps {
            gaps.remember_theorem_type(&parameters, &ty);
        }
        let (
            value,
            body_occurrences,
            proof_budget,
            wide_theorem,
            compact_dense_retry,
            extended_compact_retry,
            dense_projection_start,
            shared_ordinary_recovery,
        ) = if theorem {
            let start = self.theorem_stats.is_some().then(Instant::now);
            let mut expansion = Expansion::theorem_body(occurrence_limit);
            if self.options.theorem_occurrences.is_none() {
                let root = integer(field(fields, "value")?)?;
                self.prepare_theorem_body_sharing(root, &mut expansion);
            }
            let mut materialization_limit = expansion.term_nodes;
            let mut value = self.expand_term(fields, "value", &parameters, &mut expansion);
            // A materialized node can schedule at most three children.
            // Share the corresponding visit bound across both attempts.
            let visit_limit = 3 * materialization_limit + 1;
            let retry_visits = visit_limit.saturating_sub(expansion.term_visits);
            let mut census = match expansion.body_census {
                Some(BodyOccurrenceCensus::Counted(size)) => Some(size),
                _ => None,
            };
            let occurrence_limited = value
                .as_ref()
                .is_err_and(|error| error == EXPRESSION_OCCURRENCE_LIMIT);
            let raw_size = if expansion.prechecked_occurrences
                || (self.options.theorem_occurrences.is_none()
                    && retry_visits != 0
                    && occurrence_limited)
            {
                *census.get_or_insert_with(|| self.raw_field_size(fields, "value"))
            } else {
                None
            };
            let materialization_limited = value
                .as_ref()
                .is_err_and(|err| err == TERM_MATERIALIZATION_LIMIT);
            let large_compact_retry =
                if materialization_limited && self.options.theorem_occurrences.is_none() {
                    let root = integer(field(fields, "value")?)?;
                    let raw_limit = MAX_EXTENDED_COMPACT_BODY_RAW_NODES;
                    census
                        .get_or_insert_with(|| self.raw_expression_size_bounded(root, raw_limit))
                        .filter(|size| {
                            let [count, 0, 0, 0, 0] = size.logical_occurrences_le else {
                                return false;
                            };
                            if size.distinct_nodes > raw_limit {
                                return false;
                            }
                            if size.distinct_nodes > MAX_LARGE_BODY_RETRY_RAW_NODES {
                                // More raw IDs can fit within the ordinary logical
                                // bound while requiring many more scoped instances.
                                return count <= MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES as u64;
                            }
                            count > MAX_LARGE_DENSE_BODY_OCCURRENCES
                                || size.distinct_nodes > MAX_THEOREM_BODY_MATERIALIZATIONS
                                || (size.distinct_nodes >= MAX_THEOREM_BODY_MATERIALIZATIONS / 2
                                    && count > MAX_MEDIUM_DENSE_BODY_OCCURRENCES)
                        })
                } else {
                    None
                };
            let wide_scope_retry = if materialization_limited
                && !expansion.prechecked_occurrences
                && retry_visits != 0
                && large_compact_retry.is_none()
                && self.options.theorem_occurrences.is_none()
            {
                // A bounded census can cover the exact imports for every raw
                // node. This avoids falling back to the full binder scope when
                // the small memo fills up, within the original physical budget.
                let root = integer(field(fields, "value")?)?;
                census.flatten().filter(|size| {
                    self.free_binders.get(root) & UNREPRESENTED_BINDER != 0
                        && (MAX_LARGE_BODY_RETRY_RAW_NODES + 1..=MAX_LARGE_DENSE_BODY_MATERIALIZATIONS)
                            .contains(&size.distinct_nodes)
                        && matches!(size.logical_occurrences_le, [count, 0, 0, 0, 0]
                            if count <= MAX_WIDE_SCOPE_BODY_OCCURRENCES && count <= occurrence_limit as u64)
                })
            } else {
                None
            };
            // A proof can exhaust physical expansion before reaching the
            // logical occurrence limit. The bounded census establishes
            // whether the retry also needs the wider logical profile.
            let wide_size = raw_size
                .filter(within_wide_theorem_occurrence_limit)
                .or_else(|| {
                    large_compact_retry
                        .filter(|size| size.logical_occurrences_le[0] > occurrence_limit as u64)
                });
            let extended_compact_retry = large_compact_retry
                .is_some_and(|size| size.distinct_nodes > MAX_LARGE_BODY_RETRY_RAW_NODES);
            let mut compact_dense_retry = false;
            if large_compact_retry.is_some()
                || (!expansion.prechecked_occurrences
                    && retry_visits != 0
                    && (wide_size.is_some() || materialization_limited))
            {
                if let Some(stats) = self.theorem_stats.as_mut() {
                    stats.body_before_retry = Some(LeanTheoremBodyBeforeRetry {
                        term_visits: expansion.term_visits,
                        term_materializations: materialization_limit - expansion.term_nodes,
                        universe_visits: MAX_THEOREM_BODY_UNIVERSE_NODES - expansion.universe_nodes,
                        universe_memo_reuses: expansion.universe_memo_reuses(),
                    });
                }
                let shared_import = expansion.share_atoms
                    && expansion.wide_binders.is_some()
                    && materialization_limited
                    && self.options.theorem_occurrences.is_none()
                    && materialization_limit == MAX_THEOREM_BODY_MATERIALIZATIONS;
                let retry_raw_limit = census
                    .flatten()
                    .filter(|&size| {
                        shared_import
                            && dense_body_budgets(size)
                                == Some((
                                    MAX_THEOREM_BODY_MATERIALIZATIONS,
                                    MAX_WIDE_BODY_IMPORT_SHAPE_NODES,
                                ))
                    })
                    .map(|size| size.distinct_nodes);
                expansion = Expansion::theorem_body_with_import_shapes(occurrence_limit);
                compact_dense_retry = retry_raw_limit.is_some();
                let raw_limit = retry_raw_limit.or_else(|| {
                    large_compact_retry
                        .or(wide_scope_retry)
                        .map(|size| size.distinct_nodes)
                });
                if let Some(raw_limit) = raw_limit {
                    expansion.share_atoms = true;
                    expansion.import_shapes = Some(ImportShapes {
                        raw_limit: Some(raw_limit),
                        wide_slots: true,
                        ..ImportShapes::default()
                    });
                }
                expansion.wide_binders = materialization_limited.then(|| {
                    wide_scope_retry.map_or_else(WideFreeBinderMemo::default, |size| {
                        WideFreeBinderMemo::with_limit(size.distinct_nodes)
                    })
                });
                expansion.term_visit_limit = retry_visits;
                if large_compact_retry.is_some() {
                    // The census verifies the reachable graph before allowing
                    // more instances of its scoped terms. This retry has its
                    // own materialization allowance and at most three child
                    // visits for each materialization.
                    expansion.term_nodes = if extended_compact_retry {
                        MAX_EXTENDED_COMPACT_BODY_MATERIALIZATIONS
                    } else {
                        MAX_LARGE_DENSE_BODY_MATERIALIZATIONS
                    };
                    expansion.term_visit_limit = 3 * expansion.term_nodes + 1;
                }
                materialization_limit = expansion.term_nodes;
                // The raw graph count covers logical occurrences. The retry
                // still expands in scope and charges materializations and visits.
                expansion.prechecked_occurrences = wide_size.is_some()
                    || large_compact_retry.is_some()
                    || wide_scope_retry.is_some();
                value = self.expand_term(fields, "value", &parameters, &mut expansion);
            }
            let occurrences = wide_size
                .or(large_compact_retry)
                .or(wide_scope_retry)
                .map_or(occurrence_limit - expansion.unshared_nodes, |size| {
                    if size.logical_occurrences_le[1..]
                        .iter()
                        .any(|&limb| limb != 0)
                    {
                        usize::MAX
                    } else {
                        usize::try_from(size.logical_occurrences_le[0]).unwrap_or(usize::MAX)
                    }
                });
            let body_depth = expansion
                .depth_limit
                .saturating_sub(expansion.least_remaining_depth);
            if let Some(start) = start {
                let elapsed = start.elapsed();
                let raw_size = raw_size.or(large_compact_retry).or_else(|| {
                    value
                        .as_ref()
                        .is_err_and(|error| {
                            matches!(
                                error.as_str(),
                                EXPRESSION_OCCURRENCE_LIMIT
                                    | TERM_MATERIALIZATION_LIMIT
                                    | TERM_VISIT_LIMIT
                            )
                        })
                        .then(|| {
                            *census.get_or_insert_with(|| self.raw_field_size(fields, "value"))
                        })
                        .flatten()
                });
                let stats = self
                    .theorem_stats
                    .as_mut()
                    .expect("theorem diagnostics are active");
                stats.body_expansion_elapsed = elapsed;
                stats.body_raw_size_after_limit = raw_size;
                stats.body_expanded = value.is_ok();
                stats.body_depth = body_depth;
                stats.body_import_shapes = expansion
                    .import_shapes
                    .as_ref()
                    .map_or(0, |shapes| shapes.shapes.len());
                stats.body_term_visits = expansion.term_visits;
                stats.body_term_materializations = materialization_limit - expansion.term_nodes;
                stats.body_universe_visits =
                    MAX_THEOREM_BODY_UNIVERSE_NODES - expansion.universe_nodes;
                stats.body_universe_memo_reuses = expansion.universe_memo_reuses();
                stats.body_universe_normalizations = expansion.universe_normalizations;
                stats.body_occurrences = occurrences;
                stats.body_wide_occurrence_limit = wide_size.map(|_| MAX_WIDE_THEOREM_OCCURRENCES);
            }
            let checking_materialization_limit = if large_compact_retry.is_some() {
                MAX_THEOREM_BODY_MATERIALIZATIONS
            } else {
                materialization_limit
            };
            let proof_budget = theorem_body_checking_budget(
                body_depth,
                materialization_limit - expansion.term_nodes,
                checking_materialization_limit,
                expansion.share_atoms,
                wide_size.is_none().then_some(occurrences),
            );
            // Repeated references can make an otherwise ordinary proof
            // expensive to check even when its DAG is small enough to import.
            let materializations = materialization_limit - expansion.term_nodes;
            let enough_sharing = if materializations >= 8192 {
                occurrences >= 64 * materializations
            } else {
                // A small import can still produce many dependent comparisons
                // when shared subterms are referenced thousands of times.
                materializations >= 1024
                    && occurrences < SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES
                    && occurrences >= 1024 * materializations
            };
            let shared_ordinary_recovery = if wide_size.is_none() && enough_sharing {
                match proof_budget {
                    // This tier already has a larger first attempt. Give
                    // proofs that exhaust it a separate ordinary retry.
                    Some(LeanTheoremBudget::SharedOrdinary) => {
                        Some(SharedOrdinaryRecovery::MoreSteps(128_000_000))
                    }
                    None => match occurrences {
                        1_048_576..SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES => {
                            Some(SharedOrdinaryRecovery::MoreSteps(64_000_000))
                        }
                        SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES
                            ..MAX_SHARED_ORDINARY_RETRY_OCCURRENCES => Some(
                            SharedOrdinaryRecovery::MoreSteps(LONG_SHARED_ORDINARY_CHECKING_STEPS),
                        ),
                        MAX_SHARED_ORDINARY_RETRY_OCCURRENCES
                            ..=MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES => {
                            Some(SharedOrdinaryRecovery::LimitedProjections)
                        }
                        _ => None,
                    },
                    Some(_) => None,
                }
            } else {
                None
            };
            (
                value?,
                Some(occurrences),
                proof_budget,
                wide_size.is_some(),
                compact_dense_retry,
                extended_compact_retry,
                if wide_scope_retry.is_some() {
                    InitialDenseProjectionCheck::WithoutProbes
                } else if materializations >= 2 * MAX_THEOREM_BODY_MATERIALIZATIONS {
                    InitialDenseProjectionCheck::WiderConversionMemo
                } else {
                    InitialDenseProjectionCheck::Limited
                },
                shared_ordinary_recovery,
            )
        } else if transparent {
            let (value, occurrences) = self.expand_definition_part(
                fields,
                &parameters,
                LeanDefinitionExpansionPart::Body,
            )?;
            (
                value,
                Some(occurrences),
                None,
                false,
                false,
                false,
                InitialDenseProjectionCheck::Limited,
                None,
            )
        } else {
            (
                self.term(fields, "value", &parameters)?,
                None,
                None,
                false,
                false,
                false,
                InitialDenseProjectionCheck::Limited,
                None,
            )
        };
        Ok(ExpandedDefinition {
            name,
            parameters,
            declaration_kind,
            delta_priority,
            ty,
            value,
            body_occurrences,
            proof_budget,
            wide_theorem,
            compact_dense_retry,
            extended_compact_retry,
            dense_projection_start,
            shared_ordinary_recovery,
        })
    }

    pub(super) fn finish_definition(
        &mut self,
        expanded: ExpandedDefinition,
        check: DefinitionCheck,
    ) -> KResult<()> {
        let DefinitionCheck {
            mut kernel,
            checked,
            checking_attempts,
            checking_elapsed,
            theorem_type_checked,
        } = check;
        if let Some(stats) = self.theorem_stats.as_mut() {
            stats.checking_elapsed = checking_elapsed;
            stats.checking_attempts = checking_attempts;
        }
        if let Some(gaps) = &mut self.gaps {
            gaps.checking_attempts = checking_attempts;
            gaps.theorem_type_checked.set(theorem_type_checked);
        }
        checked?;
        let ExpandedDefinition {
            name,
            parameters,
            ty,
            value,
            declaration_kind,
            delta_priority,
            ..
        } = expanded;
        let theorem = declaration_kind == DeclarationKind::Theorem;
        let transparent = declaration_kind == DeclarationKind::Definition;
        let declaration = if theorem || transparent {
            // These checked terms already passed their separate expansion bounds.
            let mut declaration = Declaration {
                parameters,
                ty: Arc::new(ty),
                body: transparent.then(|| Arc::new(value)),
            };
            if transparent {
                self.enable_natural_operation(name, &mut declaration, &mut kernel)?;
            }
            declaration
        } else {
            Declaration::new(parameters, ty, None)?
        };
        drop(kernel);
        if let Some(mut body) = declaration.body.as_deref() {
            let mut parameters = 0;
            while let Expr::Lambda(_, _, result) = body {
                body = result;
                parameters += 1;
            }
            if is_lean_fieldless_type(body, &self.fieldless_type_heads) {
                Arc::make_mut(&mut self.fieldless_type_heads).insert(global_name(name), parameters);
            }
        }
        self.publish(name, declaration, declaration_kind)?;
        if let Some(priority) = delta_priority {
            Arc::make_mut(&mut self.delta_priorities).insert(name, priority);
        }
        Ok(())
    }

    pub(super) fn term(
        &mut self,
        fields: &[JsonEntry],
        key: &str,
        parameters: &[u32],
    ) -> KResult<Expr> {
        self.expand_term(fields, key, parameters, &mut Expansion::term())
    }

    pub(super) fn inductive_type(
        &mut self,
        fields: &[JsonEntry],
        parameters: &[u32],
        occurrence_limit: usize,
    ) -> KResult<(Expr, usize, usize)> {
        self.expand_inductive_term(fields, "type", parameters, occurrence_limit, false)
    }

    pub(super) fn expand_inductive_term(
        &mut self,
        fields: &[JsonEntry],
        field_name: &str,
        parameters: &[u32],
        mut occurrence_limit: usize,
        derived_claim: bool,
    ) -> KResult<(Expr, usize, usize)> {
        const MAX_CLAIM_RAW_NODES: usize = 8_192;
        const MAX_CLAIM_OCCURRENCES: usize = 67_108_864;

        let max_occurrences = if derived_claim {
            MAX_CLAIM_OCCURRENCES
        } else {
            MAX_COMPACT_INDUCTIVE_TYPE_NODES
        };
        let mut expansion = Expansion::inductive_term(occurrence_limit);
        let mut term = self.expand_term(fields, field_name, parameters, &mut expansion);
        if occurrence_limit < max_occurrences
            && expansion.term_nodes != 0
            && term
                .as_ref()
                .is_err_and(|error| error == EXPRESSION_OCCURRENCE_LIMIT)
        {
            let root = integer(field(fields, field_name)?)?;
            let raw_limit = if derived_claim {
                MAX_CLAIM_RAW_NODES
            } else {
                MAX_COMPACT_INDUCTIVE_TYPE_RAW_NODES
            };
            if let Some(size) = self.raw_expression_size_bounded(root, raw_limit)
                && let [count, 0, 0, 0, 0] = size.logical_occurrences_le
                && count <= max_occurrences as u64
            {
                // A small family type can have heavily shared constructor fields.
                // Count physical expansion across both attempts independently.
                occurrence_limit = if derived_claim {
                    (4 * count as usize)
                        .next_power_of_two()
                        .min(max_occurrences)
                } else {
                    max_occurrences
                };
                let term_nodes = if derived_claim {
                    // A scoped instance can visit the same raw node under
                    // different binders. Bound both attempts together.
                    (4 * MAX_EXPANDED_NODES).saturating_sub(expansion.term_visits)
                } else {
                    expansion.term_nodes
                };
                expansion = Expansion {
                    term_nodes,
                    term_visits: expansion.term_visits,
                    universe_nodes: expansion.universe_nodes,
                    ..Expansion::inductive_term(occurrence_limit)
                };
                term = self.expand_term(fields, field_name, parameters, &mut expansion);
            }
        }
        let occurrences = occurrence_limit - expansion.unshared_nodes;
        Ok((term?, occurrences, occurrence_limit))
    }

    pub(super) fn expand_term(
        &mut self,
        fields: &[JsonEntry],
        key: &str,
        parameters: &[u32],
        expansion: &mut Expansion,
    ) -> KResult<Expr> {
        let id = integer(field(fields, key)?)?;
        // Recursive expansions keep the same universe parameter scope. Reset
        // both the memo and the index before entering the next expression.
        const INDEXED_PARAMETER_COUNT: usize = 512;
        expansion.universe_parameter_ids = (parameters.len() >= INDEXED_PARAMETER_COUNT)
            .then(|| parameters.iter().copied().collect());
        if let Some(memo) = &mut expansion.universe_memo {
            memo.clear();
        }
        self.expression(
            id,
            parameters,
            &mut Vec::new(),
            expansion.depth_limit,
            expansion,
        )
    }

    pub(super) fn prepare_theorem_body_sharing(&self, root: u32, expansion: &mut Expansion) {
        expansion.body_census = Some(BodyOccurrenceCensus::Pending(root));
        if self.expressions.get(root as usize).is_none()
            || self.free_binders.get(root) & UNREPRESENTED_BINDER == 0
        {
            return;
        }
        // Dense graphs with deep imports can reach the materialization cap
        // before the ordinary trigger based on logical occurrences. Choose
        // sharing up front, while the full visit allowance is available.
        let Some(size) = self.raw_expression_size(root) else {
            return;
        };
        let Some((materializations, shapes)) = dense_body_budgets(size) else {
            return;
        };
        expansion.body_census = Some(BodyOccurrenceCensus::Counted(Some(size)));
        expansion.term_nodes = materializations;
        if materializations > MAX_THEOREM_BODY_MATERIALIZATIONS {
            expansion.term_visit_limit = 3 * materializations + 1;
        }
        expansion.import_shapes = Some(ImportShapes {
            raw_limit: Some(shapes),
            ..ImportShapes::default()
        });
        expansion.import_shape_remaining_trigger = None;
        expansion.wide_binders = Some(WideFreeBinderMemo::default());
        expansion.share_atoms = true;
    }

    pub(super) fn expand_definition_part(
        &mut self,
        fields: &[JsonEntry],
        parameters: &[u32],
        part: LeanDefinitionExpansionPart,
    ) -> KResult<(Expr, usize)> {
        let (field, mut expansion, compact_limit) = match part {
            LeanDefinitionExpansionPart::Type => (
                "type",
                Expansion::definition_type(),
                MAX_COMPACT_DEFINITION_TYPE_OCCURRENCES,
            ),
            LeanDefinitionExpansionPart::Body => (
                "value",
                Expansion::definition_body(),
                MAX_COMPACT_DEFINITION_BODY_OCCURRENCES,
            ),
        };
        let mut occurrence_limit = expansion.unshared_nodes;
        let mut term = self.expand_term(fields, field, parameters, &mut expansion);
        let mut raw_size = None;
        if term
            .as_ref()
            .is_err_and(|error| error == EXPRESSION_DEPTH_LIMIT)
        {
            let root = integer(super::field(fields, field)?)?;
            raw_size = self.raw_expression_size_bounded(root, MAX_LARGE_DEFINITION_RAW_NODES);
            if let Some(size) = raw_size
                && matches!(size.logical_occurrences_le, [count, 0, 0, 0, 0]
                    if count <= occurrence_limit as u64)
            {
                expansion = expansion.retry_large_definition(occurrence_limit, size.distinct_nodes);
                term = self.expand_term(fields, field, parameters, &mut expansion);
            }
        }
        let compact_raw_limit = MAX_COMPACT_DEFINITION_RAW_NODES;
        if expansion.depth_limit == MAX_DEPTH
            && term
                .as_ref()
                .is_err_and(|error| error == EXPRESSION_OCCURRENCE_LIMIT)
            && expansion.term_nodes != 0
        {
            let root = integer(super::field(fields, field)?)?;
            raw_size = self.raw_expression_size_bounded(root, compact_raw_limit);
            if let Some(size) = raw_size.filter(|size| {
                matches!(size.logical_occurrences_le,
                    [count, 0, 0, 0, 0] if count <= compact_limit as u64)
            }) {
                if size.distinct_nodes > MAX_SMALL_DEFINITION_RETRY_RAW_NODES {
                    expansion = expansion.retry_definition_with_shared_visits(compact_limit);
                } else {
                    // A compact raw graph can still represent many expanded uses.
                    // Clear the scope-dependent expansion memo but retain the
                    // remaining term and universe budgets.
                    expansion = Expansion {
                        term_visits: expansion.term_visits,
                        universe_nodes: expansion.universe_nodes,
                        ..Expansion::shared_term(expansion.term_nodes, compact_limit)
                    };
                }
                occurrence_limit = compact_limit;
                term = self.expand_term(fields, field, parameters, &mut expansion);
            }
        }
        if expansion.charge_cached_visits
            && term.as_ref().is_err_and(|error| error == TERM_VISIT_LIMIT)
        {
            let body = matches!(part, LeanDefinitionExpansionPart::Body);
            let root = integer(super::field(fields, field)?)?;
            if raw_size.is_none() {
                let raw_limit = if body {
                    MAX_DEFINITION_NODES
                } else {
                    compact_raw_limit
                };
                raw_size = self.raw_expression_size_bounded(root, raw_limit);
            }
            if let Some(size) = raw_size
                && let [count, 0, 0, 0, 0] = size.logical_occurrences_le
                && ((body && count <= occurrence_limit as u64)
                    || (size.distinct_nodes <= compact_raw_limit && count <= compact_limit as u64))
            {
                // A type, or a body after the logical retry, can still
                // spend its visit budget on repeated hits. Preserve all
                // preceding visits and retain only one bounded shared term.
                if count > occurrence_limit as u64 {
                    occurrence_limit = compact_limit;
                }
                expansion = expansion.retry_definition_with_shared_visits(occurrence_limit);
                term = self.expand_term(fields, field, parameters, &mut expansion);
            }
        }
        if expansion.depth_limit == MAX_DEPTH
            && term.as_ref().is_err_and(|error| {
                matches!(
                    error.as_str(),
                    EXPRESSION_OCCURRENCE_LIMIT
                        | TERM_VISIT_LIMIT
                        | TERM_MATERIALIZATION_LIMIT
                        | EXPRESSION_DEPTH_LIMIT
                )
            })
        {
            let root = integer(super::field(fields, field)?)?;
            let size = raw_size
                .or_else(|| self.raw_expression_size_bounded(root, MAX_LARGE_DEFINITION_RAW_NODES));
            raw_size = size;
            if let Some(size) = size
                && matches!(size.logical_occurrences_le, [count, 0, 0, 0, 0]
                    if count <= MAX_LARGE_DEFINITION_OCCURRENCES as u64
                        && size.distinct_nodes > MAX_COMPACT_DEFINITION_RAW_NODES)
            {
                occurrence_limit = MAX_LARGE_DEFINITION_OCCURRENCES;
                expansion = expansion.retry_large_definition(occurrence_limit, size.distinct_nodes);
                term = self.expand_term(fields, field, parameters, &mut expansion);
            }
        }
        let occurrences = occurrence_limit - expansion.unshared_nodes;
        if (self.cache_stats.is_some() || self.gaps.is_some())
            && term.as_ref().is_err_and(|error| {
                matches!(
                    error.as_str(),
                    EXPRESSION_OCCURRENCE_LIMIT | TERM_VISIT_LIMIT | TERM_MATERIALIZATION_LIMIT
                )
            })
        {
            self.definition_expansion_limit = Some(LeanDefinitionExpansionLimit {
                part,
                occurrence_limit,
                term_visits: expansion.term_visits,
                occurrences,
                raw_size: raw_size.or_else(|| self.raw_field_size(fields, field)),
            });
        }
        Ok((term?, occurrences))
    }

    pub(super) fn expression(
        &mut self,
        id: u32,
        parameters: &[u32],
        binders: &mut Vec<u64>,
        depth: usize,
        expansion: &mut Expansion,
    ) -> KResult<Expr> {
        Ok(self
            .expression_node(id, parameters, binders, depth, expansion, false)?
            .into_term())
    }

    pub(super) fn expression_node(
        &mut self,
        id: u32,
        parameters: &[u32],
        binders: &mut Vec<u64>,
        depth: usize,
        expansion: &mut Expansion,
        keep_shared_root: bool,
    ) -> KResult<ExpansionNode> {
        if matches!(
            self.expressions.get(id as usize),
            Some(ReplayExpression::Apply { .. })
        ) {
            return self.expand_application(id, parameters, binders, depth, expansion);
        }
        let depth = expansion.descend(depth)?;
        expansion.visit_term()?;
        let unshared_before = expansion.unshared_nodes;
        expansion.spend_occurrence()?;
        let expression = self
            .expressions
            .get(id as usize)
            .ok_or_else(|| format!("undefined expression ID {id}"))?;
        let resolve_binder = |index: u32| {
            binders
                .iter()
                .rev()
                .nth(index as usize)
                .copied()
                .ok_or("out-of-scope de Bruijn variable")
        };
        // Depth, visits and the logical occurrence are charged before reuse.
        if keep_shared_root
            && let Some(variables) = expansion.shared_variables.as_ref()
            && let ReplayExpression::Bound(index) = expression
        {
            let binder = resolve_binder(*index)?;
            if let Some(term) = variables.get(&binder) {
                return Ok(ExpansionNode::Shared(term.clone()));
            }
            expansion.materialize_term()?;
            // The same binder can appear at different de Bruijn indices.
            let term = Arc::new(Expr::Var(binder));
            expansion
                .shared_variables
                .as_mut()
                .expect("variable sharing enabled")
                .insert(binder, term.clone());
            return Ok(ExpansionNode::Shared(term));
        }
        // An application can keep a shared binder root. An owned binder
        // body would have to clone its boxed suffix out of the memo.
        let key = if keep_shared_root
            && expansion.share_atoms
            && matches!(
                expression,
                ReplayExpression::Sort(_)
                    | ReplayExpression::Constant { .. }
                    | ReplayExpression::Natural(_)
                    | ReplayExpression::String(_)
            ) {
            // These nodes have no term imports. Universe parameters and
            // declarations stay fixed for the lifetime of this expansion.
            Some(ExpansionKey::Imports(id, Vec::new()))
        } else if keep_shared_root
            && expansion.share_binders
            && matches!(
                expression,
                ReplayExpression::Lambda { .. }
                    | ReplayExpression::Pi { .. }
                    | ReplayExpression::Let(_)
            )
        {
            self.expansion_key(id, binders, expansion)?
        } else {
            None
        };
        if let Some(term) = expansion.reuse(key.as_ref(), depth)? {
            return Ok(ExpansionNode::Shared(term));
        }
        expansion.materialize_term()?;
        let prior_depth = key
            .as_ref()
            .map(|_| std::mem::replace(&mut expansion.least_remaining_depth, depth));
        let term = match expression {
            ReplayExpression::Bound(index) => Expr::Var(resolve_binder(*index)?),
            ReplayExpression::Sort(level) => Expr::Sort(Sort::Lean(
                self.expression_level(*level, parameters, depth, expansion)?,
            )),
            ReplayExpression::Constant { name, levels } => {
                self.observe_gap_reference(*name);
                let declaration = self
                    .declarations
                    .get(name)
                    .ok_or_else(|| format!("unchecked constant name ID {name}"))?;
                let levels = self.constant_levels[*levels as usize]
                    .iter()
                    .map(|&id| self.expression_level(id, parameters, depth, expansion))
                    .collect::<KResult<Vec<_>>>()?;
                if levels.is_empty() {
                    declaration.reference(*name, levels)?
                } else {
                    let key = (*name, levels);
                    if let Some(instance) = expansion.instances.get(&key) {
                        instance.clone()
                    } else {
                        // The current declaration's universe scope has already
                        // been checked above, even when an instance is reused.
                        let instance = if expansion.reuse_checked_instances {
                            self.checked_instances.reference(
                                id,
                                *name,
                                key.1.clone(),
                                declaration,
                            )?
                        } else {
                            declaration.reference(*name, key.1.clone())?
                        };
                        expansion.instances.insert(key, instance.clone());
                        instance
                    }
                }
            }
            ReplayExpression::Apply { .. } => unreachable!("application expanded separately"),
            ReplayExpression::Lambda { ty, body } | ReplayExpression::Pi { ty, body } => {
                let (ty, body) = (*ty, *body);
                let lambda = matches!(expression, ReplayExpression::Lambda { .. });
                let ty = Arc::new(self.expression(ty, parameters, binders, depth, expansion)?);
                let (id, body) = self.binder_body(body, parameters, binders, depth, expansion)?;
                let body = Arc::new(body);
                if lambda {
                    Expr::Lambda(id, ty, body)
                } else {
                    Expr::Pi(id, ty, body)
                }
            }
            ReplayExpression::Let(slot) => {
                let [ty, value, body] = self.let_expressions[*slot as usize];
                let ty = Box::new(self.expression(ty, parameters, binders, depth, expansion)?);
                let value =
                    Box::new(self.expression(value, parameters, binders, depth, expansion)?);
                let (id, body) = self.binder_body(body, parameters, binders, depth, expansion)?;
                Expr::Let(id, ty, value, Box::new(body))
            }
            ReplayExpression::Project(slot) => {
                let [type_name, field, structure] = self.project_expressions[*slot as usize];
                self.observe_gap_reference(type_name);
                let info = self
                    .projections
                    .get(&type_name)
                    .cloned()
                    .ok_or("unchecked or unsupported Lean projection family")?;
                let field = field as usize;
                if field >= info.fields {
                    return Err("Lean projection field out of range".into());
                }
                let structure =
                    self.expression(structure, parameters, binders, depth, expansion)?;
                Expr::LeanProject(Box::new(structure), field, info)
            }
            ReplayExpression::Metadata(expression) => {
                self.expression(*expression, parameters, binders, depth, expansion)?
            }
            ReplayExpression::Natural(digits) => {
                if self
                    .gaps
                    .as_ref()
                    .is_some_and(|gaps| !gaps.origins.is_empty())
                    && let Some(name) = self.canonical_name_id("Nat")
                {
                    self.observe_gap_reference(name);
                }
                let info = self
                    .natural_numbers
                    .clone()
                    .ok_or("natural number literal requires the checked Lean Nat declaration")?;
                let digits = self.literals[*digits as usize].trim_start_matches('0');
                let digits = if digits.is_empty() { "0" } else { digits };
                Expr::LeanNat(digits.into(), info)
            }
            ReplayExpression::String(value) => {
                let value: Arc<str> = self.literals[*value as usize].as_str().into();
                Expr::LeanString(value, self.checked_string_type()?)
            }
        };
        if let Some(prior_depth) = prior_depth {
            Ok(expansion.remember(key, depth, prior_depth, unshared_before, term))
        } else {
            Ok(ExpansionNode::Owned(term))
        }
    }

    pub(super) fn binder_body(
        &mut self,
        body: u32,
        parameters: &[u32],
        binders: &mut Vec<u64>,
        depth: usize,
        expansion: &mut Expansion,
    ) -> KResult<(u64, Expr)> {
        let binder = self.fresh();
        // Only freshly allocated IDs enter this stack. A memoized binder
        // expression returns as a whole, without entering its body again.
        // Thus this ID uniquely identifies the full prefix of binders.
        let outer = expansion.binder_scope.replace(binder);
        binders.push(binder);
        let body = self.expression(body, parameters, binders, depth, expansion);
        binders.pop();
        expansion.binder_scope = outer;
        Ok((binder, body?))
    }

    pub(super) fn expansion_key(
        &self,
        id: u32,
        binders: &[u64],
        expansion: &mut Expansion,
    ) -> KResult<Option<ExpansionKey>> {
        // The raw indices determine the relevant fragment of the binder scope.
        let mut required = self.free_binders.get(id);
        if expansion.memo.is_none() {
            return Ok(None);
        }
        if required & UNREPRESENTED_BINDER != 0 {
            if let Some(memo) = &mut expansion.wide_binders
                && let Some(bindings) = memo.bindings(self, id, binders)?
            {
                if let Some(shapes) = &mut expansion.import_shapes
                    && shapes.wide_slots
                    && let Some(shape) = shapes.shape(self, id, MAX_IMPORT_SHAPE_DEPTH, Some(memo))
                {
                    return Ok(Some(ExpansionKey::Shape(shape, bindings)));
                }
                return Ok(Some(ExpansionKey::Imports(id, bindings)));
            }
            let scope = expansion
                .binder_scope
                .or_else(|| binders.is_empty().then_some(0));
            return Ok(scope.map(|scope| ExpansionKey::Scope(id, scope)));
        }
        let mut bindings = Vec::with_capacity(required.count_ones() as usize);
        while required != 0 {
            let index = required.trailing_zeros() as usize;
            let position = binders
                .len()
                .checked_sub(index + 1)
                .ok_or("out-of-scope de Bruijn variable")?;
            bindings.push(binders[position]);
            required &= required - 1;
        }
        let raw = ExpansionKey::Imports(id, bindings);
        if expansion.import_shapes.is_none()
            && expansion.term_nodes
                <= MAX_THEOREM_BODY_MATERIALIZATIONS - MIN_PROACTIVE_IMPORT_SHAPE_MATERIALIZATIONS
            && let Some(BodyOccurrenceCensus::Pending(root)) = expansion.body_census
            && self.free_binders.get(root) & UNREPRESENTED_BINDER == 0
        {
            // A compact physical graph can exhaust materializations before
            // the logical occurrence trigger. Share the rest of such a graph
            // in place, keeping the already expanded nodes and counters.
            let size = self.raw_expression_size(root);
            expansion.body_census = Some(BodyOccurrenceCensus::Counted(size));
            if let Some((raw_limit, share_atoms)) = size.and_then(proactive_body_import_shapes) {
                expansion.import_shapes = Some(ImportShapes {
                    raw_limit: Some(raw_limit),
                    ..ImportShapes::default()
                });
                expansion.share_atoms = share_atoms;
            }
        }
        let proactive = expansion
            .import_shape_remaining_trigger
            .is_some_and(|trigger| {
                expansion.unshared_nodes <= trigger
                    && MAX_THEOREM_BODY_MATERIALIZATIONS - expansion.term_nodes
                        >= MIN_PROACTIVE_IMPORT_SHAPE_MATERIALIZATIONS
            });
        if expansion.import_shapes.is_none() && !proactive {
            return Ok(Some(raw));
        }
        // Preserve every raw lookup once shape interning starts.
        if expansion
            .memo
            .as_ref()
            .is_some_and(|memo| memo.contains_key(&raw))
        {
            return Ok(Some(raw));
        }
        if expansion.import_shapes.is_none()
            && let Some(census) = expansion.body_census
        {
            let size = match census {
                BodyOccurrenceCensus::Pending(root) => self.raw_expression_size(root),
                BodyOccurrenceCensus::Counted(size) => size,
            };
            expansion.body_census = Some(BodyOccurrenceCensus::Counted(size));
            if let Some(size) = size
                && (size.logical_occurrences_le[1..]
                    .iter()
                    .any(|&limb| limb != 0)
                    || size.logical_occurrences_le[0] > MAX_UNSHARED_THEOREM_NODES as u64)
                && within_wide_theorem_occurrence_limit(&size)
            {
                // The census counts the entire raw graph. Retain the existing
                // expansion, including its physical counters and scope memo.
                expansion.prechecked_occurrences = true;
                expansion.import_shapes = Some(ImportShapes {
                    raw_limit: Some(MAX_WIDE_BODY_IMPORT_SHAPE_NODES),
                    ..ImportShapes::default()
                });
            }
        }
        let shape = expansion
            .import_shapes
            .get_or_insert_with(ImportShapes::default)
            .shape(self, id, MAX_IMPORT_SHAPE_DEPTH, None);
        Ok(Some(match (shape, raw) {
            (Some(shape), ExpansionKey::Imports(_, bindings)) => {
                ExpansionKey::Shape(shape, bindings)
            }
            (_, raw) => raw,
        }))
    }

    pub(super) fn expand_application(
        &mut self,
        root: u32,
        parameters: &[u32],
        binders: &mut Vec<u64>,
        depth: usize,
        expansion: &mut Expansion,
    ) -> KResult<ExpansionNode> {
        enum Frame {
            Visit(u32, usize),
            Assemble {
                key: Option<ExpansionKey>,
                depth: usize,
                prior_depth: usize,
                unshared_before: usize,
            },
        }

        // Traverse both application edges on the work list. Other syntax can
        // change the binder scope and is still handled by expression.
        let mut work = vec![Frame::Visit(root, depth)];
        let mut terms = Vec::new();
        while let Some(frame) = work.pop() {
            match frame {
                Frame::Visit(id, depth) => {
                    let Some(&ReplayExpression::Apply { function, argument }) =
                        self.expressions.get(id as usize)
                    else {
                        terms.push(
                            self.expression_node(id, parameters, binders, depth, expansion, true)?,
                        );
                        continue;
                    };
                    let depth = expansion.descend(depth)?;
                    expansion.visit_term()?;
                    let unshared_before = expansion.unshared_nodes;
                    expansion.spend_occurrence()?;

                    let key = self.expansion_key(id, binders, expansion)?;
                    if let Some(term) = expansion.reuse(key.as_ref(), depth)? {
                        terms.push(ExpansionNode::Shared(term));
                    } else {
                        expansion.materialize_term()?;
                        let prior_depth =
                            std::mem::replace(&mut expansion.least_remaining_depth, depth);
                        work.push(Frame::Assemble {
                            key,
                            depth,
                            prior_depth,
                            unshared_before,
                        });
                        work.push(Frame::Visit(argument, depth));
                        work.push(Frame::Visit(function, depth));
                    }
                }
                Frame::Assemble {
                    key,
                    depth,
                    prior_depth,
                    unshared_before,
                } => {
                    let argument = terms.pop().expect("expanded application argument");
                    let function = terms.pop().expect("expanded application function");
                    let term = Expr::Apply(function.into_shared(), argument.into_shared());
                    terms.push(expansion.remember(key, depth, prior_depth, unshared_before, term));
                }
            }
        }
        Ok(terms.pop().expect("expanded application root"))
    }

    pub(super) fn expression_level(
        &self,
        id: u32,
        parameters: &[u32],
        depth: usize,
        expansion: &mut Expansion,
    ) -> KResult<Level> {
        // A whole level already normalized in this parameter scope only needs
        // one lookup. A new level still pays for all of its recursive visits.
        if let Some(remaining) = &mut expansion.universe_memo_uses_remaining
            && let Some(depth) = depth.checked_sub(1)
            && let Some(saved) = expansion
                .universe_memo
                .as_ref()
                .and_then(|memo| memo.get(&id))
            && depth >= saved.required_depth
        {
            spend(remaining, 1).map_err(|_| UNIVERSE_LIMIT)?;
            expansion.least_remaining_depth = expansion
                .least_remaining_depth
                .min(depth - saved.required_depth);
            return Ok(saved.level.clone());
        }
        self.level(id, parameters, depth, expansion)
    }

    pub(super) fn level(
        &self,
        id: u32,
        parameters: &[u32],
        depth: usize,
        expansion: &mut Expansion,
    ) -> KResult<Level> {
        const LEVEL_MEMO_CAPACITY: usize = 256;
        let depth = expansion.descend(depth)?;
        let before = expansion.universe_nodes;
        spend(&mut expansion.universe_nodes, 1).map_err(|_| UNIVERSE_LIMIT)?;
        if let Some(saved) = expansion
            .universe_memo
            .as_ref()
            .and_then(|memo| memo.get(&id))
            .filter(|saved| depth >= saved.required_depth)
        {
            // Keep the same visit guard even when normalization is shared.
            // On exhaustion retain the partial count the old walk reports.
            let rest = saved.visits - 1;
            if rest > expansion.universe_nodes {
                expansion.universe_nodes = 0;
                return Err(UNIVERSE_LIMIT.into());
            }
            expansion.universe_nodes -= rest;
            expansion.least_remaining_depth = expansion
                .least_remaining_depth
                .min(depth - saved.required_depth);
            return Ok(saved.level.clone());
        }
        expansion.universe_normalizations += 1;
        let prior = expansion
            .universe_memo
            .as_ref()
            .filter(|memo| memo.len() < LEVEL_MEMO_CAPACITY)
            .map(|_| std::mem::replace(&mut expansion.least_remaining_depth, depth));
        let level = self
            .levels
            .get(id as usize)
            .ok_or_else(|| format!("undefined level ID {id}"))?;
        let normalized = match level {
            None => Ok(Level::number(0)),
            Some(ExportLevel::Param(id)) => {
                let declared = expansion
                    .universe_parameter_ids
                    .as_ref()
                    .map_or_else(|| parameters.contains(id), |index| index.contains(id));
                if !declared {
                    return Err(format!("undeclared universe parameter ID {id}"));
                }
                Ok(Level::variable(universe(*id)))
            }
            Some(ExportLevel::Succ(n)) => self.level(*n, parameters, depth, expansion)?.successor(),
            Some(ExportLevel::Max(a, b) | ExportLevel::Imax(a, b)) => {
                let a = self.level(*a, parameters, depth, expansion)?;
                let b = self.level(*b, parameters, depth, expansion)?;
                Ok(if matches!(level, Some(ExportLevel::Max(..))) {
                    a.into_maximum(b)
                } else {
                    a.imax(&b)
                })
            }
        }?;
        if let Some(prior) = prior {
            let required_depth = depth - expansion.least_remaining_depth;
            expansion.least_remaining_depth = prior.min(expansion.least_remaining_depth);
            let memo = expansion
                .universe_memo
                .as_mut()
                .expect("level memo enabled");
            if memo.len() < LEVEL_MEMO_CAPACITY {
                memo.insert(
                    id,
                    ExpandedLevel {
                        level: normalized.clone(),
                        required_depth,
                        visits: before - expansion.universe_nodes,
                    },
                );
            }
        }
        Ok(normalized)
    }

    pub(super) fn fresh(&mut self) -> u64 {
        let fresh = self.next_binder;
        self.next_binder += 1;
        fresh
    }

    pub(super) fn parameters(&self, fields: &[JsonEntry]) -> KResult<Vec<u32>> {
        let parameters = ids(fields, "levelParams")?;
        let mut seen = BTreeSet::new();
        for &id in &parameters {
            self.require_name(id)?;
            if !seen.insert(id) {
                return Err("duplicate universe parameter".into());
            }
        }
        Ok(parameters)
    }

    pub(super) fn name_id(&self, fields: &[JsonEntry], key: &str) -> KResult<u32> {
        let id = integer(field(fields, key)?)?;
        self.require_name(id)?;
        Ok(id)
    }

    pub(super) fn require_name(&self, id: u32) -> KResult<()> {
        if id == 0 || id as usize >= self.names.len() {
            return Err(format!("undefined declaration or universe name ID {id}"));
        }
        Ok(())
    }

    pub(super) fn require_fresh_name(&self, name: u32) -> KResult<()> {
        if self.declarations.contains_key(&name)
            || self
                .gaps
                .as_ref()
                .is_some_and(|gaps| gaps.origins.contains_key(&name))
        {
            return Err(format!("duplicate declaration name ID {name}"));
        }
        Ok(())
    }

    pub(super) fn publish(
        &mut self,
        name: u32,
        declaration: Declaration,
        kind: DeclarationKind,
    ) -> KResult<()> {
        self.require_fresh_name(name)?;
        if kind == DeclarationKind::Theorem {
            Arc::make_mut(&mut self.checked_theorems).insert(global_name(name));
        }
        self.checked.push(CheckedDeclaration {
            name: self.display_name(name),
            kind,
        });
        self.declarations.insert(name, declaration);
        Ok(())
    }

    // Built-in names such as Nat.pred have a canonical path of plain
    // components. Resolve each component by its interned parent and spelling.
    pub(super) fn canonical_name_id(&self, path: &str) -> Option<u32> {
        let mut prefix = 0;
        for component in path.split('.') {
            if component.is_empty() || component.contains(['"', '\\']) {
                return None;
            }
            let component = if component.bytes().all(|byte| byte.is_ascii_digit()) {
                Name::Number {
                    prefix,
                    digits: component.into(),
                }
            } else {
                Name::String {
                    prefix,
                    text: component.into(),
                }
            };
            prefix = *self.name_ids.get(&component)?;
        }
        Some(prefix)
    }

    pub(super) fn checked_named_reference(
        &self,
        expected: &str,
        universes: Vec<Level>,
    ) -> KResult<Expr> {
        let Some(name) = self.canonical_name_id(expected) else {
            return Err(format!("missing checked declaration {expected}"));
        };
        self.observe_gap_reference(name);
        let declaration = self
            .declarations
            .get(&name)
            .ok_or_else(|| format!("missing checked declaration {expected}"))?;
        declaration.reference(name, universes)
    }

    pub(super) fn display_name(&self, mut id: u32) -> String {
        let mut parts = Vec::new();
        while let Some(name) = &self.names[id as usize] {
            match name {
                Name::String { prefix, text } => {
                    parts.push(
                        if text.is_empty()
                            || text.contains(['.', '"', '\\'])
                            || text.bytes().all(|byte| byte.is_ascii_digit())
                        {
                            format!("{text:?}")
                        } else {
                            text.clone()
                        },
                    );
                    id = *prefix;
                }
                Name::Number { prefix, digits } => {
                    parts.push(digits.clone());
                    id = *prefix;
                }
            }
        }
        parts.reverse();
        parts.join(".")
    }
}
