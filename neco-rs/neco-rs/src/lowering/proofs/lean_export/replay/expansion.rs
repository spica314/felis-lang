//! Budgeted term expansion and checked-definition retry policy.
use super::*;

impl ImportShapes {
    pub(super) fn shape(
        &mut self,
        replay: &Replay,
        id: u32,
        depth: usize,
        mut wide: Option<&mut WideFreeBinderMemo>,
    ) -> Option<u32> {
        if let Some(saved) = self.raw.get(&id) {
            return *saved;
        }
        if depth == 0 || self.raw.len() >= self.raw_limit.unwrap_or(MAX_IMPORT_SHAPE_NODES) {
            return None;
        }
        // Count even unfinished nodes against the bounded scratch table.
        self.raw.insert(id, None);
        let mask = replay.free_binders.get(id);
        let wide_mask = if mask & UNREPRESENTED_BINDER == 0 {
            None
        } else {
            Some(
                wide.as_deref_mut()?
                    .exact(replay, id, WideFreeBinderMemo::MAX_DEPTH)?,
            )
        };
        let mut edge = |child, under: bool| {
            let slots = if let Some(parent) = wide_mask {
                let imports =
                    wide.as_deref_mut()?
                        .exact(replay, child, WideFreeBinderMemo::MAX_DEPTH)?;
                Self::exact_slots(parent, imports, under)?
            } else {
                let imports = replay.free_binders.get(child);
                // The high marker denotes the locally bound variable, which
                // precedes the ordered imported slots in the child.
                let (mut incoming, mut slots) = if under {
                    (imports >> 1, (imports & 1) << 127)
                } else {
                    (imports, 0)
                };
                while incoming != 0 {
                    let bit = incoming.isolate_lowest_one();
                    slots |= 1 << (mask & (bit - 1)).count_ones();
                    incoming ^= bit;
                }
                slots
            };
            let shape = self.shape(replay, child, depth - 1, wide.as_deref_mut())?;
            Some(ShapeEdge { shape, slots })
        };
        let shape = match *replay.expressions.get(id as usize)? {
            ReplayExpression::Bound(_) => ImportShape::Variable,
            ReplayExpression::Sort(_)
            | ReplayExpression::Constant { .. }
            | ReplayExpression::Natural(_)
            | ReplayExpression::String(_) => ImportShape::Atom(id),
            ReplayExpression::Apply { function, argument } => {
                ImportShape::Apply(edge(function, false)?, edge(argument, false)?)
            }
            ReplayExpression::Lambda { ty, body } => {
                ImportShape::Lambda(edge(ty, false)?, edge(body, true)?)
            }
            ReplayExpression::Pi { ty, body } => {
                ImportShape::Pi(edge(ty, false)?, edge(body, true)?)
            }
            ReplayExpression::Let(slot) => {
                let [ty, value, body] = replay.let_expressions[slot as usize];
                ImportShape::Let(edge(ty, false)?, edge(value, false)?, edge(body, true)?)
            }
            ReplayExpression::Project(_) | ReplayExpression::Metadata(_) => return None,
        };
        let next = self.shapes.len() as u32;
        let interned = *self.shapes.entry(shape).or_insert(next);
        self.raw.insert(id, Some(interned));
        Some(interned)
    }

    // A large de Bruijn index can still occupy a small position in the
    // ordered free variables. Encode that position and keep slot 127 for
    // the variable bound by a Lambda, Pi, or Let body.
    pub(super) fn exact_slots(
        parent: [u64; 4],
        mut imports: [u64; 4],
        under: bool,
    ) -> Option<u128> {
        let mut slots = 0;
        if under {
            slots = ((imports[0] & 1) as u128) << 127;
            imports = std::array::from_fn(|lane| {
                imports[lane] >> 1 | imports.get(lane + 1).copied().unwrap_or(0) << 63
            });
        }
        let mut preceding = 0;
        for (mask, mut used) in parent.into_iter().zip(imports) {
            if used & !mask != 0 {
                return None;
            }
            while used != 0 {
                let bit = used.isolate_lowest_one();
                let slot = preceding + (mask & (bit - 1)).count_ones();
                if slot >= 127 {
                    return None;
                }
                slots |= 1 << slot;
                used ^= bit;
            }
            preceding += mask.count_ones();
        }
        Some(slots)
    }
}

impl Default for WideFreeBinderMemo {
    fn default() -> Self {
        Self::with_limit(65_536)
    }
}

impl WideFreeBinderMemo {
    const MAX_DEPTH: usize = 512;

    pub(super) fn with_limit(limit: usize) -> Self {
        Self {
            masks: HashMap::new(),
            limit,
        }
    }

    pub(super) fn bindings(
        &mut self,
        replay: &Replay,
        id: u32,
        binders: &[u64],
    ) -> KResult<Option<Vec<u64>>> {
        let Some(bits) = self.exact(replay, id, Self::MAX_DEPTH) else {
            return Ok(None);
        };
        let mut bindings = Vec::new();
        for (lane, mut mask) in bits.into_iter().enumerate() {
            while mask != 0 {
                let index = lane * 64 + mask.trailing_zeros() as usize;
                let position = binders
                    .len()
                    .checked_sub(index + 1)
                    .ok_or("out-of-scope de Bruijn variable")?;
                bindings.push(binders[position]);
                mask &= mask - 1;
            }
        }
        Ok(Some(bindings))
    }

    pub(super) fn exact(&mut self, replay: &Replay, id: u32, depth: usize) -> Option<[u64; 4]> {
        let compact = replay.free_binders.get(id);
        if compact & UNREPRESENTED_BINDER == 0 {
            return Some([compact as u64, (compact >> 64) as u64, 0, 0]);
        }
        if let Some(found) = self.masks.get(&id) {
            return *found;
        }
        if depth == 0 || self.masks.len() >= self.limit {
            return None;
        }
        self.masks.insert(id, None);
        let mut bits = [0; 4];
        let mut merge = |child, under| {
            let mut child = self.exact(replay, child, depth - 1)?;
            if under {
                child = std::array::from_fn(|lane| {
                    child[lane] >> 1 | child.get(lane + 1).copied().unwrap_or(0) << 63
                });
            }
            for (target, source) in bits.iter_mut().zip(child) {
                *target |= source;
            }
            Some(())
        };
        match *replay.expressions.get(id as usize)? {
            ReplayExpression::Bound(index) => {
                *bits.get_mut(index as usize / 64)? = 1 << (index % 64);
            }
            ReplayExpression::Apply { function, argument } => {
                merge(function, false)?;
                merge(argument, false)?;
            }
            ReplayExpression::Lambda { ty, body } | ReplayExpression::Pi { ty, body } => {
                merge(ty, false)?;
                merge(body, true)?;
            }
            ReplayExpression::Let(slot) => {
                let [ty, value, body] = replay.let_expressions[slot as usize];
                merge(ty, false)?;
                merge(value, false)?;
                merge(body, true)?;
            }
            ReplayExpression::Project(slot) => {
                merge(replay.project_expressions[slot as usize][2], false)?;
            }
            ReplayExpression::Metadata(term) => merge(term, false)?,
            ReplayExpression::Sort(_)
            | ReplayExpression::Constant { .. }
            | ReplayExpression::Natural(_)
            | ReplayExpression::String(_) => {}
        }
        self.masks.insert(id, Some(bits));
        Some(bits)
    }
}

impl Expansion {
    pub(super) fn universe_memo_reuses(&self) -> usize {
        self.universe_memo_uses_remaining
            .map_or(0, |remaining| MAX_THEOREM_BODY_UNIVERSE_REUSES - remaining)
    }

    pub(super) fn descend(&mut self, depth: usize) -> KResult<usize> {
        let depth = descend(depth)?;
        self.least_remaining_depth = self.least_remaining_depth.min(depth);
        Ok(depth)
    }

    pub(super) fn term() -> Self {
        Self {
            depth_limit: MAX_DEPTH,
            term_nodes: MAX_EXPANDED_NODES,
            term_visits: 0,
            term_visit_limit: usize::MAX,
            charge_cached_visits: true,
            prechecked_occurrences: false,
            body_census: None,
            unshared_nodes: MAX_EXPANDED_NODES,
            universe_nodes: MAX_EXPANDED_NODES,
            universe_memo_uses_remaining: None,
            universe_normalizations: 0,
            universe_memo: None,
            universe_parameter_ids: None,
            least_remaining_depth: usize::MAX,
            instances: BTreeMap::new(),
            memo: None,
            binder_scope: None,
            wide_binders: None,
            import_shapes: None,
            import_shape_remaining_trigger: None,
            shared_variables: None,
            share_binders: false,
            share_atoms: false,
            reuse_checked_instances: false,
        }
    }

    pub(super) fn theorem_body_with_import_shapes(occurrence_limit: usize) -> Self {
        Self {
            import_shapes: Some(ImportShapes::default()),
            ..Self::theorem_body(occurrence_limit)
        }
    }

    pub(super) fn theorem_body(occurrence_limit: usize) -> Self {
        Self {
            depth_limit: MAX_THEOREM_BODY_DEPTH,
            universe_nodes: MAX_THEOREM_BODY_UNIVERSE_NODES,
            universe_memo_uses_remaining: Some(MAX_THEOREM_BODY_UNIVERSE_REUSES),
            universe_memo: Some(BTreeMap::new()),
            shared_variables: Some(HashMap::new()),
            share_binders: true,
            import_shape_remaining_trigger: occurrence_limit
                .checked_sub(MIN_PROACTIVE_IMPORT_SHAPE_OCCURRENCES),
            charge_cached_visits: false,
            ..Self::shared_term(MAX_THEOREM_BODY_MATERIALIZATIONS, occurrence_limit)
        }
    }

    pub(super) fn inductive_term(occurrence_limit: usize) -> Self {
        // Sharing is local to this term. Recursive rules can see a temporary
        // header, so they cannot reuse instances from other expansions.
        Self {
            unshared_nodes: occurrence_limit,
            memo: Some(BTreeMap::new()),
            ..Self::term()
        }
    }

    pub(super) fn theorem_type() -> Self {
        Self::shared_term(MAX_EXPANDED_NODES, MAX_UNSHARED_THEOREM_TYPE_NODES)
    }

    pub(super) fn theorem_type_retry(term_nodes: usize, universe_nodes: usize) -> Self {
        Self {
            universe_nodes,
            import_shapes: Some(ImportShapes {
                raw_limit: Some(MAX_EXPANDED_NODES),
                ..ImportShapes::default()
            }),
            shared_variables: Some(HashMap::new()),
            share_binders: true,
            ..Self::shared_term(term_nodes, MAX_WIDE_THEOREM_TYPE_OCCURRENCES)
        }
    }

    pub(super) fn theorem_type_visit_retry(universe_nodes: usize, previous_visits: usize) -> Self {
        let visit_limit = MAX_EXPANDED_NODES + 3 * MAX_EXPANDED_NODES + 1;
        Self {
            term_visit_limit: visit_limit - previous_visits,
            charge_cached_visits: false,
            unshared_nodes: MAX_COMPACT_THEOREM_TYPE_OCCURRENCES,
            share_atoms: true,
            wide_binders: Some(WideFreeBinderMemo::default()),
            universe_memo: Some(BTreeMap::new()),
            import_shapes: Some(ImportShapes {
                raw_limit: Some(MAX_WIDE_THEOREM_TYPE_RAW_NODES),
                ..ImportShapes::default()
            }),
            ..Self::theorem_type_retry(MAX_EXPANDED_NODES, universe_nodes)
        }
    }

    pub(super) fn definition_type() -> Self {
        Self::shared_term(MAX_DEFINITION_NODES, MAX_UNSHARED_DEFINITION_TYPE_NODES)
    }

    pub(super) fn definition_body() -> Self {
        Self::shared_term(MAX_DEFINITION_NODES, MAX_UNSHARED_DEFINITION_BODY_NODES)
    }

    pub(super) fn retry_large_definition(&self, occurrence_limit: usize, raw_nodes: usize) -> Self {
        Self {
            term_visits: self.term_visits,
            term_visit_limit: 4 * MAX_DEFINITION_NODES + 3 * MAX_THEOREM_BODY_MATERIALIZATIONS + 1,
            universe_nodes: MAX_THEOREM_BODY_UNIVERSE_NODES
                - (MAX_EXPANDED_NODES - self.universe_nodes),
            import_shapes: Some(ImportShapes {
                raw_limit: Some(raw_nodes),
                wide_slots: true,
                ..ImportShapes::default()
            }),
            wide_binders: Some(WideFreeBinderMemo::default()),
            share_atoms: true,
            ..Self::theorem_body(occurrence_limit)
        }
    }

    pub(super) fn retry_definition_with_shared_visits(&self, occurrence_limit: usize) -> Self {
        // The first term was dropped. Retain the bounds on combined visits
        // and universe expansion, and on the retry's retained materializations.
        Self {
            term_visits: self.term_visits,
            term_visit_limit: 4 * MAX_DEFINITION_NODES + 1,
            charge_cached_visits: false,
            universe_nodes: self.universe_nodes,
            shared_variables: Some(HashMap::new()),
            share_binders: true,
            share_atoms: true,
            ..Self::shared_term(MAX_DEFINITION_NODES, occurrence_limit)
        }
    }

    pub(super) fn shared_term(term_nodes: usize, occurrence_limit: usize) -> Self {
        Self {
            term_nodes,
            unshared_nodes: occurrence_limit,
            memo: Some(BTreeMap::new()),
            reuse_checked_instances: true,
            ..Self::term()
        }
    }

    pub(super) fn visit_term(&mut self) -> KResult<()> {
        if self.term_visits == self.term_visit_limit {
            return Err(TERM_VISIT_LIMIT.into());
        }
        self.term_visits += 1;
        if self.charge_cached_visits {
            spend(&mut self.term_nodes, 1).map_err(|_| TERM_VISIT_LIMIT)?;
        }
        Ok(())
    }

    pub(super) fn materialize_term(&mut self) -> KResult<()> {
        if !self.charge_cached_visits {
            // A successful lookup schedules no children. On a miss, a node
            // can schedule at most three, so this also bounds all visits.
            spend(&mut self.term_nodes, 1).map_err(|_| TERM_MATERIALIZATION_LIMIT)?;
        }
        Ok(())
    }

    pub(super) fn spend_occurrence(&mut self) -> KResult<()> {
        if !self.prechecked_occurrences {
            spend_occurrences(&mut self.unshared_nodes, 1)?;
        }
        Ok(())
    }

    pub(super) fn reuse(
        &mut self,
        key: Option<&ExpansionKey>,
        depth: usize,
    ) -> KResult<Option<Arc<Expr>>> {
        let Some(saved) = key
            .and_then(|key| self.memo.as_ref()?.get(key))
            .filter(|saved| depth >= saved.required_depth)
        else {
            return Ok(None);
        };
        // The caller spent the root occurrence. Charge the logical tree even
        // when the same checked scope makes its physical expansion reusable.
        if !self.prechecked_occurrences {
            spend_occurrences(&mut self.unshared_nodes, saved.unshared_nodes - 1)?;
        }
        self.least_remaining_depth = self.least_remaining_depth.min(depth - saved.required_depth);
        Ok(Some(saved.term.clone()))
    }

    pub(super) fn remember(
        &mut self,
        key: Option<ExpansionKey>,
        depth: usize,
        prior_depth: usize,
        unshared_before: usize,
        term: Expr,
    ) -> ExpansionNode {
        let required_depth = depth - self.least_remaining_depth;
        self.least_remaining_depth = prior_depth.min(self.least_remaining_depth);
        if let Some((key, memo)) = key.zip(self.memo.as_mut()) {
            let term = Arc::new(term);
            memo.insert(
                key,
                ExpandedTerm {
                    term: term.clone(),
                    required_depth,
                    unshared_nodes: unshared_before - self.unshared_nodes,
                },
            );
            ExpansionNode::Shared(term)
        } else {
            ExpansionNode::Owned(term)
        }
    }
}

impl ExpandedDefinition {
    pub(super) fn check(
        &self,
        use_default_budget: bool,
        record_attempts: bool,
        theorem_type_prechecked: bool,
        new_kernel: impl Fn() -> ReplayKernel,
        closed_boolean_program: impl Fn(&Expr) -> Option<ClosedBooleanProgram>,
    ) -> DefinitionCheck {
        let Self {
            ref ty,
            ref value,
            ref declaration_kind,
            body_occurrences,
            proof_budget,
            wide_theorem,
            compact_dense_retry,
            extended_compact_retry,
            dense_projection_start,
            shared_ordinary_recovery,
            ..
        } = *self;
        let theorem = *declaration_kind == DeclarationKind::Theorem;
        let transparent = *declaration_kind == DeclarationKind::Definition;
        let theorem_occurrences = body_occurrences.filter(|_| theorem);
        let definition_occurrences = body_occurrences.filter(|_| transparent);
        let checking_start = record_attempts.then(Instant::now);
        let configure_initial = |kernel: &mut Kernel| {
            kernel.configure_lean_declaration(theorem_occurrences, use_default_budget);
            if matches!(proof_budget, Some(LeanTheoremBudget::LargeDense)) {
                kernel.enable_dense_capture_batches();
                if use_default_budget {
                    kernel.enable_scoped_normalization_admission();
                }
            }
            if let Some(proof_budget) = proof_budget {
                kernel.extend_shared_lean_theorem_budget(use_default_budget, proof_budget);
            }
            if matches!(proof_budget, Some(LeanTheoremBudget::Dense))
                && !wide_theorem
                && use_default_budget
            {
                kernel.enable_lookup_only_normalization_shapes();
                kernel.enable_lean_application_memo_growth();
                // Spend the larger allowance on the first check of these shared
                // terms. Recovery checks keep their own bounded budgets.
                if compact_dense_retry {
                    kernel.extend_lean_compact_dense_checking_budget();
                }
            }
            if wide_theorem {
                kernel.configure_lean_wide_theorem(use_default_budget);
            }
            if extended_compact_retry && use_default_budget {
                kernel.configure_lean_extended_compact_body();
            }
            if let Some(occurrences) = definition_occurrences {
                kernel.configure_lean_definition(occurrences, use_default_budget);
            }
        };
        let mut kernel = new_kernel();
        configure_initial(&mut kernel);
        if use_default_budget
            && matches!(proof_budget, Some(LeanTheoremBudget::SharedOrdinary))
            && matches!(
                shared_ordinary_recovery,
                Some(SharedOrdinaryRecovery::MoreSteps(_))
            )
        {
            // Shared ordinary proofs with a larger ordinary retry can spend
            // more of that allowance before restarting the same traversal.
            kernel.extend_lean_checking_budget(96_000_000);
        }
        let mut checking_attempts = [None; MAX_THEOREM_CHECK_ATTEMPTS];
        let attempt_count = Cell::new(0);
        let conversion_memo_full = Cell::new(false);
        let mut established_theorem_type = theorem_type_prechecked;
        let mut check = |kernel: &mut Kernel, mode| {
            let attempt_index = attempt_count.get();
            attempt_count.set(attempt_index + 1);
            let started = checking_start.map(|_| Instant::now());
            let mut type_checking_steps = None;
            let result = (|| {
                kernel.configure_lean_theorem_normalization(theorem_occurrences, ty);
                let mut context = KernelContext::new();
                // The declaration and its expanded type are the same in
                // each attempt. The substitution recovery repeats the
                // initial traversal, including checking the type.
                if !established_theorem_type
                    || matches!(
                        mode,
                        LeanTheoremCheckMode::WithoutChangedSubstitutionCache
                            | LeanTheoremCheckMode::WiderCanonicalConversionMemo
                    )
                {
                    let before = kernel.replay_checking_steps_used();
                    let sort = kernel.sort(ty, &mut context);
                    type_checking_steps = Some(kernel.replay_checking_steps_used() - before);
                    let sort = sort?;
                    if theorem && sort != Sort::Lean(Level::number(0)) {
                        return Err("Lean theorem must prove a proposition".into());
                    }
                    established_theorem_type = theorem;
                }
                kernel.check(value, ty, &mut context)
            })();
            let [full_conversions, full_checks] = kernel.full_lean_canonical_memos();
            if result.is_err() && full_conversions {
                conversion_memo_full.set(true);
            }
            kernel.finish_lean_checking_attempt(attempt_index + 1, &result);
            if let Some(started) = started {
                checking_attempts[attempt_index] = Some(LeanTheoremCheckAttempt {
                    mode,
                    checking_step_limit: kernel.replay_checking_step_limit(),
                    checking_steps: kernel.replay_checking_steps_used(),
                    type_checking_steps,
                    conversion_memo_full: full_conversions,
                    checking_memo_full: full_checks,
                    elapsed: started.elapsed(),
                    failure: result
                        .as_ref()
                        .err()
                        .map(|error| LeanCheckFailure::classify(error)),
                });
            }
            result
        };
        let dense_projection_retry = matches!(proof_budget, Some(LeanTheoremBudget::Dense))
            && !compact_dense_retry
            && !wide_theorem
            && use_default_budget
            && theorem_occurrences
                .is_some_and(|count| count >= MAX_LARGE_DENSE_BODY_OCCURRENCES as usize);
        let start_without_projection_probes = dense_projection_retry
            && dense_projection_start == InitialDenseProjectionCheck::WithoutProbes;
        let start_with_wider_conversion_memo = dense_projection_retry
            && dense_projection_start == InitialDenseProjectionCheck::WiderConversionMemo;
        let shared_ordinary_projection_search = matches!(
            shared_ordinary_recovery,
            Some(SharedOrdinaryRecovery::LimitedProjections)
        );
        let limited_projection_steps =
            if start_without_projection_probes || start_with_wider_conversion_memo {
                Some(128_000_000)
            } else if dense_projection_retry {
                Some(32_000_000)
            } else if shared_ordinary_projection_search {
                Some(16_000_000)
            } else {
                None
            };
        let mut exhausted_extended_projection_search = false;
        const INITIAL_PROJECTION_STEPS: usize = 2_000_000;
        let result = if let Some(limited_steps) = limited_projection_steps
            && use_default_budget
        {
            let mode = if start_without_projection_probes {
                // Sharing the imported binder scopes can expose long chains of
                // dependent projections. Try ordinary reduction before
                // speculative searches through those chains.
                kernel.limit_lean_check_without_projection_probes(limited_steps);
                LeanTheoremCheckMode::WithoutProjectionProbes
            } else if start_with_wider_conversion_memo {
                // Large materialized proofs can fill the conversion memo
                // before finishing even with the ordinary projection limit.
                kernel.widen_lean_conversion_judgments();
                kernel.limit_lean_projection_search(limited_steps, INITIAL_PROJECTION_STEPS);
                LeanTheoremCheckMode::WiderCanonicalConversionMemo
            } else {
                // Bound unsuccessful projection search across the proof.
                kernel.limit_lean_projection_search(limited_steps, INITIAL_PROJECTION_STEPS);
                LeanTheoremCheckMode::LimitedProjectionSearch
            };
            let limited = check(&mut kernel, mode);
            let limited = if dense_projection_retry
                && !start_without_projection_probes
                && !start_with_wider_conversion_memo
                && limited
                    .as_ref()
                    .is_err_and(|error| kernel.can_retry_lean_shape_slots(error))
            {
                // The dense route leaves room for this retry and the usual
                // fallbacks. Keep the speculative projection allowance.
                drop(kernel);
                kernel = new_kernel();
                configure_initial(&mut kernel);
                kernel.widen_lean_shape_slots();
                kernel.limit_lean_projection_search(
                    WIDER_CANONICAL_SHAPE_CHECKING_STEPS,
                    INITIAL_PROJECTION_STEPS,
                );
                check(&mut kernel, LeanTheoremCheckMode::WiderCanonicalShapeSlots).or(limited)
            } else {
                limited
            };
            let limited = if shared_ordinary_projection_search
                && limited
                    .as_ref()
                    .is_err_and(|error| kernel.exhausted_lean_projection_search(error))
            {
                // Both allowances were exhausted. Let more projected comparisons
                // run while reserving most of the retry for ordinary conversion.
                drop(kernel);
                kernel = new_kernel();
                configure_initial(&mut kernel);
                kernel.limit_lean_projection_search(32_000_000, 6_000_000);
                let extended = check(
                    &mut kernel,
                    LeanTheoremCheckMode::ExtendedLimitedProjectionSearch,
                );
                exhausted_extended_projection_search = extended
                    .as_ref()
                    .is_err_and(|error| kernel.exhausted_lean_projection_search(error));
                extended.or(limited)
            } else {
                limited
            };
            if limited.is_ok() {
                limited
            } else {
                drop(kernel);
                kernel = new_kernel();
                configure_initial(&mut kernel);
                check(&mut kernel, LeanTheoremCheckMode::Initial)
            }
        } else {
            check(&mut kernel, LeanTheoremCheckMode::Initial)
        };
        let retry_without_changed_substitution =
            matches!(proof_budget, Some(LeanTheoremBudget::Dense))
                && !dense_projection_retry
                && !compact_dense_retry
                && !wide_theorem
                && use_default_budget
                && theorem_occurrences
                    .is_some_and(|count| count > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES)
                && result.as_ref().is_err_and(|error| {
                    LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
                })
                && kernel.reused_changed_lean_substitutions();
        let initial_shape_recovery = matches!(
            proof_budget,
            Some(
                LeanTheoremBudget::Dense
                    | LeanTheoremBudget::SharedOrdinary
                    | LeanTheoremBudget::ShallowSharedOrdinary
            )
        ) || (proof_budget.is_none()
            && theorem_occurrences
                .is_some_and(|count| count > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES));
        let result = if initial_shape_recovery
            && !dense_projection_retry
            && !shared_ordinary_projection_search
            && !wide_theorem
            && !compact_dense_retry
            && use_default_budget
            && result
                .as_ref()
                .is_err_and(|error| kernel.can_retry_lean_shape_slots(error))
        {
            // Retry the same checking mode when its shape slots were exhausted.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.widen_lean_shape_slots();
            kernel.extend_lean_checking_budget(WIDER_CANONICAL_SHAPE_CHECKING_STEPS);
            check(&mut kernel, LeanTheoremCheckMode::WiderCanonicalShapeSlots).or(result)
        } else {
            result
        };
        let retry_ordinary_without_projections = proof_budget.is_none()
            && !wide_theorem
            && use_default_budget
            && theorem_occurrences.is_some_and(|count| {
                (SMALL_LEAN_THEOREM_OCCURRENCES + 1..SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES)
                    .contains(&count)
            })
            && result
                .as_ref()
                .is_err_and(|error| kernel.can_retry_without_projection_probes(error));
        let result = if proof_budget.is_none()
            && !wide_theorem
            && use_default_budget
            && theorem_occurrences.is_some_and(|count| {
                (SMALL_LEAN_THEOREM_OCCURRENCES + 1..SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES)
                    .contains(&count)
            })
            && result
                .as_ref()
                .is_err_and(|error| kernel.can_retry_natural_comparison_headroom(error))
        {
            // Give completed numeric comparisons more checking headroom while
            // keeping the allowances for individual comparison probes.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.extend_lean_natural_comparison_headroom();
            check(&mut kernel, LeanTheoremCheckMode::NaturalComparisonHeadroom).or(result)
        } else {
            result
        };
        let result = if use_default_budget
            && let (Some(occurrences), Err(error)) = (definition_occurrences, &result)
            && let Some(budget) = kernel.lean_definition_retry_budget(error)
        {
            // A small value can still require expensive comparisons of its
            // dependent types. Reuse the expanded terms and charge both checks.
            drop(kernel);
            kernel = new_kernel();
            kernel.configure_lean_declaration(None, false);
            kernel.configure_lean_definition(occurrences, false);
            kernel.set_checking_budget(budget);
            check(&mut kernel, LeanTheoremCheckMode::Initial).or(result)
        } else {
            result
        };
        let result = if matches!(proof_budget, Some(LeanTheoremBudget::Dense))
            && !wide_theorem
            && use_default_budget
            && theorem_occurrences
                .is_some_and(|count| count >= MAX_LARGE_DENSE_BODY_OCCURRENCES as usize)
            && result.as_ref().err().is_some_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::ConversionDepth
            }) {
            // Congruence and reduction can alternate under many dependent
            // binders even when the imported proof itself is shallow.
            drop(kernel);
            kernel = new_kernel();
            kernel.retry_lean_dense_conversion(theorem_occurrences);
            check(&mut kernel, LeanTheoremCheckMode::DeepConversion).or(result)
        } else {
            result
        };
        let result = if proof_budget.is_none()
            && !wide_theorem
            && use_default_budget
            && theorem_occurrences
                .is_some_and(|count| count > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES)
            && result.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::ConversionDepth
            }) {
            // Congruence can alternate with reduction through many dependent
            // binders even when the shared proof fits ordinary expansion.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.extend_lean_conversion_depth();
            check(&mut kernel, LeanTheoremCheckMode::DeepConversion).or(result)
        } else {
            result
        };
        let retry_structural_guards = theorem
            && proof_budget.is_none()
            && !wide_theorem
            && use_default_budget
            && result
                .as_ref()
                .is_err_and(|error| kernel.can_retry_structural_guards(error));
        let retry_symbolic_naturals =
            retry_structural_guards && kernel.can_retry_symbolic_naturals();
        let result = if theorem
            && use_default_budget
            && result
                .as_ref()
                .is_err_and(|error| kernel.can_retry_checked_division(error))
        {
            // Checked numeric division can still leave enclosing computation
            // too deep for the ordinary weak-head normalization stack.
            let initial_limit = kernel.checking_step_limit();
            drop(kernel);
            kernel = new_kernel();
            kernel.configure_lean_declaration(theorem_occurrences, false);
            kernel.extend_lean_division_normalization_depth();
            let checked = check(&mut kernel, LeanTheoremCheckMode::CheckedDivision);
            let checked = if initial_limit > kernel.checking_step_limit()
                && checked.as_ref().is_err_and(|error| {
                    LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
                }) {
                // This proof needed more than the small retry's budget.
                // Keep the initial limit and index only completed weak-head
                // normalizations when checking again at the same depth.
                drop(kernel);
                kernel = new_kernel();
                kernel.configure_lean_declaration(theorem_occurrences, true);
                kernel.set_checking_budget(initial_limit);
                kernel.enable_lookup_only_normalization_shapes();
                kernel.extend_lean_division_normalization_depth();
                check(&mut kernel, LeanTheoremCheckMode::CheckedDivisionWithLookup).or(checked)
            } else {
                checked
            };
            checked.or(result)
        } else {
            result
        };
        let result = if retry_structural_guards && result.is_err() {
            drop(kernel);
            kernel = new_kernel();
            kernel.retry_lean_structural_guards(theorem_occurrences);
            check(&mut kernel, LeanTheoremCheckMode::StructuralGuards).or(result)
        } else {
            result
        };
        let checked = if theorem
            && use_default_budget
            && result
                .as_ref()
                .is_err_and(|error| kernel.can_retry_proof_lets(error))
        {
            // A checked local definition can avoid expanding the witness into
            // every use of the proof. Recheck the entire theorem in a fresh
            // kernel and charge the first attempt through ReplayKernel::drop.
            drop(kernel);
            kernel = new_kernel();
            kernel.configure_lean_declaration(theorem_occurrences, false);
            kernel.retry_with_checked_proof_lets();
            let checked = check(&mut kernel, LeanTheoremCheckMode::CheckedProofLets);
            let checked = if checked
                .as_ref()
                .is_err_and(|error| Kernel::can_retry_small_proof(theorem_occurrences, error))
            {
                // A small witness can still compare large inferred types
                // after opening its lets. Recheck with composed keys for them.
                drop(kernel);
                kernel = new_kernel();
                kernel.configure_lean_declaration(theorem_occurrences, false);
                kernel.retry_composed_small_proof_lets();
                check(&mut kernel, LeanTheoremCheckMode::ComposedProofLets).or(checked)
            } else {
                checked
            };
            checked.or(result)
        } else if theorem
            && use_default_budget
            && result
                .as_ref()
                .is_err_and(|error| Kernel::can_retry_small_proof(theorem_occurrences, error))
        {
            // A small body can still compare large dependent types. If the
            // first check spent most of its allowance in unsuccessful
            // projection searches, try composed judgments without them first.
            let without_projections_first = result
                .as_ref()
                .is_err_and(|error| kernel.can_retry_without_projection_probes(error));
            let configure = |kernel: &mut Kernel, without_projections| {
                kernel.configure_lean_declaration(theorem_occurrences, false);
                kernel.retry_composed_small_proof();
                if without_projections {
                    kernel.disable_lean_projection_probes();
                    LeanTheoremCheckMode::ComposedSmallProofWithoutProjectionProbes
                } else {
                    LeanTheoremCheckMode::ComposedSmallProof
                }
            };
            drop(kernel);
            kernel = new_kernel();
            let mode = configure(&mut kernel, without_projections_first);
            let composed = check(&mut kernel, mode);
            if composed.as_ref().is_err_and(|error| {
                without_projections_first || kernel.can_retry_without_projection_probes(error)
            }) {
                drop(kernel);
                kernel = new_kernel();
                let mode = configure(&mut kernel, !without_projections_first);
                check(&mut kernel, mode).or(result)
            } else {
                composed.or(result)
            }
        } else {
            result
        };
        let checked = if theorem
            && use_default_budget
            && checked.as_ref().is_err_and(|error| {
                Kernel::can_retry_composed_medium_proof(theorem_occurrences, error)
            }) {
            // Leave room for the ordinary recovery and its later fallbacks.
            // The separate shape table admits only completed normalizations.
            let use_normalization_shapes = attempt_count.get() == 1
                && proof_budget.is_none()
                && shared_ordinary_recovery.is_none()
                && !wide_theorem
                && kernel.normalization_shapes_at_capacity();
            drop(kernel);
            kernel = new_kernel();
            let completed = use_normalization_shapes && {
                kernel.retry_composed_medium_with_normalization_shapes(theorem_occurrences);
                check(
                    &mut kernel,
                    LeanTheoremCheckMode::ComposedMediumProofWithNormalizationShapes,
                )
                .is_ok()
            };
            if completed {
                Ok(())
            } else {
                if use_normalization_shapes {
                    drop(kernel);
                    kernel = new_kernel();
                }
                kernel.retry_composed_medium_proof(theorem_occurrences);
                check(&mut kernel, LeanTheoremCheckMode::ComposedMediumProof).or(checked)
            }
        } else {
            checked
        };
        let short_retry = if !wide_theorem
            && !extended_compact_retry
            && use_default_budget
            && let Err(error) = &checked
        {
            match proof_budget {
                Some(LeanTheoremBudget::Dense)
                    if Kernel::can_retry_short_dense_proof(theorem_occurrences, error) =>
                {
                    Some(LeanTheoremCheckMode::ShortDenseProof)
                }
                None if Kernel::can_retry_small_proof(theorem_occurrences, error) => {
                    Some(LeanTheoremCheckMode::ShortSmallProof)
                }
                _ => None,
            }
        } else {
            None
        };
        let checked = if let Some(mode) = short_retry {
            // Drop the previous kernel to account for its work and recheck the
            // same expanded terms with shorter speculative comparisons.
            drop(kernel);
            kernel = new_kernel();
            kernel.retry_short_lean_proof(theorem_occurrences, proof_budget);
            let shortened = check(&mut kernel, mode);
            if matches!(mode, LeanTheoremCheckMode::ShortSmallProof)
                && shortened.as_ref().is_err_and(|error| {
                    LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
                })
            {
                // A syntactically small witness may contain a large closed
                // decision computation. Reserve room for the ordinary extended
                // check if the closure evaluator cannot complete it.
                let closed_checked = if attempt_count.get() + 1 < MAX_THEOREM_CHECK_ATTEMPTS
                    && let Some(program) = closed_boolean_program(value)
                {
                    drop(kernel);
                    kernel = new_kernel();
                    configure_initial(&mut kernel);
                    kernel.retry_closed_boolean_program(program);
                    check(&mut kernel, LeanTheoremCheckMode::ClosedBooleanProgram).is_ok()
                } else {
                    false
                };
                if closed_checked {
                    Ok(())
                } else {
                    drop(kernel);
                    kernel = new_kernel();
                    kernel.retry_short_lean_proof(theorem_occurrences, proof_budget);
                    kernel.extend_lean_short_small_proof_budget();
                    check(&mut kernel, LeanTheoremCheckMode::ExtendedShortSmallProof).or(checked)
                }
            } else {
                shortened.or(checked)
            }
        } else {
            checked
        };
        let checked = if retry_symbolic_naturals && checked.is_err() {
            // Preserve the ordinary proof and guard retries. Only an observed
            // deep chain of structural guards enters this conversion search.
            drop(kernel);
            kernel = new_kernel();
            kernel.retry_lean_symbolic_naturals(theorem_occurrences);
            check(&mut kernel, LeanTheoremCheckMode::SymbolicNaturals).or(checked)
        } else {
            checked
        };
        let mut extended_shared_mode = None;
        let checked = if let Some(SharedOrdinaryRecovery::MoreSteps(retry_steps)) =
            shared_ordinary_recovery
            && use_default_budget
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            }) {
            drop(kernel);
            kernel = new_kernel();
            kernel.retry_lean_shared_ordinary_proof(theorem_occurrences, retry_steps);
            let extended = check(&mut kernel, LeanTheoremCheckMode::SharedOrdinaryProof);
            if let Err(error) = &extended {
                if kernel.can_retry_lean_shape_slots(error) {
                    extended_shared_mode = Some(LeanTheoremCheckMode::WiderCanonicalShapeSlots);
                } else if retry_steps == LONG_SHARED_ORDINARY_CHECKING_STEPS
                    && LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
                {
                    // A long shared proof can exhaust its checking budget
                    // even when its canonical shapes fit the ordinary table.
                    extended_shared_mode = Some(LeanTheoremCheckMode::ExtendedSharedOrdinaryProof);
                }
            }
            extended.or(checked)
        } else {
            checked
        };
        let prioritize_conversion_memo = dense_projection_retry
            && !start_without_projection_probes
            && conversion_memo_full.get()
            && attempt_count.get() + 1 < MAX_THEOREM_CHECK_ATTEMPTS
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            });
        let checked = if prioritize_conversion_memo {
            // Try a larger conversion memo before another search with the
            // usual cap. Reserve an attempt for disabling projection probes.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.configure_lean_conversion_memo_recovery();
            check(
                &mut kernel,
                LeanTheoremCheckMode::WiderCanonicalConversionMemo,
            )
            .or(checked)
        } else {
            checked
        };
        let checked = if (proof_budget.is_none() || dense_projection_retry)
            && !compact_dense_retry
            && !wide_theorem
            && !start_without_projection_probes
            && use_default_budget
            && theorem_occurrences
                .is_some_and(|count| count > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES)
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            }) {
            // A speculative projection search can consume the budget before
            // ordinary reduction gets to the same operands. Keep projection
            // reduction and congruence available in the second check.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.disable_lean_projection_probes();
            check(&mut kernel, LeanTheoremCheckMode::WithoutProjectionProbes).or(checked)
        } else {
            checked
        };
        let checked = if retry_ordinary_without_projections && checked.is_err() {
            // Keep the existing recovery paths and try the ordinary budget
            // without the projection search that consumed the initial check.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.disable_lean_projection_probes();
            check(&mut kernel, LeanTheoremCheckMode::WithoutProjectionProbes).or(checked)
        } else {
            checked
        };
        let checked = if exhausted_extended_projection_search
            && attempt_count.get() < MAX_THEOREM_CHECK_ATTEMPTS
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            }) {
            // The ordinary fallbacks have also stopped. Give the bounded
            // projection search a larger share of the same checking budget.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.limit_lean_projection_search(32_000_000, 12_000_000);
            check(
                &mut kernel,
                LeanTheoremCheckMode::WiderLimitedProjectionSearch,
            )
            .or(checked)
        } else {
            checked
        };
        let checked = if let Some(mode) = extended_shared_mode
            && attempt_count.get() < MAX_THEOREM_CHECK_ATTEMPTS
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            }) {
            // Use the same shared-proof configuration after the existing
            // recovery paths have exhausted their fuel.
            drop(kernel);
            kernel = new_kernel();
            kernel.retry_lean_shared_ordinary_proof(
                theorem_occurrences,
                EXTENDED_SHARED_ORDINARY_CHECKING_STEPS,
            );
            if mode == LeanTheoremCheckMode::WiderCanonicalShapeSlots {
                kernel.widen_lean_shape_slots();
            }
            check(&mut kernel, mode).or(checked)
        } else {
            checked
        };
        let checked = if retry_without_changed_substitution
            && attempt_count.get() < MAX_THEOREM_CHECK_ATTEMPTS
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            }) {
            // Reusing a substituted expression can change which later
            // reductions share their operands. Recompute substitutions
            // when the memoized attempt exhausted its checking budget.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.disable_changed_lean_substitutions();
            kernel.enable_lean_shape_node_recovery();
            // This recovery recomputes substitutions and restarts type checking.
            // Give the uncached traversal its own allowance.
            kernel.extend_lean_checking_budget(128_000_000);
            check(
                &mut kernel,
                LeanTheoremCheckMode::WithoutChangedSubstitutionCache,
            )
            .or(checked)
        } else {
            checked
        };
        let checked = if dense_projection_retry
            && !prioritize_conversion_memo
            && conversion_memo_full.get()
            && attempt_count.get() < MAX_THEOREM_CHECK_ATTEMPTS
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            }) {
            // Retain more established conversions when the dense proof
            // filled that memo and its existing attempts ran out of fuel.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.configure_lean_conversion_memo_recovery();
            check(
                &mut kernel,
                LeanTheoremCheckMode::WiderCanonicalConversionMemo,
            )
            .or(checked)
        } else {
            checked
        };
        DefinitionCheck {
            kernel,
            checked,
            checking_attempts,
            checking_elapsed: checking_start.map(|start| start.elapsed()),
            theorem_type_checked: established_theorem_type,
        }
    }
}
