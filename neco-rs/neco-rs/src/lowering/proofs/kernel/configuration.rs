//! Kernel setup, resource budgets, retry policy, and cache diagnostics.
use super::*;

impl Kernel {
    pub fn new() -> Self {
        Self {
            budget: CheckingBudget::default(),
            conversion: ConversionCaches::new(),
            normalization: NormalizationState::new(),
            lean: LeanEnvironment::default(),
            policy: LeanReplayPolicy::new(),
            diagnostics: KernelDiagnostics::default(),
        }
    }
    pub(in crate::lowering::proofs) fn for_lean(
        structures: Arc<BTreeMap<String, Arc<Projection>>>,
    ) -> Self {
        let mut kernel = Self::new();
        kernel.lean.lean_structures = Some(structures);
        // Lean replay checks each declaration on its own bounded stack.
        kernel.normalization.whnf_depth = 640;
        kernel.conversion.type_comparison_probes = 6;
        // Exported dependent proofs may inspect several nested transports.
        kernel.budget.remaining = LEAN_CHECKING_BUDGET;
        kernel.budget.checking_budget = LEAN_CHECKING_BUDGET;
        kernel
    }

    pub(in crate::lowering::proofs) fn normalization_shapes_at_capacity(&self) -> bool {
        self.conversion
            .shaped_conversions
            .normalization_shape_limit_reached()
    }

    pub(in crate::lowering::proofs) fn enable_lookup_only_normalization_shapes(&mut self) {
        self.conversion
            .shaped_conversions
            .enable_lookup_only_normalization();
    }

    pub(in crate::lowering::proofs) fn enable_scoped_normalization_admission(&mut self) {
        self.normalization.scoped_normalization_admission = true;
        self.normalization.normalized_application_capacity = SCOPED_NORMALIZED_APPLICATION_CAPACITY;
    }

    pub(in crate::lowering::proofs) fn enable_dense_capture_batches(&mut self) {
        self.normalization.batch_reduction_captures = true;
    }

    pub(in crate::lowering::proofs) fn reused_changed_lean_substitutions(&self) -> bool {
        self.normalization
            .absent_in_application_results
            .iter()
            .chain(&self.normalization.absent_in_beta_bodies)
            .any(|cache| cache.reused_changed)
    }

    pub(in crate::lowering::proofs) fn disable_changed_lean_substitutions(&mut self) {
        for cache in self
            .normalization
            .absent_in_application_results
            .iter_mut()
            .chain(&mut self.normalization.absent_in_beta_bodies)
        {
            cache.disable_changed_cache();
        }
    }

    pub(in crate::lowering::proofs) fn configure_lean_declaration(
        &mut self,
        theorem_occurrences: Option<usize>,
        use_default_budget: bool,
    ) {
        // The first costly successful check supplies the key for an empty memo.
        self.normalization.natural_programs.remaining =
            use_default_budget.then_some(NaturalPrograms::DEFAULT_FUEL);
        self.policy.probe_nullary_recursor_heads =
            use_default_budget && theorem_occurrences.is_some();
        self.enable_checked_term_cache();
        let large_theorem = theorem_occurrences
            .is_some_and(|occurrences| occurrences > LARGE_JUDGMENT_PROOF_OCCURRENCES);
        let diagnostic = self.diagnostics.cache_stats.is_some();
        self.normalization.absent_in_application_results =
            large_theorem.then(|| AbsentVariables::for_large_lean_proof(diagnostic));
        if large_theorem {
            // Repeated reductions of shared proof terms can revisit the same
            // beta body and can check several binders against one argument.
            self.normalization
                .absent_in_beta_bodies
                .get_or_insert_with(|| AbsentVariables::for_large_lean_proof(diagnostic));
            self.normalization.batch_reduction_captures = true;
        }
        // Shared large proofs benefit from composing the syntax of each
        // judgment from already indexed subterms.
        let wider_memos = theorem_occurrences.is_some_and(|occurrences| {
            (MAX_LARGE_LEAN_THEOREM_OCCURRENCES + 1..=LARGE_JUDGMENT_PROOF_OCCURRENCES)
                .contains(&occurrences)
        });
        self.conversion.canonical_judgments = (wider_memos || large_theorem)
            .then(|| Box::new(canonical_shape::CanonicalJudgments::wider_memos()));
        // Short probes give ordinary reduction more of the budget on
        // heavily shared proofs. An explicit step ceiling keeps the
        // probe allowance chosen for the same expression size.
        self.policy.shorten_lean_probes =
            theorem_occurrences.is_some_and(|count| count > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES);
        self.conversion.shaped_inferences = (self.policy.shorten_lean_probes && use_default_budget)
            .then(|| Box::new(shape_cache::ShapeInferences::new()));
        if self.policy.shorten_lean_probes
            && let Some(memo) = &mut self.conversion.canonical_judgments
        {
            memo.enable_quotient_shapes();
        }
        self.conversion.judgment_key_search.visit_limit = if large_theorem {
            LARGE_JUDGMENT_KEY_VISITS
        } else {
            JUDGMENT_KEY_VISITS
        };
        // On moderately large proofs, compare checked unary applications
        // by type before inspecting their arguments. Larger shared proofs
        // already use the wider judgment search and keep the narrower probe.
        self.policy.single_argument_known_proofs = wider_memos
            && theorem_occurrences
                .is_some_and(|count| count >= MIN_SINGLE_ARGUMENT_PROOF_OCCURRENCES);
        self.normalization.fix_normalization = FixNormalization::Disabled;
        // Repeated unfolding of the same fixpoint can reuse its substituted body.
        self.normalization.fix_substitutions =
            (use_default_budget && wider_memos).then(FixSubstitutions::default);
        let Some(occurrences) = theorem_occurrences.filter(|_| use_default_budget) else {
            return;
        };
        if large_theorem && !self.policy.shorten_lean_probes {
            // Keep more context-independent normal forms on large proofs
            // where repeated normalization would consume the ordinary budget.
            self.normalization.normalized_application_capacity =
                LARGE_THEOREM_NORMALIZED_APPLICATION_CAPACITY;
            self.normalization.fix_normalization = FixNormalization::Pending { lookup_only: false };
        }
        let total = match occurrences {
            0..=SMALL_LEAN_THEOREM_OCCURRENCES => LEAN_CHECKING_BUDGET,
            65_537..=MAX_LARGE_LEAN_THEOREM_OCCURRENCES => LARGE_LEAN_THEOREM_BUDGET,
            131_073..=MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES => VERY_LARGE_LEAN_THEOREM_BUDGET,
            _ => SHARED_LEAN_THEOREM_BUDGET,
        };
        let total = self.scaled_lean_budget(total);
        self.budget.extend(total);
    }

    pub(in crate::lowering::proofs) fn configure_lean_theorem_normalization(
        &mut self,
        theorem_occurrences: Option<usize>,
        ty: &Expr,
    ) {
        // Small closed checks can spend most of their work evaluating
        // the proposition, even when the exported witness is brief.
        if theorem_occurrences.is_some_and(|count| count <= SMALL_LEAN_THEOREM_OCCURRENCES)
            && !matches!(ty, Expr::Pi(..))
        {
            self.normalization.normalized_application_capacity =
                CLOSED_THEOREM_NORMALIZED_APPLICATION_CAPACITY;
        }
    }

    pub(in crate::lowering::proofs) fn set_lean_delta_priorities(
        &mut self,
        priorities: Arc<HashMap<u32, LeanDeltaPriority>>,
    ) {
        self.lean.lean_delta_priorities = Some(priorities);
    }

    pub(in crate::lowering::proofs) fn extend_shared_lean_theorem_budget(
        &mut self,
        use_default_budget: bool,
        proof: LeanTheoremBudget,
    ) {
        self.policy.prioritized_lean_delta =
            use_default_budget && matches!(proof, LeanTheoremBudget::ShallowSharedOrdinary);
        let default_large_dense =
            use_default_budget && matches!(proof, LeanTheoremBudget::LargeDense);
        // Early beta comparison on dense imports can spend more on nested
        // conversions than the ordinary reduction of the same terms.
        self.policy.paired_beta_enabled = !default_large_dense;
        if default_large_dense {
            // Dense imports already use their own scoped normalization policy.
            self.normalization.fix_normalization = FixNormalization::Disabled;
        }
        self.policy.reduce_two_branch_recursors = default_large_dense;
        let default_very_large_dense = default_large_dense && self.policy.shorten_lean_probes;
        self.policy.shorten_dense_projection_probes = default_very_large_dense;
        if default_very_large_dense {
            self.normalization.fix_substitutions = Some(FixSubstitutions::default());
        } else if !use_default_budget {
            self.normalization.fix_substitutions = None;
        }
        let budget = match proof {
            LeanTheoremBudget::Deep => SHARED_LEAN_THEOREM_BUDGET,
            LeanTheoremBudget::SharedOrdinary
                if self.budget.checking_budget
                    == self.scaled_lean_budget(VERY_LARGE_LEAN_THEOREM_BUDGET) =>
            {
                SHARED_ORDINARY_LEAN_THEOREM_BUDGET
            }
            LeanTheoremBudget::ShallowSharedOrdinary
                if self.budget.checking_budget
                    == self.scaled_lean_budget(VERY_LARGE_LEAN_THEOREM_BUDGET) =>
            {
                SHALLOW_SHARED_ORDINARY_LEAN_THEOREM_BUDGET
            }
            LeanTheoremBudget::SharedOrdinary | LeanTheoremBudget::ShallowSharedOrdinary => return,
            LeanTheoremBudget::DeepSharedOrdinary | LeanTheoremBudget::DeepCompactOrdinary => {
                if use_default_budget {
                    self.enable_lookup_only_normalization_shapes();
                    if let FixNormalization::Pending { lookup_only } =
                        &mut self.normalization.fix_normalization
                    {
                        *lookup_only = true;
                    }
                    if matches!(proof, LeanTheoremBudget::DeepCompactOrdinary) {
                        self.normalization.fix_substitutions = Some(FixSubstitutions::default());
                    }
                }
                if matches!(proof, LeanTheoremBudget::DeepCompactOrdinary) {
                    DEEP_COMPACT_ORDINARY_LEAN_THEOREM_BUDGET
                } else {
                    DEEP_SHARED_ORDINARY_LEAN_THEOREM_BUDGET
                }
            }
            LeanTheoremBudget::Dense => DENSE_LEAN_THEOREM_BUDGET,
            LeanTheoremBudget::LargeDense => WIDE_LEAN_THEOREM_BUDGET,
        };
        if use_default_budget {
            self.extend_lean_checking_budget(budget);
        }
    }

    pub(in crate::lowering::proofs) fn extend_lean_compact_dense_checking_budget(&mut self) {
        const COMPACT_DENSE_CHECKING_BUDGET: usize = 384_000_000;
        self.extend_lean_checking_budget(COMPACT_DENSE_CHECKING_BUDGET);
    }

    pub(in crate::lowering::proofs) fn configure_lean_extended_compact_body(&mut self) {
        const EXTENDED_COMPACT_CHECKING_BUDGET: usize = 512_000_000;
        self.extend_lean_checking_budget(EXTENDED_COMPACT_CHECKING_BUDGET);
        if let Some(memo) = &mut self.conversion.canonical_judgments {
            // The extended import has already materialized a large scoped graph.
            // Retain completed judgments as new entries are encountered.
            memo.widen_conversion_memo();
            memo.widen_checking_memo();
        }
    }

    pub(in crate::lowering::proofs) fn extend_lean_checking_budget(&mut self, budget: usize) {
        let budget = self.scaled_lean_budget(budget);
        self.budget.extend(budget);
    }

    pub(in crate::lowering::proofs) fn configure_lean_wide_theorem(
        &mut self,
        use_default_budget: bool,
    ) {
        self.normalization.absent_in_beta_bodies =
            Some(AbsentVariables::new(self.diagnostics.cache_stats.is_some()));
        if let Some(memo) = &mut self.conversion.canonical_judgments {
            memo.enable_recent_checking();
        }
        if use_default_budget {
            self.policy.reduce_two_branch_recursors = true;
            self.set_checking_budget(self.scaled_lean_budget(WIDE_LEAN_THEOREM_BUDGET));
        }
    }

    pub(in crate::lowering::proofs) fn memoize_lean_inductive_judgments(&mut self) {
        self.enable_checked_term_cache();
        self.conversion.canonical_judgments = Some(Box::default());
    }

    pub(in crate::lowering::proofs) fn set_checked_lean_theorems(
        &mut self,
        theorems: Arc<HashSet<String>>,
    ) {
        self.lean.checked_lean_theorems = Some(theorems);
    }

    pub(in crate::lowering::proofs) fn can_retry_lean_shape_slots(&self, error: &str) -> bool {
        error == CHECKING_STEP_LIMIT
            && self
                .conversion
                .canonical_judgments
                .as_ref()
                .is_some_and(|memo| memo.exhausted_shape_slots())
    }

    pub(in crate::lowering::proofs) fn widen_lean_shape_slots(&mut self) {
        if let Some(memo) = &mut self.conversion.canonical_judgments {
            memo.widen_shape_slots();
        }
    }

    pub(in crate::lowering::proofs) fn enable_lean_application_memo_growth(&mut self) {
        if let Some(memo) = &mut self.conversion.canonical_judgments {
            memo.enable_application_memo_growth();
        }
    }

    pub(in crate::lowering::proofs) fn full_lean_canonical_memos(&self) -> [bool; 2] {
        self.conversion
            .canonical_judgments
            .as_ref()
            .map_or([false; 2], |memo| {
                [
                    !memo.has_room(JudgmentKind::Conversion),
                    !memo.has_room(JudgmentKind::Checking),
                ]
            })
    }

    pub(in crate::lowering::proofs) fn configure_lean_conversion_memo_recovery(&mut self) {
        self.limit_lean_projection_search(256_000_000, 12_000_000);
        self.widen_lean_conversion_judgments();
    }

    pub(in crate::lowering::proofs) fn widen_lean_conversion_judgments(&mut self) {
        if let Some(memo) = &mut self.conversion.canonical_judgments {
            memo.widen_conversion_memo();
            memo.widen_application_memo();
            memo.widen_shape_slots();
            memo.enable_shape_node_recovery();
        }
    }

    pub(in crate::lowering::proofs) fn enable_lean_shape_node_recovery(&mut self) {
        if let Some(memo) = &mut self.conversion.canonical_judgments {
            memo.enable_shape_node_recovery();
        }
    }

    pub(in crate::lowering::proofs) fn set_lean_numeral_types(
        &mut self,
        types: &Arc<Vec<LeanNumeralType>>,
    ) {
        self.lean.lean_numeral_types = (!types.is_empty()).then(|| types.clone());
    }

    pub(in crate::lowering::proofs) fn set_projected_natural_operations(
        &mut self,
        operations: &Arc<Vec<ProjectedNaturalOperation>>,
    ) {
        self.lean.projected_natural_operations =
            (!operations.is_empty()).then(|| operations.clone());
    }

    pub(in crate::lowering::proofs) fn derive_projected_natural_operation(
        &mut self,
        operation: Arc<NaturalOperation>,
        left: u64,
        right: u64,
    ) -> Option<ProjectedNaturalOperation> {
        let applied = apply(
            apply(operation.body.as_ref().clone(), Expr::Var(left)),
            Expr::Var(right),
        );
        let mut context = KernelContext::from([
            (left, operation.naturals.family.clone()),
            (right, operation.naturals.family.clone()),
        ]);
        // A template keeps only the reduction of its checked body. Use
        // Lean's reduction rules without inheriting caller caches or registries.
        let mut normalizer = Self::for_lean(Arc::default());
        normalizer.set_checking_budget(self.budget.remaining.min(2048));
        let reduced = normalizer.whnf_in(&applied, &mut context);
        self.budget.remaining -= normalizer.checking_steps_used();
        ProjectedNaturalOperation::from_checked_reduction(operation, reduced.ok()?, left, right)
    }

    pub(super) fn lean_numeral_type(&self, function: &Expr, argument: &Expr) -> Option<&Expr> {
        let types = self.lean.lean_numeral_types.as_ref()?;
        let Expr::Apply(instance, instance_index) = argument else {
            return None;
        };
        let Expr::LeanNat(instance_digits, instance_family) = instance_index.as_ref() else {
            return None;
        };
        let Expr::Apply(head, index) = function else {
            return None;
        };
        let Expr::LeanNat(digits, family) = index.as_ref() else {
            return None;
        };
        let Expr::Apply(projection, carrier) = head.as_ref() else {
            return None;
        };
        if digits != instance_digits || !Arc::ptr_eq(family, instance_family) {
            return None;
        }
        types
            .iter()
            .find(|checked| {
                Arc::ptr_eq(family, &checked.naturals)
                    && same_lean_reference(projection, &checked.projection)
                    && same_lean_reference(carrier, &checked.carrier)
                    && same_lean_reference(instance, &checked.instance)
            })
            .map(|checked| &checked.carrier)
    }

    pub(in crate::lowering::proofs) fn set_lean_fieldless_type_heads(
        &mut self,
        families: Arc<BTreeMap<String, usize>>,
    ) {
        self.lean.lean_fieldless_type_heads = Some(families);
    }

    pub(in crate::lowering::proofs) fn configure_lean_definition(
        &mut self,
        body_occurrences: usize,
        use_default_budget: bool,
    ) {
        self.conversion.judgment_key_search.failed_at_limit = Some(0);
        const LARGE_DEFINITION_OCCURRENCES: usize = 1_048_576;
        const LARGE_DEFINITION_BUDGET: usize = 32_000_000;
        if body_occurrences > LARGE_DEFINITION_OCCURRENCES {
            self.conversion.canonical_judgments = Some(Box::default());
            if use_default_budget {
                let total = self.scaled_lean_budget(LARGE_DEFINITION_BUDGET);
                self.budget.extend(total);
            }
        }
    }

    pub(in crate::lowering::proofs) fn lean_definition_retry_budget(
        &self,
        error: &str,
    ) -> Option<usize> {
        const TOTAL_DEFINITION_RETRY_BUDGET: usize = 16_000_000;
        (error == CHECKING_STEP_LIMIT
            && self.budget.checking_budget == self.scaled_lean_budget(LEAN_CHECKING_BUDGET))
        .then(|| {
            self.scaled_lean_budget(TOTAL_DEFINITION_RETRY_BUDGET)
                .saturating_sub(self.replay_checking_steps_used())
        })
        .filter(|&remaining| remaining != 0)
    }

    pub(super) fn record_natural_computation(&mut self, function: NaturalFunction) {
        self.normalization.evaluated_checked_division |= matches!(
            function,
            NaturalFunction::Divide | NaturalFunction::Remainder
        );
    }

    pub(in crate::lowering::proofs) fn can_retry_structural_guards(&self, error: &str) -> bool {
        error == WHNF_DEPTH_LIMIT && self.normalization.structural_guard_depth_failures >= 64
    }

    pub(in crate::lowering::proofs) fn can_retry_natural_comparison_headroom(
        &self,
        error: &str,
    ) -> bool {
        error == CHECKING_STEP_LIMIT
            && self.budget.checking_budget
                == self.scaled_lean_budget(VERY_LARGE_LEAN_THEOREM_BUDGET)
            && self
                .normalization
                .completed_natural_comparison_extension_steps
                >= self.budget.checking_budget / 16
    }

    pub(in crate::lowering::proofs) fn extend_lean_natural_comparison_headroom(&mut self) {
        self.extend_lean_checking_budget(32_000_000);
    }

    pub(in crate::lowering::proofs) fn can_retry_symbolic_naturals(&self) -> bool {
        self.lean
            .projected_natural_operations
            .as_ref()
            .is_some_and(|ops| !ops.is_empty())
    }

    pub(in crate::lowering::proofs) fn retry_lean_symbolic_naturals(
        &mut self,
        occurrences: Option<usize>,
    ) {
        self.configure_lean_declaration(occurrences, true);
        self.normalization.symbolic_natural_comparison = SymbolicNaturalComparison::Ready;
    }

    pub(in crate::lowering::proofs) fn retry_lean_structural_guards(
        &mut self,
        occurrences: Option<usize>,
    ) {
        self.configure_lean_declaration(occurrences, true);
        self.extend_lean_checking_budget(16_000_000);
        self.normalization.iterate_lean_structural_guards = true;
    }

    pub(in crate::lowering::proofs) fn retry_lean_shared_ordinary_proof(
        &mut self,
        occurrences: Option<usize>,
        retry_steps: usize,
    ) {
        self.configure_lean_declaration(occurrences, true);
        self.extend_lean_checking_budget(retry_steps);
    }

    pub(in crate::lowering::proofs) fn limit_lean_projection_search(
        &mut self,
        checking_steps: usize,
        inconclusive_steps: usize,
    ) {
        self.set_checking_budget(self.scaled_lean_budget(checking_steps));
        self.policy.remaining_inconclusive_projection_steps =
            Some(self.scaled_lean_budget(inconclusive_steps));
    }

    pub(in crate::lowering::proofs) fn exhausted_lean_projection_search(
        &self,
        error: &str,
    ) -> bool {
        error == CHECKING_STEP_LIMIT
            && self.policy.remaining_inconclusive_projection_steps == Some(0)
    }

    pub(in crate::lowering::proofs) fn disable_lean_projection_probes(&mut self) {
        self.policy.probe_lean_projections = false;
    }

    pub(in crate::lowering::proofs) fn limit_lean_check_without_projection_probes(
        &mut self,
        checking_steps: usize,
    ) {
        self.set_checking_budget(self.scaled_lean_budget(checking_steps));
        self.disable_lean_projection_probes();
    }

    pub(in crate::lowering::proofs) fn can_retry_checked_division(&self, error: &str) -> bool {
        self.normalization.evaluated_checked_division && error == WHNF_DEPTH_LIMIT
    }

    pub(in crate::lowering::proofs) fn extend_lean_division_normalization_depth(&mut self) {
        // The replay worker has a fixed 64 MiB stack. Leave the usual depth
        // unchanged and use this bound only on one arithmetic retry.
        self.normalization.whnf_depth = 768;
    }

    pub(in crate::lowering::proofs) fn can_retry_proof_lets(&self, error: &str) -> bool {
        self.policy.abstract_proof_let_seen && error == CHECKING_STEP_LIMIT
    }

    pub(in crate::lowering::proofs) fn can_retry_composed_medium_proof(
        occurrences: Option<usize>,
        error: &str,
    ) -> bool {
        error == CHECKING_STEP_LIMIT
            && occurrences.is_some_and(|count| {
                (SMALL_LEAN_THEOREM_OCCURRENCES + 1..=MAX_LARGE_LEAN_THEOREM_OCCURRENCES)
                    .contains(&count)
            })
    }

    pub(in crate::lowering::proofs) fn can_retry_short_dense_proof(
        occurrences: Option<usize>,
        error: &str,
    ) -> bool {
        error == CHECKING_STEP_LIMIT
            && occurrences.is_some_and(|count| count <= MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES)
    }

    pub(in crate::lowering::proofs) fn retry_short_lean_proof(
        &mut self,
        occurrences: Option<usize>,
        proof_budget: Option<LeanTheoremBudget>,
    ) {
        self.configure_lean_declaration(occurrences, true);
        if let Some(proof_budget) = proof_budget {
            self.extend_shared_lean_theorem_budget(true, proof_budget);
        }
        // Keep the same per-attempt limit while giving ordinary reduction a
        // larger share of it when the standard probes exhausted the first check.
        self.policy.shorten_lean_probes = true;
    }

    pub(in crate::lowering::proofs) fn extend_lean_short_small_proof_budget(&mut self) {
        const EXTENDED_SHORT_SMALL_STEPS: usize = 24_000_000;
        self.extend_lean_checking_budget(EXTENDED_SHORT_SMALL_STEPS);
    }

    pub(in crate::lowering::proofs) fn retry_lean_dense_conversion(
        &mut self,
        occurrences: Option<usize>,
    ) {
        const DEEP_CONVERSION_CHECKING_BUDGET: usize = 256_000_000;
        self.configure_lean_declaration(occurrences, true);
        self.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::Dense);
        self.enable_lookup_only_normalization_shapes();
        self.extend_lean_checking_budget(DEEP_CONVERSION_CHECKING_BUDGET);
        self.extend_lean_conversion_depth();
    }

    pub(in crate::lowering::proofs) fn extend_lean_conversion_depth(&mut self) {
        // Lean replay runs on a dedicated 64 MiB stack.
        self.normalization.conversion_depth = 768;
    }

    pub(in crate::lowering::proofs) fn retry_composed_medium_proof(
        &mut self,
        occurrences: Option<usize>,
    ) {
        const MEDIUM_PROOF_RETRY_BUDGET: usize = 100_000_000;
        self.set_checking_budget(self.scaled_lean_budget(MEDIUM_PROOF_RETRY_BUDGET));
        self.configure_lean_declaration(occurrences, false);
        self.conversion.canonical_judgments =
            Some(Box::new(canonical_shape::CanonicalJudgments::wider_memos()));
        self.policy.retrying_composed_proof = true;
    }

    pub(in crate::lowering::proofs) fn retry_composed_medium_with_normalization_shapes(
        &mut self,
        occurrences: Option<usize>,
    ) {
        const NORMALIZATION_SHAPE_RETRY_STEPS: usize = 24_000_000;
        self.retry_composed_medium_proof(occurrences);
        self.set_checking_budget(self.scaled_lean_budget(NORMALIZATION_SHAPE_RETRY_STEPS));
        self.enable_lookup_only_normalization_shapes();
    }

    pub(in crate::lowering::proofs) fn retry_with_checked_proof_lets(&mut self) {
        const RETRY_STEPS: usize = 1_000_000;
        self.set_checking_budget(self.scaled_lean_budget(RETRY_STEPS));
        self.policy.use_proof_let_definitions = true;
    }

    pub(in crate::lowering::proofs) fn can_retry_small_proof(
        occurrences: Option<usize>,
        error: &str,
    ) -> bool {
        error == CHECKING_STEP_LIMIT
            && occurrences.is_some_and(|count| count <= SMALL_LEAN_THEOREM_OCCURRENCES)
    }

    pub(in crate::lowering::proofs) fn retry_composed_small_proof(&mut self) {
        self.conversion.canonical_judgments = Some(Box::default());
        self.policy.retrying_composed_proof = true;
        // Preserve the replacement layout used by this recovery path.
        // Sharing the root changes which judgments its caches retain.
        self.policy.share_application_result_arguments = false;
    }

    pub(in crate::lowering::proofs) fn can_retry_without_projection_probes(
        &self,
        error: &str,
    ) -> bool {
        error == CHECKING_STEP_LIMIT
            && self.policy.inconclusive_projection_steps >= self.budget.checking_budget.div_ceil(2)
    }

    pub(in crate::lowering::proofs) fn retry_composed_small_proof_lets(&mut self) {
        const RETRY_STEPS: usize = 4_000_000;
        self.set_checking_budget(self.scaled_lean_budget(RETRY_STEPS));
        self.policy.use_proof_let_definitions = true;
        self.conversion.canonical_judgments = Some(Box::default());
        self.policy.share_application_result_arguments = false;
    }

    pub(in crate::lowering::proofs) fn multiply_lean_checking_budget(
        &mut self,
        multiplier: std::num::NonZeroUsize,
    ) {
        self.budget.lean_budget_multiplier = multiplier.get();
        self.set_checking_budget(self.scaled_lean_budget(LEAN_CHECKING_BUDGET));
    }

    pub(super) fn scaled_lean_budget(&self, base: usize) -> usize {
        self.budget.scaled(base)
    }

    pub(in crate::lowering::proofs) fn set_checking_budget(&mut self, steps: usize) {
        self.budget.set(steps);
        self.policy.inconclusive_projection_steps = 0;
    }

    #[cold]
    pub(super) fn trace_checking_fuel(
        &mut self,
        call: LeanCheckingFuelCall,
        context: &KernelContext,
        operands: &[&Expr],
    ) {
        // Subprobes can run out of their reservation and resume ordinary
        // checking. Sample calls returning past those reservation boundaries.
        if self.budget.reserved_steps != 0 || self.diagnostics.cache_stats.is_none() {
            return;
        }
        let steps = self.checking_steps_used();
        if let Some(tracker) = &mut self.diagnostics.cache_stats {
            tracker.checking_fuel_returned(
                call,
                steps,
                self.budget.checking_budget,
                context,
                operands,
            );
        }
    }

    pub(in crate::lowering::proofs) fn finish_lean_checking_attempt(
        &mut self,
        attempt: usize,
        result: &KResult<()>,
    ) {
        if let Some(tracker) = &mut self.diagnostics.cache_stats {
            tracker.finish_checking_attempt(
                attempt,
                result
                    .as_ref()
                    .is_err_and(|error| error == CHECKING_STEP_LIMIT),
            );
        }
    }

    pub(in crate::lowering::proofs) fn checking_step_limit(&self) -> usize {
        self.budget.checking_budget
    }

    pub(in crate::lowering::proofs) fn checking_steps_used(&self) -> usize {
        self.budget.spent()
    }

    pub(in crate::lowering::proofs) fn replay_checking_steps_used(&self) -> usize {
        self.checking_steps_used()
            .saturating_add(self.normalization.natural_programs.extra_steps())
            .saturating_add(self.closed_boolean_steps())
    }

    pub(in crate::lowering::proofs) fn closed_boolean_steps(&self) -> usize {
        self.normalization
            .closed_boolean_evaluation
            .as_ref()
            .map_or(0, |evaluation| {
                ClosedBooleanEvaluation::LIMIT - evaluation.remaining
            })
    }

    pub(in crate::lowering::proofs) fn replay_checking_step_limit(&self) -> usize {
        if self.normalization.closed_boolean_evaluation.is_some() {
            self.checking_step_limit()
                .saturating_add(ClosedBooleanEvaluation::LIMIT)
        } else {
            self.checking_step_limit()
        }
    }

    pub(in crate::lowering::proofs) fn retry_closed_boolean_program(
        &mut self,
        program: ClosedBooleanProgram,
    ) {
        self.extend_lean_checking_budget(24_000_000);
        self.normalization.closed_boolean_evaluation = Some(ClosedBooleanEvaluation {
            program,
            remaining: ClosedBooleanEvaluation::LIMIT,
        });
    }

    pub(in crate::lowering::proofs) fn with_limited_checking<R>(
        &mut self,
        limit: usize,
        check: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let reserved = self.reserve_checking_steps(self.budget.remaining.min(limit));
        let result = check(self);
        self.release_checking_steps(reserved);
        result
    }

    pub(super) fn reserve_checking_steps(&mut self, allowance: usize) -> usize {
        self.budget.reserve(allowance)
    }

    pub(super) fn release_checking_steps(&mut self, reserved: usize) {
        self.budget.release(reserved);
    }

    pub(in crate::lowering::proofs) fn enable_cache_stats(&mut self) {
        self.diagnostics.cache_stats = Some(Box::default());
        self.conversion.judgment_key_search.activity = Some(Box::default());
        for cache in [
            &mut self.normalization.absent_in_application_results,
            &mut self.normalization.absent_in_beta_bodies,
        ]
        .into_iter()
        .flatten()
        {
            cache
                .activity
                .get_or_insert_with(LeanSubstitutionAbsenceActivity::default);
        }
    }

    pub(in crate::lowering::proofs) fn cache_stats(&self) -> Option<LeanReplayCacheStats> {
        let mut stats = self.diagnostics.cache_stats.as_ref()?.snapshot();
        stats.natural_program_steps = self.normalization.natural_programs.transitions;
        stats.natural_program_hits = self.normalization.natural_programs.hits;
        stats.exact_conversion_entries = self.conversion.exact_conversions.len();
        stats.normalization_storage.application_entries =
            self.normalization.normalized_applications.len();
        stats.normalization_storage.application_capacity =
            self.normalization.normalized_application_capacity;
        (
            stats.normalization_storage.shape_nodes,
            stats.normalization_storage.shape_results,
        ) = self.conversion.shaped_conversions.normalization_occupancy();
        stats.normalization_storage.shape_limit_reached = self
            .conversion
            .shaped_conversions
            .normalization_shape_limit_reached();
        if let FixNormalization::Active(cache) = &self.normalization.fix_normalization {
            (
                stats.fix_normalization_shapes,
                stats.fix_normalization_entries,
            ) = cache.normalization_occupancy();
        }
        if let Some(memo) = &self.conversion.shared_syntax
            && let Some(activity) = memo.activity
        {
            stats.shared_syntax = activity;
        }
        stats.substitution_absence_hits = self
            .normalization
            .absent_in_application_results
            .as_ref()
            .map_or(0, |cache| cache.hits);
        stats.beta_substitution_absence_hits = self
            .normalization
            .absent_in_beta_bodies
            .as_ref()
            .map_or(0, |cache| cache.hits);
        stats.substitution_absence_activity = self
            .normalization
            .absent_in_application_results
            .as_ref()
            .and_then(|cache| cache.activity)
            .unwrap_or_default();
        stats.beta_substitution_absence_activity = self
            .normalization
            .absent_in_beta_bodies
            .as_ref()
            .and_then(|cache| cache.activity)
            .unwrap_or_default();
        if self.policy.use_proof_let_definitions {
            stats.proof_let_retry_steps = self.checking_steps_used();
        }
        if self.policy.retrying_composed_proof {
            stats.composed_proof_retry_steps = self.checking_steps_used();
        }
        if let Some(keys) = &self.conversion.judgment_key_search.activity {
            stats.conversion_keys = keys[JudgmentKind::Conversion as usize];
            stats.checking_keys = keys[JudgmentKind::Checking as usize];
            if let Some(memo) = &self.conversion.canonical_judgments {
                // Both kinds of judgment share one table.
                let (nodes, limit) = memo.shape_nodes();
                stats.conversion_keys.composed_nodes = nodes;
                let (entries, application_limit, sweeps) = memo.application_memo_stats();
                stats.conversion_keys.composed_peak_application_entries = entries;
                stats.conversion_keys.composed_application_limit_at_peak = application_limit;
                stats.conversion_keys.composed_application_memo_sweeps = sweeps;
                stats.conversion_keys.composed_peak_shape_nodes = nodes;
                stats.conversion_keys.composed_shape_node_limit_at_peak = limit;
                (
                    stats.conversion_keys.composed_peak_shape_slots,
                    stats.conversion_keys.composed_shape_slot_limit_at_peak,
                ) = memo.shape_slots();
                stats.conversion_keys.composed_entries =
                    memo.judgment_count(JudgmentKind::Conversion);
                stats.checking_keys.composed_entries = memo.judgment_count(JudgmentKind::Checking);
                stats.conversion_keys.composed_entry_limit_at_peak =
                    memo.entry_limit(JudgmentKind::Conversion);
                stats.checking_keys.composed_entry_limit_at_peak =
                    memo.entry_limit(JudgmentKind::Checking);
                if let Some((entries, hits, evictions)) = memo.recent_checking_stats() {
                    stats.checking_keys.composed_recent_entries = entries;
                    stats.checking_keys.composed_recent_hits = hits;
                    stats.checking_keys.composed_recent_evictions = evictions;
                }
            }
        }
        Some(stats)
    }

    pub(super) fn record_cache_hit(&mut self, kind: CacheKind, structural: bool) {
        if let Some(tracker) = &mut self.diagnostics.cache_stats {
            tracker.hit(kind, structural);
        }
    }

    pub(super) fn record_cache_miss<'a>(
        &mut self,
        kind: CacheKind,
        steps: usize,
        successful: bool,
        scope: Option<&'a Arc<u8>>,
        operands: impl FnOnce() -> Option<MissOperands<'a>>,
    ) {
        if let Some(tracker) = &mut self.diagnostics.cache_stats {
            tracker.miss(kind, steps, successful, scope, operands);
        }
    }

    pub(super) fn conversion_probe_start(&self) -> Option<usize> {
        self.diagnostics
            .cache_stats
            .as_ref()
            .map(|tracker| tracker.conversion_probe_steps())
    }

    pub(super) fn record_conversion_probe(
        &mut self,
        started: Option<usize>,
        select: impl FnOnce(&mut LeanConversionProbes) -> &mut LeanConversionProbeStats,
        steps: usize,
        success: bool,
    ) {
        if let Some((tracker, started)) = self.diagnostics.cache_stats.as_mut().zip(started) {
            tracker.conversion_probe_finished(started, select, steps, success);
        }
    }

    pub(super) fn tick(&mut self) -> KResult<()> {
        self.budget.remaining = self
            .budget
            .remaining
            .checked_sub(1)
            .ok_or(CHECKING_STEP_LIMIT)?;
        Ok(())
    }
}
