//! Definitional equality, conversion search, and proof irrelevance.
use super::*;

impl Kernel {
    pub fn equal(&mut self, a: &Expr, b: &Expr) -> KResult<bool> {
        self.equal_in(a, b, &mut KernelContext::new())
    }
    pub(in crate::lowering::proofs) fn equal_in(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        self.normalization.whnf_used_conversion = true;
        let Some(depth) = self.normalization.conversion_depth.checked_sub(1) else {
            let steps = self.checking_steps_used();
            if let Some(tracker) = &mut self.diagnostics.cache_stats {
                tracker.conversion_depth_exhausted(
                    self.policy.comparing_applications,
                    steps,
                    context,
                    [a, b],
                );
            }
            return Err(CONVERSION_DEPTH_LIMIT.into());
        };
        self.normalization.conversion_depth = depth;
        let result = self.measure_conversion(|kernel| kernel.equal_step(a, b, context));
        self.normalization.conversion_depth += 1;
        if self.normalization.symbolic_natural_comparison == SymbolicNaturalComparison::Ready
            && result
                .as_ref()
                .is_err_and(|error| error == WHNF_DEPTH_LIMIT)
        {
            // A guarded natural operation can enumerate a large literal
            // while discovering that its other operand is open. Retry just
            // this comparison before restarting the enclosing theorem.
            self.normalization.symbolic_natural_comparison = SymbolicNaturalComparison::Comparing;
            let probe = self.with_limited_checking(65_536, |kernel| {
                kernel.compare_symbolic_naturals(a, b, context)
            });
            self.normalization.symbolic_natural_comparison = SymbolicNaturalComparison::Ready;
            if matches!(probe, Ok(true)) {
                return Ok(true);
            }
        }
        if self.diagnostics.cache_stats.is_some()
            && result
                .as_ref()
                .is_err_and(|error| error == CONVERSION_DEPTH_LIMIT)
        {
            let steps = self.checking_steps_used();
            if let Some(tracker) = &mut self.diagnostics.cache_stats {
                tracker.conversion_depth_propagated(
                    self.normalization.conversion_depth,
                    steps,
                    context,
                    [a, b],
                );
            }
        }
        if result
            .as_ref()
            .is_err_and(|error| error == CHECKING_STEP_LIMIT)
        {
            self.trace_checking_fuel(LeanCheckingFuelCall::Compare, context, &[a, b]);
        }
        result
    }

    pub(super) fn measure_conversion(
        &mut self,
        compare: impl FnOnce(&mut Self) -> KResult<bool>,
    ) -> KResult<bool> {
        if self.diagnostics.cache_stats.is_none() {
            return compare(self);
        }
        // Give the nested comparison its own tally, then charge its
        // entire work to its parent once it returns.
        let previous = std::mem::take(&mut self.conversion.nested_conversion_steps);
        let initial = self.budget.remaining;
        let result = compare(self);
        self.conversion.nested_conversion_steps = previous + (initial - self.budget.remaining);
        result
    }

    pub(super) fn equal_step(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        let operands = if self.lean.lean_structures.is_some() {
            ConversionApplications::new(a, b)
        } else {
            None
        };
        if let Some(operands) = &operands
            && let Some(scope) = &context.judgment_scope
            && self
                .conversion
                .exact_conversions
                .contains_key(&operands.key(scope))
        {
            self.tick()?;
            self.record_cache_hit(CacheKind::Conversion, false);
            if let Some(tracker) = &mut self.diagnostics.cache_stats {
                tracker.stats.exact_conversion.hits += 1;
            }
            return Ok(true);
        }
        const SYNTAX_LIMIT: usize = 256;
        let mut syntax = SyntaxComparison::new(SYNTAX_LIMIT, None);
        if syntax.equal(a, b) {
            let steps = SYNTAX_LIMIT - syntax.remaining;
            self.budget.remaining = self
                .budget
                .remaining
                .checked_sub(steps)
                .ok_or(CHECKING_STEP_LIMIT)?;
            if let Some(tracker) = &mut self.diagnostics.cache_stats {
                tracker.record_head_work(HeadWorkKind::SyntaxSuccess, steps, a, Some(b));
            }
            return Ok(true);
        }
        if syntax.remaining == 0 && self.lean.lean_structures.is_some() {
            const LARGE_SYNTAX_LIMIT: usize = 4096;
            let mut deep = SyntaxComparison::new(LARGE_SYNTAX_LIMIT, Some(SyntaxMemo::default()));
            // The tighter composed retry for small proofs keeps its
            // established search after the initial budget is exhausted.
            let small_composed_retry = self.policy.retrying_composed_proof
                && self.budget.checking_budget == self.scaled_lean_budget(LEAN_CHECKING_BUDGET);
            if self.policy.shorten_lean_probes
                || (!small_composed_retry && Self::share_projection_syntax(a, b))
            {
                let collect = self.diagnostics.cache_stats.is_some();
                deep.shared_memo = Some(
                    self.conversion
                        .shared_syntax
                        .get_or_insert_with(|| Box::new(SharedSyntaxMemo::new(collect))),
                );
            }
            if deep.equal(a, b) {
                let steps = LARGE_SYNTAX_LIMIT - deep.remaining;
                self.budget.remaining = self
                    .budget
                    .remaining
                    .checked_sub(steps)
                    .ok_or(CHECKING_STEP_LIMIT)?;
                if let Some(tracker) = &mut self.diagnostics.cache_stats {
                    tracker.record_head_work(HeadWorkKind::SyntaxSuccess, steps, a, Some(b));
                }
                return Ok(true);
            }
        }
        let compared_shape = operands
            .as_ref()
            .and_then(|_| self.conversion.shaped_conversions.prepare(a, b));
        if compared_shape.as_ref().is_some_and(|shape| {
            self.conversion
                .shaped_conversions
                .proved(shape, context.judgment_scope.as_ref(), true)
        }) {
            self.tick()?;
            self.record_cache_hit(CacheKind::Conversion, true);
            return Ok(true);
        }
        let key = if self.lean.lean_structures.is_some() {
            ClosedConversion::new(a, b)
        } else {
            None
        };
        if key
            .as_ref()
            .is_some_and(|key| self.conversion.closed_conversions.contains(key))
        {
            self.tick()?;
            self.record_cache_hit(CacheKind::Conversion, false);
            return Ok(true);
        }
        let cache_judgment = self.conversion.checked_terms.is_some()
            && self.budget.remaining >= 128
            && ScopedConversion::supported_roots(a, b);
        let canonical = if cache_judgment {
            self.lookup_canonical_judgment(JudgmentKind::Conversion, a, b, context)
        } else {
            None
        };
        if matches!(canonical, Some(CanonicalLookup::Hit)) {
            self.tick()?;
            self.conversion
                .judgment_key_search
                .record_hit(JudgmentKind::Conversion);
            self.record_cache_hit(CacheKind::Conversion, false);
            return Ok(true);
        }
        let signature = (cache_judgment
            && canonical.is_none()
            && self
                .conversion
                .checked_terms
                .as_ref()
                .is_some_and(|cache| !cache.conversions.is_empty()))
        .then(|| judgment_signature(a, b));
        let candidates = signature.and_then(|signature| {
            self.conversion
                .checked_terms
                .as_ref()?
                .conversions
                .get(&signature)
        });
        // Compare a short list in place. For a crowded bucket, construct and
        // look up the query once. Retain full searches while the visit limit
        // is adaptive so repeated exhaustion still widens it.
        const MAX_DIRECT_CANDIDATES: usize = 4;
        let searched = signature.is_some()
            && (self
                .conversion
                .judgment_key_search
                .failed_at_limit
                .is_some()
                || candidates.is_some_and(|keys| keys.len() > MAX_DIRECT_CANDIDATES));
        let judgment_key = searched
            .then(|| {
                self.conversion
                    .judgment_key_search
                    .find(JudgmentKind::Conversion, a, b, context)
            })
            .flatten();
        let hit = if searched {
            judgment_key
                .as_ref()
                .is_some_and(|(key, _)| candidates.is_some_and(|keys| keys.contains(key)))
        } else if let Some(candidates) = candidates {
            self.conversion
                .judgment_key_search
                .matches_conversion(candidates, a, b, context)
        } else {
            if signature.is_some()
                && let Some(stats) = self
                    .conversion
                    .judgment_key_search
                    .activity_mut(JudgmentKind::Conversion)
            {
                stats.filtered += 1;
            }
            false
        };
        if hit {
            self.tick()?;
            self.conversion
                .judgment_key_search
                .record_hit(JudgmentKind::Conversion);
            self.record_cache_hit(CacheKind::Conversion, false);
            return Ok(true);
        }
        let scoped = self.lean.lean_structures.is_some()
            && self.conversion.checked_terms.is_none()
            && self.budget.remaining >= 128
            && ScopedConversion::supported_roots(a, b);
        let had_scoped_entries = !self.conversion.scoped_conversions.is_empty();
        let scoped_key = if scoped && had_scoped_entries {
            ScopedConversion::new(a, b, context)
        } else {
            None
        };
        if scoped_key
            .as_ref()
            .is_some_and(|key| self.conversion.scoped_conversions.contains(key))
        {
            self.tick()?;
            self.record_cache_hit(CacheKind::Conversion, false);
            return Ok(true);
        }
        let initial = self.budget.remaining;
        let nested = self.conversion.nested_conversion_steps;
        let equal = self.equal_convertible(a, b, context);
        let finished_at = self.checking_steps_used();
        if (operands.is_some() || key.is_some() || cache_judgment || scoped)
            && let Some(tracker) = &mut self.diagnostics.cache_stats
        {
            tracker.conversion_miss(
                CacheKind::Conversion,
                ConversionWork {
                    steps: initial - self.budget.remaining,
                    exclusive_steps: (initial - self.budget.remaining)
                        - (self.conversion.nested_conversion_steps - nested),
                    finished_at,
                    exact_entries: self.conversion.exact_conversions.len(),
                },
                matches!(equal, Ok(true)),
                context,
                [a, b],
                || {
                    compared_shape
                        .as_ref()
                        .and_then(|shape| shape.nodes())
                        .map(MissOperands::Shapes)
                        .or_else(|| operands.as_ref().map(|op| MissOperands::Pair(op.0)))
                },
            );
        }
        let equal = equal?;
        if equal
            && initial - self.budget.remaining >= 1024
            && let Some(shape) = compared_shape
        {
            self.conversion
                .shaped_conversions
                .remember(shape, a, b, &mut context.judgment_scope);
        }
        let cost = initial - self.budget.remaining;
        if equal
            && cost >= 256
            && let Some(operands) = operands
        {
            self.remember_exact_conversion(operands, context, cost);
        }
        if equal
            && initial - self.budget.remaining >= 128
            && self.conversion.closed_conversions.len() < 2048
            && let Some(key) = key
        {
            self.conversion.closed_conversions.insert(key);
        }
        if scoped
            && equal
            && initial - self.budget.remaining >= 128
            && self.conversion.scoped_conversions.len() < 2048
            && let Some(key) = if had_scoped_entries {
                scoped_key
            } else {
                ScopedConversion::new(a, b, context)
            }
        {
            self.conversion.scoped_conversions.insert(key);
        }
        if equal
            && cost >= 128
            && let Some(query) = canonical
        {
            self.remember_canonical_judgment(JudgmentKind::Conversion, a, b, context, query, cost);
            return Ok(equal);
        }
        if cache_judgment
            && equal
            && initial - self.budget.remaining >= 128
            && let Some(cache) = &mut self.conversion.checked_terms
            && cache.conversion_count < CONVERSION_JUDGMENT_ENTRIES
            && let Some((key, nodes)) = if searched {
                judgment_key
            } else {
                self.conversion
                    .judgment_key_search
                    .find(JudgmentKind::Conversion, a, b, context)
            }
            && nodes <= cache.remaining_conversion_nodes
        {
            #[expect(
                clippy::mutable_key_type,
                reason = "Judgment keys retain stable ordering when level hashes are memoized"
            )]
            let bucket = cache
                .conversions
                .entry(signature.unwrap_or_else(|| judgment_signature(a, b)))
                .or_default();
            if bucket.insert(key) {
                cache.remaining_conversion_nodes -= nodes;
                cache.conversion_count += 1;
            }
        }
        Ok(equal)
    }

    pub(super) fn lookup_canonical_judgment(
        &mut self,
        kind: JudgmentKind,
        left: &Expr,
        right: &Expr,
        context: &KernelContext,
    ) -> Option<CanonicalLookup> {
        let memo = self.conversion.canonical_judgments.as_ref()?;
        let signature = judgment_signature(left, right);
        let searched = memo.observed(kind, signature);
        if !searched {
            if let Some(stats) = self.conversion.judgment_key_search.activity_mut(kind) {
                stats.filtered += 1;
            }
            return Some(CanonicalLookup::Unobserved(signature));
        }
        let key = self.encode_canonical_judgment(kind, left, right, context);
        if let Some(other_scope) = key.as_ref().and_then(|key| {
            self.conversion
                .canonical_judgments
                .as_ref()?
                .reuse(kind, key, context)
        }) {
            if other_scope
                && let Some(stats) = self.conversion.judgment_key_search.activity_mut(kind)
            {
                stats.composed_hits_across_scopes += 1;
            }
            Some(CanonicalLookup::Hit)
        } else {
            Some(CanonicalLookup::Miss { signature, key })
        }
    }

    pub(super) fn remember_canonical_judgment(
        &mut self,
        kind: JudgmentKind,
        left: &Expr,
        right: &Expr,
        context: &KernelContext,
        query: CanonicalLookup,
        steps: usize,
    ) {
        if !self
            .conversion
            .canonical_judgments
            .as_ref()
            .is_some_and(|memo| memo.can_remember(kind))
        {
            if let Some(stats) = self.conversion.judgment_key_search.activity_mut(kind) {
                stats.composed_admission_limited += 1;
            }
            if matches!(kind, JudgmentKind::Checking)
                && let Some(tracker) = &mut self.diagnostics.cache_stats
            {
                let signature = match &query {
                    CanonicalLookup::Unobserved(signature)
                    | CanonicalLookup::Miss { signature, .. } => *signature,
                    CanonicalLookup::Hit => return,
                };
                tracker.sample_checking_admission(
                    cache_diagnostics::CheckingAdmission::Blocked,
                    signature,
                    left,
                    right,
                    context,
                    steps,
                );
            }
            return;
        }
        let (signature, key) = match query {
            CanonicalLookup::Hit => return,
            CanonicalLookup::Unobserved(signature) => (
                signature,
                self.encode_canonical_judgment(kind, left, right, context),
            ),
            CanonicalLookup::Miss { signature, key } => (signature, key),
        };
        if let Some(key) = key
            && let Some(memo) = &mut self.conversion.canonical_judgments
            && memo.remember(
                kind,
                signature,
                key,
                self.diagnostics.cache_stats.is_some().then_some(context),
            )
            && let Some(tracker) = &mut self.diagnostics.cache_stats
        {
            tracker.sample_checking_admission(
                cache_diagnostics::CheckingAdmission::Recent,
                signature,
                left,
                right,
                context,
                steps,
            );
        }
    }

    pub(super) fn encode_canonical_judgment(
        &mut self,
        kind: JudgmentKind,
        left: &Expr,
        right: &Expr,
        context: &KernelContext,
    ) -> Option<canonical_shape::Judgment> {
        let memo = self.conversion.canonical_judgments.as_mut()?;
        let allowance = self.conversion.judgment_key_search.visit_limit;
        let mut scan = canonical_shape::Scan::new(allowance);
        let key = memo.encode(left, right, context, &mut scan);
        if let Some(stats) = self.conversion.judgment_key_search.activity_mut(kind) {
            stats.attempts += 1;
            stats.visits = stats.visits.saturating_add(allowance - scan.remaining);
            stats.operand_visits = stats.operand_visits.saturating_add(scan.operand_visits);
            stats.composed_dependency_hits += scan.dependency_hits;
            stats.composed_application_hits += scan.hits;
            stats.composed_binder_hits += scan.binder_hits;
            use canonical_shape::Rejection;
            let exhausted = scan.rejection == Some(Rejection::Visits);
            stats.encoded += usize::from(key.is_some());
            stats.exhausted += usize::from(exhausted);
            stats.local_type_exhaustions += usize::from(exhausted && scan.reached_local_types);
            let rejected = &mut stats.composed_rejections;
            match scan.rejection {
                Some(Rejection::Depth) => rejected.depth += 1,
                Some(Rejection::Fixpoint) => rejected.fixpoints += 1,
                Some(Rejection::Elimination) => rejected.eliminations += 1,
                Some(Rejection::OtherSyntax) => rejected.other_syntax += 1,
                Some(Rejection::Imports) => rejected.imports += 1,
                Some(
                    reason @ (Rejection::ShapeNodes
                    | Rejection::ShapeSlots
                    | Rejection::FixpointShapes
                    | Rejection::QuotientTypes
                    | Rejection::LocalDependencyGraphs
                    | Rejection::LocalDependencySlots),
                ) => {
                    rejected.capacity += 1;
                    match reason {
                        Rejection::ShapeNodes => rejected.shape_nodes += 1,
                        Rejection::ShapeSlots => rejected.shape_slots += 1,
                        Rejection::FixpointShapes => rejected.fixpoint_shapes += 1,
                        Rejection::QuotientTypes => rejected.quotient_types += 1,
                        Rejection::LocalDependencyGraphs => rejected.local_dependency_graphs += 1,
                        Rejection::LocalDependencySlots => rejected.local_dependency_slots += 1,
                        _ => unreachable!(),
                    }
                }
                Some(Rejection::MissingLocal) => rejected.missing_local += 1,
                Some(Rejection::Visits) | None => {}
            }
        }
        key
    }

    pub(super) fn remember_exact_conversion(
        &mut self,
        operands: ConversionApplications<'_>,
        context: &mut KernelContext,
        cost: usize,
    ) {
        let at_capacity = self.conversion.exact_conversions.len() >= EXACT_CONVERSION_CAPACITY;
        let costly_capacity_reached =
            self.conversion.costly_exact_conversions.len() == COSTLY_EXACT_CONVERSION_CAPACITY;
        let admitted = !at_capacity
            || (cost >= MIN_COSTLY_EXACT_CONVERSION_STEPS
                && (!costly_capacity_reached
                    || self
                        .conversion
                        .costly_exact_conversions
                        .peek()
                        .is_some_and(|&Reverse((saved_cost, _, _))| cost > saved_cost)));
        if let Some(tracker) = &mut self.diagnostics.cache_stats {
            tracker
                .stats
                .exact_conversion
                .record_admission(cost, admitted);
        }
        if !admitted {
            return;
        }

        let scope = context.judgment_scope.get_or_insert_with(|| Arc::new(0));
        let key = operands.key(scope);
        if at_capacity && !self.conversion.exact_conversions.contains_key(&key) {
            if costly_capacity_reached {
                let Reverse((_, _, evicted)) = self
                    .conversion
                    .costly_exact_conversions
                    .pop()
                    .expect("full costly conversion cache");
                self.conversion.exact_conversions.remove(&evicted);
                if let Some(tracker) = &mut self.diagnostics.cache_stats {
                    tracker.stats.exact_conversion.priority_evictions += 1;
                }
            }
            self.conversion.costly_exact_conversions.push(Reverse((
                cost,
                self.conversion.next_costly_conversion,
                key,
            )));
            self.conversion.next_costly_conversion += 1;
        }
        self.conversion.exact_conversions.insert(
            key,
            ExactConversion {
                _context: scope.clone(),
                _operands: operands.0.map(Arc::downgrade),
            },
        );
    }

    pub(super) fn same_data_projection(left: &Expr, right: &Expr) -> bool {
        matches!(
            (application_head(left), application_head(right)),
            (Expr::LeanProject(_, li, lp), Expr::LeanProject(_, ri, rp))
                if li == ri && Arc::ptr_eq(lp, rp) && !lp.proof_only
        )
    }

    // A common transparent prefix whose last argument is a projected value
    // can be cheaper to compare than to unfold, even with depth available.
    pub(super) fn shared_projection_argument(left: &Expr, right: &Expr) -> bool {
        let (Expr::Apply(lf, la), Expr::Apply(rf, ra)) = (left, right) else {
            return false;
        };
        let projected = Self::same_data_projection(la, ra)
            || matches!((la.as_ref(), ra.as_ref()), (Expr::Apply(lh, l), Expr::Apply(rh, r))
                if matches!(lh.as_ref(), Expr::Global(_, _, _, None))
                    && matches!(rh.as_ref(), Expr::Global(_, _, _, None))
                    && same_lean_reference(lh, rh)
                    && Self::same_data_projection(l, r));
        projected
            && matches!(application_head(lf), Expr::Global(_, _, _, Some(_)))
            && SyntaxComparison::new(64, None).equal(lf, rf)
    }

    // Congruence can compare application children and projection receivers
    // without spending a recursive frame for each edge.
    pub(super) fn compare_deep_congruence(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> bool {
        if self.lean.lean_structures.is_none()
            || self.policy.comparing_applications
            || (self.normalization.conversion_depth > 16
                && (self.policy.shorten_lean_probes
                    || !Self::shared_projection_argument(left, right)))
        {
            return false;
        }
        let allowance = (self.budget.remaining / 4).min(2_000_000);
        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.policy.comparing_applications = true;
        let result = self.run_deep_congruence(left, right, context);
        self.policy.comparing_applications = false;
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.deep_applications,
            allowance - self.budget.remaining,
            matches!(result, Ok(true)),
        );
        self.release_checking_steps(reserved);
        matches!(result, Ok(true))
    }

    pub(super) fn run_deep_congruence(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        const CAPACITY: usize = 4096;
        const SYNTAX_LIMIT: usize = 256;
        enum Frame {
            Compare(Arc<Expr>, Arc<Expr>, bool),
            Proved(Arc<Expr>, Arc<Expr>),
        }

        let mut pending = vec![Frame::Compare(
            Arc::new(left.clone()),
            Arc::new(right.clone()),
            true,
        )];
        // All queued comparisons use this context. A weak reference keeps
        // each address unique without keeping the underlying term alive.
        let mut proved = HashMap::new();
        while let Some(frame) = pending.pop() {
            let (left, right, normalized) = match frame {
                Frame::Compare(left, right, normalized) => (left, right, normalized),
                Frame::Proved(left, right) => {
                    if proved.len() < CAPACITY {
                        proved.insert(
                            (Arc::as_ptr(&left), Arc::as_ptr(&right)),
                            (Arc::downgrade(&left), Arc::downgrade(&right)),
                        );
                    }
                    continue;
                }
            };
            let key = (Arc::as_ptr(&left), Arc::as_ptr(&right));
            if proved.contains_key(&key) {
                self.tick()?;
                continue;
            }
            let mut syntax = SyntaxComparison::new(SYNTAX_LIMIT, None);
            if syntax.equal(&left, &right) {
                let steps = SYNTAX_LIMIT - syntax.remaining;
                self.budget.remaining = self
                    .budget
                    .remaining
                    .checked_sub(steps)
                    .ok_or(CHECKING_STEP_LIMIT)?;
                if steps >= 8 && proved.len() < CAPACITY {
                    proved.insert(key, (Arc::downgrade(&left), Arc::downgrade(&right)));
                }
                continue;
            }

            // Congruence can succeed even when normalization would unfold
            // these heads. A failed attempt falls back to ordinary conversion.
            let keep_heads = match (left.as_ref(), right.as_ref()) {
                (Expr::Apply(..), Expr::Apply(..)) if !normalized => {
                    (!self.policy.shorten_lean_probes && Self::same_data_projection(&left, &right))
                        || SyntaxComparison::new(64, None)
                            .equal(application_head(&left), application_head(&right))
                }
                (Expr::LeanProject(_, i, lhs), Expr::LeanProject(_, j, rhs)) => {
                    i == j && lhs.family == rhs.family
                }
                _ => false,
            };
            let reduced;
            let (a, b) = if normalized || keep_heads {
                (left.as_ref(), right.as_ref())
            } else {
                reduced = (
                    self.whnf_in(&left, context)?,
                    self.whnf_in(&right, context)?,
                );
                (&reduced.0, &reduced.1)
            };
            match (a, b) {
                (Expr::Apply(f, a), Expr::Apply(g, b)) => {
                    if pending.len() + 3 > CAPACITY {
                        return Ok(false);
                    }
                    self.tick()?;
                    let function = Frame::Compare(f.clone(), g.clone(), true);
                    let argument = Frame::Compare(a.clone(), b.clone(), false);
                    pending.push(Frame::Proved(left, right));
                    pending.push(argument);
                    pending.push(function);
                }
                (Expr::LeanProject(a, i, lhs), Expr::LeanProject(b, j, rhs))
                    if i == j && lhs.family == rhs.family =>
                {
                    if pending.len() + 2 > CAPACITY {
                        return Ok(false);
                    }
                    self.tick()?;
                    let receiver = Frame::Compare(
                        Arc::new(a.as_ref().clone()),
                        Arc::new(b.as_ref().clone()),
                        false,
                    );
                    pending.push(Frame::Proved(left, right));
                    pending.push(receiver);
                }
                _ => {
                    if !self.equal_in(a, b, context)? {
                        return Ok(false);
                    }
                    if proved.len() < CAPACITY {
                        proved.insert(key, (Arc::downgrade(&left), Arc::downgrade(&right)));
                    }
                }
            }
        }
        Ok(true)
    }

    // Expose matching lambda heads before weak-head normalization could
    // force either body. Either lambda may discard its first argument.
    pub(super) fn compare_beta_heads(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> bool {
        let (Expr::Apply(lf, la), Expr::Apply(rf, ra)) = (left, right) else {
            return false;
        };
        let (lf, la, rf, ra, tails) = match (lf.as_ref(), rf.as_ref()) {
            (Expr::Apply(lf, first_left), Expr::Apply(rf, first_right))
                if matches!(
                    (lf.as_ref(), rf.as_ref()),
                    (Expr::Lambda(..), Expr::Lambda(..))
                ) && SyntaxComparison::new(64, None).equal(la, ra) =>
            {
                (lf, first_left, rf, first_right, Some((la, ra)))
            }
            _ => (lf, la, rf, ra, None),
        };
        let (Expr::Lambda(lv, lt, lb), Expr::Lambda(rv, rt, rb)) = (lf.as_ref(), rf.as_ref())
        else {
            return false;
        };
        if self.lean.lean_structures.is_none()
            || !SyntaxComparison::new(64, None).equal(lt, rt)
            || (tails.is_none() && !SyntaxComparison::new(64, None).equal(la, ra))
        {
            return false;
        }
        let allowance = (self.budget.remaining / 4).min(262_144);
        if allowance < 64 {
            return false;
        }
        let probe_start = self.conversion_probe_start();
        let initial = self.budget.remaining;
        let equal = matches!(
            self.with_limited_checking(allowance, |kernel| {
                kernel.tick()?;
                let left = kernel.substitute_for_reduction(lb, *lv, la);
                let right = kernel.substitute_for_reduction(rb, *rv, ra);
                let (left, right) = if let Some((last_left, last_right)) = tails {
                    match (&left, &right) {
                        (Expr::Lambda(lv, _, lb), Expr::Lambda(rv, _, rb)) => {
                            kernel.tick()?;
                            (
                                kernel.substitute_for_reduction(lb, *lv, last_left),
                                kernel.substitute_for_reduction(rb, *rv, last_right),
                            )
                        }
                        _ => (
                            Expr::Apply(Arc::new(left), last_left.clone()),
                            Expr::Apply(Arc::new(right), last_right.clone()),
                        ),
                    }
                } else {
                    (left, right)
                };
                kernel.equal_in(&left, &right, context)
            }),
            Ok(true)
        );
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.paired_beta,
            initial - self.budget.remaining,
            equal,
        );
        equal
    }

    pub(super) fn equal_convertible(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        let paired_projection = self.policy.comparing_lean_aliases
            && matches!((application_head(a), application_head(b)),
                (Expr::LeanProject(_, i, left), Expr::LeanProject(_, j, right))
                if i == j && left.family == right.family);
        if paired_projection && self.compare_paired_recursive_heads(a, b, context) {
            return Ok(true);
        }
        let try_early_congruence = !self.policy.shorten_lean_probes;
        if self.compare_projected_recursors(a, b, context)
            || (try_early_congruence
                && self.normalization.conversion_depth <= 16
                && Self::same_data_projection(a, b)
                && self.compare_deep_congruence(a, b, context))
            || self.compare_lean_projections(a, b, context)
        {
            return Ok(true);
        }
        if self.compare_known_proofs(a, b, context) {
            return Ok(true);
        }
        if let Some(same) = self.equal_neutral_applications(a, b, context)? {
            return if same {
                Ok(true)
            } else {
                self.equal_by_type(a, b, context)
            };
        }
        if (try_early_congruence
            && ((self.policy.paired_beta_enabled && self.compare_beta_heads(a, b, context))
                || (Self::shared_projection_argument(a, b)
                    && self.compare_deep_congruence(a, b, context))))
            || self.equal_global_arguments(a, b, context)
            || self.compare_lean_aliases(a, b, context)
        {
            return Ok(true);
        }
        // A recursive child exposed by the alias probe shares its allowance.
        // Ordinary alias reentrancy stays disabled.
        if self.policy.comparing_lean_aliases {
            for (from, target) in [(a, b), (b, a)] {
                if matches!(application_head(from), Expr::Fix(..))
                    && matches!(application_head(target), Expr::Global(..))
                    && matches!(
                        self.compare_exposed_recursor_head(from.clone(), target, context),
                        Ok(true)
                    )
                {
                    return Ok(true);
                }
            }
        }
        if !paired_projection && self.compare_paired_recursive_heads(a, b, context) {
            return Ok(true);
        }
        let a = self.whnf_in(a, context)?;
        let b = self.whnf_in(b, context)?;
        if let Some(unfolded) = Self::unfold_partial_natural_program(&a) {
            return self.equal_in(&unfolded, &b, context);
        }
        if let Some(unfolded) = Self::unfold_partial_natural_program(&b) {
            return self.equal_in(&a, &unfolded, context);
        }
        let structurally_equal = match (&a, &b) {
            (Expr::Fix(x, a, c), Expr::Fix(y, b, d)) => {
                if !self.equal_in(a, b, context)? {
                    false
                } else {
                    self.equal_under_binder(*x, a, c, *y, d, context)?
                }
            }
            (Expr::Eliminate(a), Expr::Eliminate(b)) => {
                if !a.same_shape(b) {
                    false
                } else {
                    let mut same = true;
                    for (x, y) in a.terms().into_iter().zip(b.terms()) {
                        if !self.equal_in(x, y, context)? {
                            same = false;
                            break;
                        }
                    }
                    same
                }
            }
            (Expr::Product(a), Expr::Product(b)) | (Expr::Tuple(a), Expr::Tuple(b)) => {
                if a.len() != b.len() {
                    false
                } else {
                    let mut same = true;
                    for (x, y) in a.iter().zip(b) {
                        same &= self.equal_in(x, y, context)?;
                    }
                    same
                }
            }
            (Expr::Project(a, i), Expr::Project(b, j)) => i == j && self.equal_in(a, b, context)?,
            (Expr::LeanProject(left, i, lhs), Expr::LeanProject(right, j, rhs)) => {
                i == j
                    && lhs.family == rhs.family
                    && (self.compare_deep_congruence(&a, &b, context)
                        || self.equal_in(left, right, context)?)
            }

            (Expr::LeanNat(left, _), Expr::LeanNat(right, _))
            | (Expr::LeanString(left, _), Expr::LeanString(right, _)) => left == right,
            (Expr::LeanNatOperation(a), Expr::LeanNatOperation(b)) => Arc::ptr_eq(a, b),
            (Expr::LeanUniverseInstance(a), Expr::LeanUniverseInstance(b)) => {
                Arc::ptr_eq(a, b) || (Arc::ptr_eq(&a.template, &b.template) && a.levels == b.levels)
            }
            (Expr::LeanQuotElim(a, ctor_a, ls_a, _), Expr::LeanQuotElim(b, ctor_b, ls_b, _)) => {
                a == b && ctor_a == ctor_b && ls_a == ls_b
            }
            (Expr::LeanNestedRec(group, member, level), Expr::LeanNestedRec(other, m, l)) => {
                Arc::ptr_eq(group, other) && member == m && level == l
            }
            (Expr::LeanNat(digits, info), other) if is_natural_constructor(other, info) => {
                match self.compare_natural_constructor_spine(digits, info, other, context)? {
                    Some(equal) => equal,
                    None => self.equal_in(&natural_constructor(digits, info), other, context)?,
                }
            }
            (other, Expr::LeanNat(digits, info)) if is_natural_constructor(other, info) => {
                match self.compare_natural_constructor_spine(digits, info, other, context)? {
                    Some(equal) => equal,
                    None => self.equal_in(other, &natural_constructor(digits, info), context)?,
                }
            }
            (Expr::Sort(a), Expr::Sort(b)) => a == b,
            (Expr::Var(a), Expr::Var(b)) => a == b,
            (Expr::Pi(x, a, c), Expr::Pi(y, b, d))
            | (Expr::Lambda(x, a, c), Expr::Lambda(y, b, d)) => {
                if !self.equal_in(a, b, context)? {
                    false
                } else {
                    self.equal_under_binder(*x, a, c, *y, d, context)?
                }
            }
            (Expr::Lambda(v, domain, body), other) => {
                self.equal_function_body(*v, domain, body, other, context, true)?
            }
            (other, Expr::Lambda(v, domain, body)) => {
                self.equal_function_body(*v, domain, body, other, context, false)?
            }
            (Expr::Apply(f, la), Expr::Apply(g, ra)) => {
                self.compare_deep_congruence(&a, &b, context)
                    || (self.equal_in(f, g, context)? && self.equal_in(la, ra, context)?)
            }
            (Expr::Global(a, al, _, None), Expr::Global(b, bl, _, None)) => a == b && al == bl,
            _ => false,
        };
        if structurally_equal
            || self.equal_structure_eta(&a, &b, context)?
            || self.equal_structure_eta(&b, &a, context)?
        {
            return Ok(true);
        }
        self.equal_by_type(&a, &b, context)
    }
    // A variable or an opaque constant cannot reduce at the head.
    // Compare all arguments without normalizing each partially applied prefix.
    pub(super) fn equal_neutral_applications(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Option<bool>> {
        if !matches!((a, b), (Expr::Apply(..), Expr::Apply(..))) {
            return Ok(None);
        }
        let operands = if self.lean.lean_structures.is_some() {
            ConversionApplications::new(a, b)
        } else {
            None
        };
        let same_head = match (application_head(a), application_head(b)) {
            (Expr::Global(a, al, _, None), Expr::Global(b, bl, _, None)) => a == b && al == bl,
            (Expr::Var(a), Expr::Var(b)) => a == b && !context.local_definitions.contains_key(a),
            _ => false,
        };
        if !same_head {
            return Ok(None);
        }
        let (_, a_args) = spine(a);
        let (_, b_args) = spine(b);
        if a_args.len() != b_args.len() {
            return Ok(None);
        }
        self.tick()?;
        self.equal_argument_spines(a_args, b_args, operands.as_ref(), context)
            .map(Some)
    }

    pub(super) fn equal_argument_spines(
        &mut self,
        left: Vec<&Expr>,
        right: Vec<&Expr>,
        operands: Option<&ConversionApplications<'_>>,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        // A failed application comparison can still establish some argument
        // equalities. Reuse only those successful equalities in the same scope.
        let operands = operands.filter(|_| left.len() > 1);
        let known = operands
            .zip(context.judgment_scope.as_ref())
            .and_then(|(operands, scope)| {
                self.conversion
                    .checked_argument_prefixes
                    .get(&operands.key(scope))
            })
            .map_or(0, |entry| entry.arguments);
        let initial = self.budget.remaining;
        let mut passed = known;
        let mut prefix_cost = 0;
        let result = (|| {
            if known != 0 {
                self.tick()?;
                self.normalization.whnf_used_conversion = true;
                if let Some(tracker) = &mut self.diagnostics.cache_stats {
                    tracker.stats.argument_prefix_hits += 1;
                    tracker.stats.arguments_reused += known;
                }
            }
            for (left, right) in left.into_iter().zip(right).skip(known) {
                if !self.equal_in(left, right, context)? {
                    return Ok(false);
                }
                passed += 1;
                prefix_cost = initial - self.budget.remaining;
            }
            Ok(true)
        })();
        if !matches!(result, Ok(true))
            && passed > known
            && (prefix_cost >= 128 || known != 0)
            && let Some(operands) = operands
        {
            let scope = context.judgment_scope.get_or_insert_with(|| Arc::new(0));
            let key = operands.key(scope);
            if let Some(entry) = self.conversion.checked_argument_prefixes.get_mut(&key) {
                entry.arguments = entry.arguments.max(passed);
            } else if self.conversion.checked_argument_prefixes.len() < 4096 {
                self.conversion.checked_argument_prefixes.insert(
                    key,
                    CheckedArgumentPrefix {
                        _identity: ExactConversion {
                            _context: scope.clone(),
                            _operands: operands.0.map(Arc::downgrade),
                        },
                        arguments: passed,
                    },
                );
            }
        }
        result
    }

    // Global identity and convertible arguments suffice by congruence.
    // Try this before unfolding a shared definition whose body can be large.
    pub(super) fn equal_global_arguments(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> bool {
        if !matches!((left, right), (Expr::Apply(..), Expr::Apply(..))) {
            return false;
        }
        let lean = self.lean.lean_structures.is_some();
        let operands = if lean {
            ConversionApplications::new(left, right)
        } else {
            None
        };
        if !matches!((application_head(left), application_head(right)),
            (Expr::Global(left, ls, _, Some(_)), Expr::Global(right, rs, _, Some(_)))
            if left == right && ls == rs)
        {
            return false;
        }
        let (_, left_args) = spine(left);
        let (_, right_args) = spine(right);
        if left_args.len() != right_args.len() {
            return false;
        }

        // A definition may discard arguments, so failure here is
        // inconclusive. Reserve most fuel for ordinary conversion.
        let nested = self.policy.comparing_lean_global_arguments;
        let allowance = if nested {
            // All nested Lean comparisons draw from the same allowance.
            self.budget.remaining
        } else {
            // Deeply shared proofs can revisit the same speculative
            // comparison through many branches. Let ordinary reduction
            // take over sooner in those proofs.
            let cap = match (lean, self.policy.shorten_lean_probes) {
                (true, true) => 8192,
                (true, false) => 65_536,
                (false, _) => 4096,
            };
            (self.budget.remaining / 4).min(cap)
        };
        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.policy.comparing_lean_global_arguments = lean;
        let equal = matches!(
            self.equal_argument_spines(left_args, right_args, operands.as_ref(), context),
            Ok(true)
        );
        self.policy.comparing_lean_global_arguments = nested;
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.global_congruence,
            allowance - self.budget.remaining,
            equal,
        );
        self.release_checking_steps(reserved);
        equal
    }

    pub(super) fn equal_structure_eta(
        &mut self,
        constructed: &Expr,
        other: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        let Some(structures) = &self.lean.lean_structures else {
            return Ok(false);
        };
        if self.policy.probing_structure_types {
            return Ok(false);
        }
        let (head, args) = spine(constructed);
        let Expr::Global(constructor, levels, _, None) = head else {
            return Ok(false);
        };
        let Some(info) = structures.get(constructor).cloned() else {
            return Ok(false);
        };
        if args.len() != info.parameters + info.fields
            || matches!(application_head(other), Expr::Global(name, _, _, None) if name == constructor)
        {
            return Ok(false);
        }

        // The checked constructor returns its family at exactly these
        // parameters. Infer the other side without re-entering eta inference.
        self.policy.probing_structure_types = true;
        let other_type = self
            .infer(other, context)
            .and_then(|ty| self.whnf_in(&ty, context));
        self.policy.probing_structure_types = false;
        let other_type = match other_type {
            Ok(ty) => ty,
            Err(error)
                if error == WHNF_DEPTH_LIMIT
                    || error == CONVERSION_DEPTH_LIMIT
                    || error == CHECKING_STEP_LIMIT =>
            {
                return Err(error);
            }
            Err(_) => return Ok(false),
        };
        let (family, parameters) = spine(&other_type);
        if !matches!(family, Expr::Global(name, other_levels, _, None) if *name == info.family && levels == other_levels)
            || parameters.len() != info.parameters
        {
            return Ok(false);
        }
        for (left, right) in args.iter().zip(parameters) {
            if !self.equal_in(left, right, context)? {
                return Ok(false);
            }
        }
        for (index, field) in args[info.parameters..].iter().enumerate() {
            let projection = Expr::LeanProject(Box::new(other.clone()), index, info.clone());
            if !self.equal_in(field, &projection, context)? {
                return Ok(false);
            }
        }
        Ok(true)
    }

    pub(super) fn is_checked_lean_theorem_application(&self, term: &Expr) -> bool {
        let Some(theorems) = &self.lean.checked_lean_theorems else {
            return false;
        };
        matches!(application_head(term), Expr::Global(name, _, _, None) if theorems.contains(name))
    }

    pub(super) fn compare_known_proofs(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> bool {
        let allow_single = self.policy.single_argument_known_proofs;
        let has_enough_arguments = |term: &Expr| {
            matches!(term, Expr::Apply(function, _)
                if allow_single || matches!(function.as_ref(), Expr::Apply(..)))
        };
        let allowance = (self.budget.remaining / 8).min(8192);
        if self.policy.comparing_known_proofs
            || allowance < 64
            || !has_enough_arguments(left)
            || !has_enough_arguments(right)
            || !self.is_checked_lean_theorem_application(left)
            || !self.is_checked_lean_theorem_application(right)
        {
            return false;
        }
        // Compare the result types before comparing potentially expensive
        // arguments. Inference still checks each application.
        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.policy.comparing_known_proofs = true;
        let equal = matches!(self.equal_by_type(left, right, context), Ok(true));
        self.policy.comparing_known_proofs = false;
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.known_proofs,
            allowance - self.budget.remaining,
            equal,
        );
        self.release_checking_steps(reserved);
        equal
    }

    pub(super) fn equal_by_type(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        self.measure_conversion(|kernel| kernel.equal_by_type_step(a, b, context))
    }

    pub(super) fn checked_data_constructor_application(&self, mut term: &Expr) -> bool {
        let Some(structures) = &self.lean.lean_structures else {
            return false;
        };
        let mut arguments = 0;
        while let Expr::Apply(head, _) = term {
            arguments += 1;
            term = head;
        }
        let Expr::Global(constructor, _, _, None) = term else {
            return false;
        };
        // Lean replay registers structure constructors with fields only
        // when their result family has a universally positive sort. Any
        // unapplied arguments keep that sort positive by the Pi rule.
        structures.get(constructor).is_some_and(|info| {
            info.fields != 0 && !info.proof_only && arguments <= info.parameters + info.fields
        })
    }

    pub(super) fn equal_by_type_step(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        if self.conversion.type_comparison_probes == 0 {
            return Ok(false);
        }
        // Sorts and type formers cannot inhabit these types.
        let could_inhabit = |term: &Expr| {
            !matches!(
                term,
                Expr::Sort(_) | Expr::Pi(..) | Expr::Product(_) | Expr::Tuple(_)
            )
        };
        if !could_inhabit(a) || !could_inhabit(b) {
            return Ok(false);
        }
        let lean = self.lean.lean_structures.is_some();
        let compared_shape = if lean {
            self.conversion.shaped_conversions.prepare(a, b)
        } else {
            None
        };
        if compared_shape.as_ref().is_some_and(|shape| {
            self.conversion
                .shaped_conversions
                .proved(shape, context.judgment_scope.as_ref(), false)
        }) {
            self.tick()?;
            self.record_cache_hit(CacheKind::ConversionByType, true);
            return Ok(true);
        }
        if matches!(a, Expr::Apply(..)) && self.checked_data_constructor_application(a) {
            return Ok(false);
        }
        let probe_start = self.conversion_probe_start();
        let initial = self.budget.remaining;
        let nested = self.conversion.nested_conversion_steps;
        // Conversion can examine neutral subterms and eta applications.
        // Their inferred types may require further proof comparisons while
        // checking dependent arguments. Bound that nesting independently.
        // Lean's inference and conversion restore each temporary binding.
        // Keep their checked judgments available to the calling comparison.
        let mut scoped;
        let context = if lean {
            context
        } else {
            scoped = context.clone();
            &mut scoped
        };
        self.conversion.type_comparison_probes -= 1;
        let types = (|| {
            let left = self.infer(a, context)?;
            if self
                .lean
                .lean_fieldless_type_heads
                .as_ref()
                .is_some_and(|heads| is_lean_fieldless_type(&left, heads))
            {
                // The checked structure has just one constructor and no
                // fields or indices. Compare the two inferred types below.
                let right = self.infer(b, context)?;
                return Ok(Some((left, right)));
            }
            // A well-typed application of a checked theorem still has a
            // propositional type. Inference checks the arguments above.
            if !self.is_checked_lean_theorem_application(a) && !self.sort(&left, context)?.is_prop()
            {
                // A local's type may expose a checked singleton only after
                // reducing its projections or applying a type-level lambda.
                if !matches!(a, Expr::Var(_)) && !matches!(b, Expr::Var(_)) {
                    return Ok(None);
                }
                let Some(heads) = self
                    .lean
                    .lean_fieldless_type_heads
                    .as_ref()
                    .filter(|heads| !heads.is_empty())
                    .map(Arc::clone)
                else {
                    return Ok(None);
                };
                if !matches!(
                    left,
                    Expr::Apply(..)
                        | Expr::LeanProject(..)
                        | Expr::Global(_, _, _, Some(_))
                        | Expr::LeanUniverseInstance(_)
                ) {
                    return Ok(None);
                }
                let allowance = (self.budget.remaining / 8).min(2_048);
                let reduced =
                    self.with_limited_checking(allowance, |kernel| kernel.whnf_in(&left, context));
                return match reduced {
                    Ok(reduced) if is_lean_fieldless_type(&reduced, &heads) => {
                        Ok(Some((reduced, self.infer(b, context)?)))
                    }
                    _ => Ok(None),
                };
            }
            let right = self.infer(b, context)?;
            if !self.is_checked_lean_theorem_application(b)
                && !self.sort(&right, context)?.is_prop()
            {
                return Ok(None);
            }
            Ok::<_, String>(Some((left, right)))
        })();
        self.conversion.type_comparison_probes += 1;
        let equal = match types {
            Ok(Some((left, right))) => self.equal_in(&left, &right, context),
            Ok(None) => Ok(false),
            // A batched charge can exceed the remaining steps without
            // zeroing the budget. Preserve that resource error as well.
            Err(error)
                if self.budget.remaining == 0
                    || error == CHECKING_STEP_LIMIT
                    || error == WHNF_DEPTH_LIMIT
                    || error == CONVERSION_DEPTH_LIMIT =>
            {
                Err(error)
            }
            Err(_) => Ok(false),
        };
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.by_type,
            initial - self.budget.remaining,
            matches!(equal, Ok(true)),
        );
        let finished_at = self.checking_steps_used();
        if let Some(shape) = &compared_shape
            && let Some(tracker) = &mut self.diagnostics.cache_stats
        {
            tracker.conversion_miss(
                CacheKind::ConversionByType,
                ConversionWork {
                    steps: initial - self.budget.remaining,
                    exclusive_steps: (initial - self.budget.remaining)
                        - (self.conversion.nested_conversion_steps - nested),
                    finished_at,
                    exact_entries: self.conversion.exact_conversions.len(),
                },
                matches!(equal, Ok(true)),
                context,
                [a, b],
                || shape.nodes().map(MissOperands::Shapes),
            );
        }
        if matches!(equal, Ok(true))
            && initial - self.budget.remaining >= 1024
            && let Some(shape) = compared_shape
        {
            self.conversion
                .shaped_conversions
                .remember(shape, a, b, &mut context.judgment_scope);
        }
        equal
    }
    pub(super) fn fresh_binder<'a>(
        &self,
        terms: impl IntoIterator<Item = &'a Expr>,
        context: &'a KernelContext,
    ) -> KResult<u64> {
        let footprints = self
            .normalization
            .absent_in_beta_bodies
            .as_ref()
            .map(|cache| &cache.capture_footprints);
        fresh_with_footprints(terms, context, footprints)
    }

    pub(super) fn equal_under_binder(
        &mut self,
        left_binder: u64,
        domain: &Expr,
        left_body: &Expr,
        right_binder: u64,
        right_body: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        if self.lean.lean_structures.is_some()
            && left_binder == right_binder
            && !context.contains_key(&left_binder)
            && !self.opening_binder_captures(left_binder, domain, context)
        {
            return self.equal_with_binder(left_body, right_body, left_binder, domain, context);
        }
        let fresh = self.fresh_binder([left_body, right_body, domain], context)?;
        let variable = Expr::Var(fresh);
        let left = substitute(left_body, left_binder, &variable);
        let right = substitute(right_body, right_binder, &variable);
        self.equal_with_binder(&left, &right, fresh, domain, context)
    }

    pub(super) fn opening_binder_captures(
        &mut self,
        binder: u64,
        domain: &Expr,
        context: &KernelContext,
    ) -> bool {
        let mut occurrence = FreeVariable {
            variable: binder,
            absent: AddressSet::default(),
            footprints: self
                .normalization
                .absent_in_beta_bodies
                .as_ref()
                .map(|cache| &cache.capture_footprints),
        };
        // The domain can change between comparisons in the same context.
        if occurrence.occurs(domain) {
            return true;
        }
        let scope = context
            .judgment_scope
            .as_ref()
            .filter(|_| context.len() >= 8);
        let key = scope.map(|scope| (Arc::as_ptr(scope), context.let_scope, binder));
        if let Some((_, found)) =
            key.and_then(|key| self.conversion.binder_context_occurrences.get(&key))
        {
            if let Some(tracker) = &mut self.diagnostics.cache_stats {
                tracker.stats.binder_context_cache_hits += 1;
            }
            return *found;
        }

        let inherited = context
            .binder_parent
            .as_ref()
            .filter(|parent| parent.let_scope == context.let_scope)
            .and_then(|parent| {
                let key = (parent.scope.as_ptr(), parent.let_scope, binder);
                let (_, found) = self.conversion.binder_context_occurrences.get(&key)?;
                Some((parent.introduced, *found))
            });
        let mut scanned = 0;
        let found = if let Some((introduced, found)) = inherited {
            if let Some(tracker) = &mut self.diagnostics.cache_stats {
                tracker.stats.binder_parent_cache_hits += 1;
            }
            if found {
                true
            } else {
                scanned = 1;
                occurrence.occurs(&context[&introduced])
            }
        } else {
            context
                .values()
                .chain(context.local_definitions.values().map(Arc::as_ref))
                .any(|term| {
                    scanned += 1;
                    occurrence.occurs(term)
                })
        };
        if let Some(tracker) = &mut self.diagnostics.cache_stats {
            tracker.stats.binder_context_terms_scanned += scanned;
        }
        if self.conversion.binder_context_occurrences.len() < 65_536
            && let Some((key, scope)) = key.zip(scope)
        {
            // The weak owner preserves identity even after the scope exits.
            self.conversion
                .binder_context_occurrences
                .insert(key, (Arc::downgrade(scope), found));
        }
        found
    }

    // A binder without a local value is determined by its parent scope,
    // identifier and immutable annotation. Local definitions enter a new
    // scope separately because their value also affects judgment results.
    pub(super) fn enter_checked_binding(
        &mut self,
        context: &mut KernelContext,
        binder: u64,
        ty: &Expr,
    ) -> PreviousBinding {
        if self.lean.lean_structures.is_none() {
            return context.enter_binding(binder, ty.clone());
        }
        let (annotation, children) = match ty {
            Expr::Var(id) => (BindingAnnotation::Variable(*id), None),
            Expr::Apply(f, a) => (
                BindingAnnotation::Application([Arc::as_ptr(f), Arc::as_ptr(a)]),
                Some([f, a]),
            ),
            _ => return context.enter_binding(binder, ty.clone()),
        };

        let parent = context.judgment_scope.get_or_insert_with(|| Arc::new(0));
        let key = (Arc::as_ptr(parent), binder, annotation);
        let child = if let Some(scope) = self.conversion.binding_scopes.get(&key) {
            scope.child.clone()
        } else {
            let child = Arc::new(0);
            if self.conversion.binding_scopes.len() == BINDING_SCOPE_CAPACITY {
                let oldest = self
                    .conversion
                    .binding_scope_order
                    .pop_front()
                    .expect("full scope cache");
                self.conversion.binding_scopes.remove(&oldest);
            }
            self.conversion.binding_scope_order.push_back(key);
            self.conversion.binding_scopes.insert(
                key,
                BindingScope {
                    _parent: parent.clone(),
                    _annotation: children.map(|children| children.map(Arc::downgrade)),
                    child: child.clone(),
                },
            );
            child
        };

        let previous = context.enter_binding(binder, ty.clone());
        context.judgment_scope = Some(child);
        if previous.ty.is_none()
            && context.len() > 8
            && let Some(parent) = previous.judgment_scope.as_ref()
        {
            context.binder_parent = Some(BinderParent {
                scope: Arc::downgrade(parent),
                let_scope: context.let_scope,
                introduced: binder,
            });
        }
        previous
    }

    pub(super) fn equal_with_binder(
        &mut self,
        left: &Expr,
        right: &Expr,
        binder: u64,
        domain: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        let previous = self.enter_checked_binding(context, binder, domain);
        let equal = self.equal_in(left, right, context);
        context.leave_binding(binder, previous);
        equal
    }
    pub(super) fn equal_function_body(
        &mut self,
        binder: u64,
        domain: &Expr,
        body: &Expr,
        other: &Expr,
        context: &mut KernelContext,
        lambda_on_left: bool,
    ) -> KResult<bool> {
        // Conversion compares checked terms. Apply the neutral side to a
        // fresh variable so that existing references cannot become bound.
        let fresh = self.fresh_binder([body, other, domain], context)?;
        let body = substitute(body, binder, &Expr::Var(fresh));
        let applied = apply(other.clone(), Expr::Var(fresh));
        if lambda_on_left {
            self.equal_with_binder(&body, &applied, fresh, domain, context)
        } else {
            self.equal_with_binder(&applied, &body, fresh, domain, context)
        }
    }
}
