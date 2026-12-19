//! Per-attempt accounting and retention of expensive misses.
use super::*;

impl CacheTracker {
    pub(in crate::lowering::proofs::kernel) fn record_head_work(
        &mut self,
        kind: HeadWorkKind,
        steps: usize,
        left: &Expr,
        right: Option<&Expr>,
    ) {
        let summary = self.stats.head_work.get_mut(kind);
        if steps < 8 {
            summary.small_call_steps = summary.small_call_steps.saturating_add(steps);
            return;
        }
        let key = HeadWorkKey {
            kind,
            left: LeanConversionOperand::of(left).head,
            right: right.map(|term| LeanConversionOperand::of(term).head),
        };
        let at_capacity = self.head_work.len() >= HEAD_WORK_CAPACITY;
        let total = match self.head_work.entry(key) {
            Entry::Occupied(entry) => entry.into_mut(),
            Entry::Vacant(entry) if !at_capacity => entry.insert(HeadWorkTotal::default()),
            Entry::Vacant(_) => {
                summary.capacity_omitted_steps =
                    summary.capacity_omitted_steps.saturating_add(steps);
                return;
            }
        };
        total.steps = total.steps.saturating_add(steps);
        total.calls += 1;
        summary.tracked_steps = summary.tracked_steps.saturating_add(steps);
    }

    pub(in crate::lowering::proofs::kernel) fn checking_fuel_returned(
        &mut self,
        call: LeanCheckingFuelCall,
        steps: usize,
        checking_step_limit: usize,
        context: &KernelContext,
        operands: &[&Expr],
    ) {
        let frame = || {
            let mut heads = [None; 2];
            for (head, term) in heads.iter_mut().zip(operands) {
                *head = Some(LeanConversionOperand::of(term));
            }
            LeanCheckingFuelFrame {
                call,
                local_bindings: context.len(),
                operands: heads,
            }
        };
        if let Some(trace) = &mut self.pending_checking_fuel_trace
            && trace.steps == steps
            && trace.checking_step_limit == checking_step_limit
        {
            trace.propagated_calls += 1;
            if trace.propagated_calls.is_power_of_two()
                && let Some(sample) = trace
                    .callers
                    .get_mut(trace.propagated_calls.trailing_zeros() as usize)
            {
                *sample = Some(frame());
            }
        } else {
            self.pending_checking_fuel_trace = Some(LeanCheckingFuelTrace {
                attempt: 0,
                steps,
                checking_step_limit,
                leaf: frame(),
                propagated_calls: 0,
                callers: [None; 9],
            });
        }
    }

    pub(in crate::lowering::proofs::kernel) fn finish_checking_attempt(
        &mut self,
        attempt: usize,
        exhausted: bool,
    ) {
        let trace = self.pending_checking_fuel_trace.take();
        if exhausted && let Some(mut trace) = trace {
            trace.attempt = attempt;
            self.stats.last_checking_fuel_trace = Some(trace);
        }
    }

    pub(in crate::lowering::proofs::kernel) fn conversion_probe_steps(&self) -> usize {
        self.exclusive_conversion_probe_steps
    }

    pub(in crate::lowering::proofs::kernel) fn conversion_probe_finished(
        &mut self,
        started: usize,
        select: impl FnOnce(&mut LeanConversionProbes) -> &mut LeanConversionProbeStats,
        steps: usize,
        success: bool,
    ) {
        let nested = self.exclusive_conversion_probe_steps - started;
        let exclusive = steps.saturating_sub(nested);
        self.exclusive_conversion_probe_steps = self
            .exclusive_conversion_probe_steps
            .saturating_add(exclusive);
        select(&mut self.stats.conversion_probes).record(steps, exclusive, success);
    }

    pub(in crate::lowering::proofs::kernel) fn begin_normalization_miss(&mut self) -> usize {
        std::mem::take(&mut self.nested_normalization_miss_steps)
    }

    pub(in crate::lowering::proofs::kernel) fn normalization_miss<'a>(
        &mut self,
        steps: usize,
        enclosing_nested_steps: usize,
        succeeded: bool,
        context: &KernelContext,
        term: &Expr,
        operands: impl FnOnce() -> Option<MissOperands<'a>>,
    ) {
        let exclusive_steps = steps.saturating_sub(self.nested_normalization_miss_steps);
        self.nested_normalization_miss_steps = enclosing_nested_steps.saturating_add(steps);
        self.record_head_work(HeadWorkKind::Normalization, exclusive_steps, term, None);
        let MissOutcome::Repeated {
            first_success_steps: Some(first_success_steps),
            structurally_keyed,
            ..
        } = self.miss(
            CacheKind::Normalization,
            steps,
            succeeded,
            context.judgment_scope.as_ref(),
            operands,
        )
        else {
            return;
        };
        let retained = &mut self.stats.largest_normalization_repeat_after_success;
        if retained.is_none_or(|prior| prior.rank() < (exclusive_steps, steps)) {
            *retained = Some(LeanRepeatedNormalization {
                steps,
                exclusive_steps,
                first_success_steps,
                local_bindings: context.len(),
                term: LeanConversionOperand::of(term),
                structurally_keyed,
                succeeded,
            });
        }
    }

    pub(in crate::lowering::proofs::kernel) fn conversion_depth_exhausted(
        &mut self,
        in_worklist: bool,
        steps: usize,
        context: &KernelContext,
        operands: [&Expr; 2],
    ) {
        self.stats
            .conversion_depth
            .record(in_worklist, steps, context, operands);
        self.next_outside_depth_caller = (!in_worklist).then_some(1);
    }

    pub(in crate::lowering::proofs::kernel) fn conversion_depth_propagated(
        &mut self,
        depth: usize,
        steps: usize,
        context: &KernelContext,
        operands: [&Expr; 2],
    ) {
        if self.next_outside_depth_caller != Some(depth) {
            return;
        }
        let trace = self
            .stats
            .conversion_depth
            .last_outside_worklist_trace
            .as_mut()
            .expect("outside-worklist depth exhaustion");
        trace.propagated_calls = depth;
        self.next_outside_depth_caller = depth.checked_add(1);
        if depth.is_power_of_two()
            && let Some(sample) = trace.callers.get_mut(depth.trailing_zeros() as usize)
        {
            *sample = Some(LeanConversionDepthSample::of(steps, context, operands));
        }
    }

    pub(in crate::lowering::proofs::kernel) fn normalization_depth_exhausted(
        &mut self,
        steps: usize,
        context: &KernelContext,
        term: &Expr,
        call: LeanNormalizationCall,
    ) {
        self.stats.normalization_depth_exhaustions =
            self.stats.normalization_depth_exhaustions.saturating_add(1);
        self.stats.last_normalization_depth_trace = Some(LeanNormalizationDepthTrace {
            steps,
            leaf: LeanNormalizationDepthFrame::of(context, term, call),
            propagated_calls: 0,
            calls_by_kind: LeanNormalizationDepthCalls::default(),
            callers: [None; 10],
        });
        self.next_normalization_depth_caller = Some(1);
    }

    pub(in crate::lowering::proofs::kernel) fn normalization_depth_pending(
        &self,
        depth: usize,
    ) -> bool {
        self.next_normalization_depth_caller == Some(depth)
    }

    pub(in crate::lowering::proofs::kernel) fn normalization_depth_returned(
        &mut self,
        depth: usize,
        steps: usize,
        failed: bool,
        context: &KernelContext,
        term: &Expr,
        call: LeanNormalizationCall,
    ) {
        let trace = self
            .stats
            .last_normalization_depth_trace
            .as_mut()
            .expect("normalization depth exhaustion");
        if !failed || trace.steps != steps {
            self.next_normalization_depth_caller = None;
            return;
        }
        trace.propagated_calls = depth;
        trace.calls_by_kind.record(call);
        self.next_normalization_depth_caller = depth.checked_add(1);
        if depth.is_power_of_two()
            && let Some(sample) = trace.callers.get_mut(depth.trailing_zeros() as usize)
        {
            *sample = Some(LeanNormalizationDepthFrame::of(context, term, call));
        }
    }

    pub(in crate::lowering::proofs::kernel) fn sample_checking_admission(
        &mut self,
        admission: CheckingAdmission,
        signature: u64,
        term: &Expr,
        ty: &Expr,
        context: &KernelContext,
        steps: usize,
    ) {
        const MAX_SAMPLES: usize = 8192;
        const MAX_SHADOW_NODES: usize = 32_768;
        const MAX_VISITS: usize = 262_144;
        const MAX_VISITS_PER_SAMPLE: usize = 768;

        let signature_mask = match admission {
            CheckingAdmission::Blocked => 31,
            CheckingAdmission::Recent => 127,
        };
        if signature & signature_mask != 0 {
            return;
        }
        let (stats, shadow) = match admission {
            CheckingAdmission::Blocked => (
                &mut self.stats.checking_admission_sample,
                &mut self.checking_admission_shadow,
            ),
            CheckingAdmission::Recent => (
                &mut self.stats.recent_checking_admission_sample,
                &mut self.recent_checking_admission_shadow,
            ),
        };
        let shadow = shadow.get_or_insert_with(Box::default);
        let allowance = MAX_VISITS_PER_SAMPLE
            .min(MAX_VISITS.saturating_sub(stats.encoding_visits))
            .min(MAX_SHADOW_NODES.saturating_sub(shadow.canonical.shape_nodes().0));
        if stats.sampled == MAX_SAMPLES || allowance == 0 {
            stats.omitted_at_sampling_limit += 1;
            return;
        }

        stats.sampled += 1;
        let scope = context.judgment_scope.as_ref();
        if scope.is_none() && !context.is_empty() {
            stats.unknown_scope += 1;
            return;
        }

        let mut scan = Scan::new(allowance);
        let mut imports = Vec::new();
        let key = shadow
            .canonical
            .encode_with_imports(term, ty, context, &mut scan, &mut imports);
        stats.encoding_visits += allowance - scan.remaining;
        let Some(key) = key else {
            stats.encoding_rejections += 1;
            return;
        };

        stats.encoded += 1;
        let origins = shadow.seen.entry(key).or_default();
        let first = origins.is_empty();
        let origin = CheckingOriginKey {
            scope: scope.map(Arc::as_ptr),
            imports,
        };
        match origins.entry(origin) {
            Entry::Occupied(_) => {
                stats.same_origin_repeats += 1;
                stats.inclusive_same_origin_repeat_steps = stats
                    .inclusive_same_origin_repeat_steps
                    .saturating_add(steps);
                if stats
                    .largest_same_origin_repeat
                    .is_none_or(|previous| previous.steps < steps)
                {
                    stats.largest_same_origin_repeat = Some(LeanCheckingAdmissionRepeat {
                        steps,
                        local_bindings: context.len(),
                        term: LeanConversionOperand::of(term),
                        expected_type: LeanConversionOperand::of(ty),
                    });
                }
            }
            Entry::Vacant(entry) => {
                entry.insert(scope.map(Arc::downgrade));
                stats.distinct_judgments += usize::from(first);
                stats.other_origins += usize::from(!first);
            }
        }
    }

    pub(in crate::lowering::proofs::kernel) fn snapshot(&self) -> LeanReplayCacheStats {
        let mut stats = self.stats;
        stats.attempts = 1;
        for (key, total) in &self.head_work {
            stats
                .head_work
                .get_mut(key.kind)
                .retain(LeanHeadWorkSample {
                    left: key.left,
                    right: key.right,
                    attempt: 1,
                    calls: total.calls,
                    steps: total.steps,
                });
        }
        for retained in &self.patterns {
            stats.retain_pattern(retained.sample, PatternCost::Inclusive);
        }
        for retained in &self.exclusive_patterns {
            stats.retain_pattern(retained.sample, PatternCost::Exclusive);
        }
        stats
    }

    fn sample_slot(
        patterns: &[RetainedPattern],
        id: usize,
        total: usize,
        cost: PatternCost,
    ) -> Option<usize> {
        if total == 0 {
            return None;
        }
        if let Some(index) = patterns.iter().position(|entry| entry.sample.pattern == id) {
            return Some(index);
        }
        if patterns.len() < CONVERSION_PATTERN_CAPACITY {
            return Some(patterns.len());
        }
        let (index, lowest) = patterns
            .iter()
            .enumerate()
            .min_by_key(|(_, entry)| cost.rank(&entry.sample))
            .expect("full conversion sample list");
        (total > cost.steps(&lowest.sample)).then_some(index)
    }

    fn record_pattern(
        &mut self,
        key: MissKey,
        work: ConversionWork,
        succeeded: bool,
        previously_succeeded: bool,
        describe: impl FnOnce() -> (usize, [LeanConversionOperand; 2]),
    ) {
        let ConversionWork {
            steps,
            exclusive_steps,
            finished_at,
            ..
        } = work;
        let history = self
            .misses
            .get_mut(&key)
            .expect("observed conversion history");
        let progress = &mut history.pattern;
        if progress.repeats == 0 {
            progress.first_repeat_finished_at = finished_at;
        }
        progress.repeats += 1;
        progress.successful_repeats += usize::from(succeeded);
        if previously_succeeded {
            progress.repeats_after_success += 1;
            progress.inclusive_steps_after_success =
                progress.inclusive_steps_after_success.saturating_add(steps);
            progress.exclusive_steps_after_success = progress
                .exclusive_steps_after_success
                .saturating_add(exclusive_steps);
        }
        progress.inclusive_steps = progress.inclusive_steps.saturating_add(steps);
        progress.exclusive_steps = progress.exclusive_steps.saturating_add(exclusive_steps);
        progress.largest_steps = progress.largest_steps.max(steps);
        let update = |sample: &mut LeanRepeatedConversionPattern| {
            sample.repeats = progress.repeats;
            sample.successful_repeats = progress.successful_repeats;
            sample.repeats_after_success = progress.repeats_after_success;
            sample.inclusive_steps_after_success = progress.inclusive_steps_after_success;
            sample.first_success_steps = history.first_success_steps;
            sample.inclusive_steps = progress.inclusive_steps;
            sample.exclusive_steps = progress.exclusive_steps;
            sample.exclusive_steps_after_success = progress.exclusive_steps_after_success;
            sample.largest_steps = progress.largest_steps;
            sample.last_repeat_finished_at = finished_at;
        };
        let inclusive = Self::sample_slot(
            &self.patterns,
            history.id,
            progress.inclusive_steps,
            PatternCost::Inclusive,
        );
        let exclusive = Self::sample_slot(
            &self.exclusive_patterns,
            history.id,
            progress.exclusive_steps,
            PatternCost::Exclusive,
        );
        if inclusive.is_none() && exclusive.is_none() {
            return;
        }
        let mut retained = self.patterns.iter().chain(&self.exclusive_patterns);
        let mut sample = if let Some(existing) = retained
            .clone()
            .find(|entry| entry.sample.pattern == history.id)
        {
            existing.sample
        } else {
            let scope = retained
                .find(|entry| entry.scope_identity.ptr_eq(&history._scope))
                .map(|entry| entry.sample.scope)
                .unwrap_or_else(|| {
                    self.next_scope_id += 1;
                    self.next_scope_id
                });
            let (local_bindings, operands) = describe();
            LeanRepeatedConversionPattern {
                attempt: 1,
                scope,
                pattern: history.id,
                repeats: 0,
                successful_repeats: 0,
                repeats_after_success: 0,
                inclusive_steps_after_success: 0,
                inclusive_steps: 0,
                exclusive_steps: 0,
                exclusive_steps_after_success: 0,
                largest_steps: 0,
                first_repeat_finished_at: progress.first_repeat_finished_at,
                last_repeat_finished_at: 0,
                first_success_steps: None,
                by_type: key.0 == CacheKind::ConversionByType,
                structurally_keyed: matches!(key.2, OperandKey::Shapes(_)),
                local_bindings,
                operands,
            }
        };
        update(&mut sample);
        for (patterns, index) in [
            (&mut self.patterns, inclusive),
            (&mut self.exclusive_patterns, exclusive),
        ] {
            if let Some(index) = index {
                let retained = RetainedPattern {
                    sample,
                    scope_identity: history._scope.clone(),
                };
                if index == patterns.len() {
                    patterns.push(retained);
                } else {
                    patterns[index] = retained;
                }
            }
        }
    }

    pub(in crate::lowering::proofs::kernel) fn hit(&mut self, kind: CacheKind, structural: bool) {
        let activity = kind.activity(&mut self.stats);
        activity.hits += 1;
        activity.structural_hits += usize::from(structural);
    }

    pub(in crate::lowering::proofs::kernel) fn miss<'a>(
        &mut self,
        kind: CacheKind,
        steps: usize,
        successful: bool,
        scope: Option<&Arc<u8>>,
        operands: impl FnOnce() -> Option<MissOperands<'a>>,
    ) -> MissOutcome {
        let activity = kind.activity(&mut self.stats);
        activity.misses += 1;
        activity.inclusive_miss_steps = activity.inclusive_miss_steps.saturating_add(steps);
        if steps < MIN_TRACKED_COST {
            return MissOutcome::Unmatched;
        }
        let Some(scope) = scope else {
            activity.expensive_misses_without_scope += 1;
            activity.inclusive_miss_steps_without_scope = activity
                .inclusive_miss_steps_without_scope
                .saturating_add(steps);
            return MissOutcome::Unmatched;
        };
        let Some(operands) = operands() else {
            activity.expensive_misses_without_operands += 1;
            activity.inclusive_miss_steps_without_operands = activity
                .inclusive_miss_steps_without_operands
                .saturating_add(steps);
            return MissOutcome::Unmatched;
        };
        let key = (kind, Arc::as_ptr(scope), operands.key());
        activity.keyed_misses += 1;
        if let Some(previous) = self.misses.get_mut(&key) {
            let first_success_steps = previous.first_success_steps;
            let previously_succeeded = first_success_steps.is_some();
            if previously_succeeded {
                activity.misses_after_success += 1;
                activity.inclusive_miss_steps_after_success = activity
                    .inclusive_miss_steps_after_success
                    .saturating_add(steps);
                activity.largest_miss_after_success =
                    activity.largest_miss_after_success.max(steps);
            }
            if successful {
                previous.first_success_steps.get_or_insert(steps);
            }
            activity.repeated_misses += 1;
            activity.inclusive_repeated_miss_steps =
                activity.inclusive_repeated_miss_steps.saturating_add(steps);
            if successful {
                activity.successful_repeats += 1;
                activity.inclusive_successful_repeat_steps = activity
                    .inclusive_successful_repeat_steps
                    .saturating_add(steps);
            }
            return MissOutcome::Repeated {
                key,
                first_success_steps,
                structurally_keyed: matches!(key.2, OperandKey::Shapes(_)),
            };
        }
        if self.misses.len() == MISS_HISTORY_CAPACITY {
            let oldest = self
                .miss_order
                .pop_front()
                .expect("full cache miss history");
            let evicted = self
                .misses
                .remove(&oldest)
                .expect("queued miss history entry");
            let activity = oldest.0.activity(&mut self.stats);
            activity.history_evictions += 1;
            activity.successful_history_evictions +=
                usize::from(evicted.first_success_steps.is_some());
        }
        self.miss_order.push_back(key);
        self.next_history_id += 1;
        self.misses.insert(
            key,
            operands.history(self.next_history_id, scope, successful.then_some(steps)),
        );
        MissOutcome::Unmatched
    }

    pub(in crate::lowering::proofs::kernel) fn conversion_miss<'a>(
        &mut self,
        kind: CacheKind,
        work: ConversionWork,
        succeeded: bool,
        context: &KernelContext,
        terms: [&Expr; 2],
        operands: impl FnOnce() -> Option<MissOperands<'a>>,
    ) {
        let ConversionWork {
            steps,
            exclusive_steps,
            finished_at,
            exact_entries,
        } = work;
        let work_kind = if matches!(kind, CacheKind::ConversionByType) {
            HeadWorkKind::ConversionByType
        } else {
            HeadWorkKind::Conversion
        };
        self.record_head_work(work_kind, exclusive_steps, terms[0], Some(terms[1]));
        self.stats.conversion_miss_exclusive_steps = self
            .stats
            .conversion_miss_exclusive_steps
            .saturating_add(exclusive_steps);
        let MissOutcome::Repeated {
            key,
            first_success_steps,
            structurally_keyed,
        } = self.miss(
            kind,
            steps,
            succeeded,
            context.judgment_scope.as_ref(),
            operands,
        )
        else {
            return;
        };
        let previously_succeeded = first_success_steps.is_some();
        self.stats.conversion_repeat_exclusive_steps = self
            .stats
            .conversion_repeat_exclusive_steps
            .saturating_add(exclusive_steps);
        if previously_succeeded {
            self.stats.conversion_repeat_after_success_exclusive_steps = self
                .stats
                .conversion_repeat_after_success_exclusive_steps
                .saturating_add(exclusive_steps);
        }
        self.record_pattern(key, work, succeeded, previously_succeeded, || {
            (context.len(), terms.map(LeanConversionOperand::of))
        });
        if self
            .stats
            .largest_conversion_repeat
            .is_some_and(|sample| sample.steps >= steps)
            && (!previously_succeeded
                || self
                    .stats
                    .largest_conversion_repeat_after_success
                    .is_some_and(|sample| sample.steps >= steps))
        {
            return;
        }
        let sample = LeanRepeatedConversion {
            steps,
            finished_at,
            previously_succeeded,
            exact_entries,
            first_success_steps,
            structurally_keyed,
            succeeded,
            by_type: kind == CacheKind::ConversionByType,
            local_bindings: context.len(),
            operands: terms.map(LeanConversionOperand::of),
        };
        LeanRepeatedConversion::retain_largest(&mut self.stats.largest_conversion_repeat, sample);
        if previously_succeeded {
            LeanRepeatedConversion::retain_largest(
                &mut self.stats.largest_conversion_repeat_after_success,
                sample,
            );
        }
    }
}
