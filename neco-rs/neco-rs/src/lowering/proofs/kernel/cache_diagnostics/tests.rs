use super::*;

#[test]
fn head_work_attributes_cost_and_keeps_attempts_separate() {
    let mut first = CacheTracker::default();
    let left = Expr::Var(1);
    let right = |field| Expr::Project(Box::new(Expr::Var(2)), field);
    for field in 0..HEAD_WORK_CAPACITY {
        first.record_head_work(HeadWorkKind::Conversion, 8, &left, Some(&right(field)));
    }
    first.record_head_work(HeadWorkKind::Conversion, 9, &left, Some(&right(0)));
    first.record_head_work(
        HeadWorkKind::Conversion,
        10,
        &left,
        Some(&right(HEAD_WORK_CAPACITY)),
    );
    first.record_head_work(HeadWorkKind::Conversion, 7, &left, Some(&right(0)));

    let mut second = CacheTracker::default();
    second.record_head_work(HeadWorkKind::Conversion, 21, &left, Some(&right(0)));
    second.record_head_work(HeadWorkKind::SyntaxSuccess, 24, &left, Some(&right(0)));

    let mut stats = first.snapshot();
    stats.add(second.snapshot());
    let conversion = stats.head_work.conversion;
    assert_eq!(conversion.tracked_steps, HEAD_WORK_CAPACITY * 8 + 9 + 21);
    assert_eq!(conversion.capacity_omitted_steps, 10);
    assert_eq!(conversion.small_call_steps, 7);
    assert_eq!(
        [conversion.samples[0], conversion.samples[1]].map(|sample| {
            let sample = sample.unwrap();
            assert_eq!(sample.left, LeanConversionHead::Local);
            assert_eq!(
                sample.right,
                Some(LeanConversionHead::Projection { field: 0 })
            );
            (sample.attempt, sample.calls, sample.steps)
        }),
        [(2, 1, 21), (1, 2, 17)],
    );
    assert_eq!(stats.head_work.syntax_success.tracked_steps, 24);
    assert_eq!(
        stats.head_work.syntax_success.samples[0].unwrap().attempt,
        2
    );
}

#[test]
fn conversion_probe_cost_counts_nested_work_only_once() {
    let mut tracker = CacheTracker::default();
    let outer = tracker.conversion_probe_steps();
    let middle = tracker.conversion_probe_steps();
    let inner = tracker.conversion_probe_steps();
    tracker.conversion_probe_finished(inner, |probes| &mut probes.by_type, 30, true);
    tracker.conversion_probe_finished(middle, |probes| &mut probes.global_congruence, 80, false);
    tracker.conversion_probe_finished(outer, |probes| &mut probes.paired_beta, 120, true);

    let probes = tracker.stats.conversion_probes;
    assert_eq!(probes.by_type.inclusive_success_steps, 30);
    assert_eq!(probes.by_type.exclusive_success_steps, 30);
    assert_eq!(probes.global_congruence.inclusive_inconclusive_steps, 80);
    assert_eq!(probes.global_congruence.exclusive_inconclusive_steps, 50);
    assert_eq!(probes.paired_beta.inclusive_success_steps, 120);
    assert_eq!(probes.paired_beta.exclusive_success_steps, 40);
    assert_eq!(tracker.conversion_probe_steps(), 120);
}

#[test]
fn miss_history_evictions_are_counted_for_the_evicted_operation() {
    let mut tracker = CacheTracker::default();
    let scope = Arc::new(0);
    let miss = |tracker: &mut CacheTracker, kind, shape, success| {
        tracker.miss(kind, MIN_TRACKED_COST, success, Some(&scope), || {
            Some(MissOperands::Shapes([shape, 0]))
        })
    };
    miss(&mut tracker, CacheKind::Conversion, 0, true);
    miss(&mut tracker, CacheKind::Inference, 0, false);
    for shape in 0..(MISS_HISTORY_CAPACITY - 2) as u32 {
        miss(&mut tracker, CacheKind::Checking, shape, true);
    }
    assert_eq!(tracker.snapshot().conversion.history_evictions, 0);

    miss(&mut tracker, CacheKind::Normalization, 0, true);
    assert!(matches!(
        miss(&mut tracker, CacheKind::Conversion, 0, true),
        MissOutcome::Unmatched
    ));

    let mut stats = tracker.snapshot();
    assert_eq!(stats.conversion.history_evictions, 1);
    assert_eq!(stats.conversion.successful_history_evictions, 1);
    assert_eq!(stats.inference.history_evictions, 1);
    assert_eq!(stats.inference.successful_history_evictions, 0);
    assert_eq!(stats.weak_head_normalization.history_evictions, 0);
    stats.add(tracker.snapshot());
    assert_eq!(stats.conversion.history_evictions, 2);
    assert_eq!(stats.conversion.successful_history_evictions, 2);
}

#[test]
fn normalization_sample_excludes_nested_misses_and_requires_the_same_scope() {
    use crate::lowering::proofs::kernel::{Sort, apply};
    let sort = Expr::Sort(Sort::Prop);
    let term = apply(sort.clone(), sort);
    let mut tracker = CacheTracker::default();
    let mut first = KernelContext::new();
    first.judgment_scope = Some(Arc::new(0));
    let mut other = KernelContext::new();
    other.judgment_scope = Some(Arc::new(0));
    let observe = |tracker: &mut CacheTracker, context, steps, child_steps| {
        let enclosing = tracker.begin_normalization_miss();
        if child_steps > 0 {
            let enclosing = tracker.begin_normalization_miss();
            tracker.normalization_miss(child_steps, enclosing, false, context, &term, || None);
        }
        tracker.normalization_miss(steps, enclosing, true, context, &term, || {
            Some(MissOperands::Shapes([7, 0]))
        });
    };
    observe(&mut tracker, &first, 200, 0);
    observe(&mut tracker, &other, 400, 0);
    assert!(
        tracker
            .snapshot()
            .largest_normalization_repeat_after_success
            .is_none()
    );
    observe(&mut tracker, &first, 300, 80);
    let sample = tracker
        .snapshot()
        .largest_normalization_repeat_after_success
        .unwrap();
    assert_eq!(
        (
            sample.steps,
            sample.exclusive_steps,
            sample.first_success_steps
        ),
        (300, 220, 200)
    );
}

#[test]
fn checking_admission_samples_use_exact_scope_and_original_imports() {
    use crate::lowering::proofs::kernel::{Level, Sort, apply};
    let ty = Expr::Sort(Sort::Lean(Level::number(1)));
    let function = Expr::Global("f".into(), vec![], Arc::new(ty.clone()), None);
    let term = |id| apply(function.clone(), Expr::Var(id));
    let mut first = KernelContext::from([(1, ty.clone()), (2, ty.clone())]);
    let mut second = first.clone();
    let unknown = first.clone();
    first.judgment_scope = Some(Arc::new(0));
    second.judgment_scope = Some(Arc::new(0));

    let mut tracker = CacheTracker::default();
    tracker.sample_checking_admission(CheckingAdmission::Blocked, 1, &term(1), &ty, &first, 128);
    tracker.sample_checking_admission(CheckingAdmission::Blocked, 32, &term(1), &ty, &first, 128);
    tracker.sample_checking_admission(CheckingAdmission::Blocked, 32, &term(1), &ty, &first, 256);
    tracker.sample_checking_admission(CheckingAdmission::Blocked, 32, &term(2), &ty, &first, 512);
    tracker.sample_checking_admission(CheckingAdmission::Blocked, 32, &term(1), &ty, &second, 128);
    tracker.sample_checking_admission(CheckingAdmission::Blocked, 32, &term(1), &ty, &unknown, 128);

    let sample = tracker.snapshot().checking_admission_sample;
    assert_eq!(sample.sampled, 5);
    assert_eq!(sample.encoded, 4);
    assert_eq!(sample.distinct_judgments, 1);
    assert_eq!(sample.same_origin_repeats, 1);
    assert_eq!(sample.inclusive_same_origin_repeat_steps, 256);
    assert_eq!(sample.other_origins, 2);
    assert_eq!(sample.unknown_scope, 1);
    tracker.sample_checking_admission(CheckingAdmission::Recent, 128, &term(1), &ty, &first, 128);
    tracker.sample_checking_admission(CheckingAdmission::Recent, 128, &term(1), &ty, &first, 512);
    let mut another_let = first.clone();
    another_let.let_scope = 1;
    tracker.sample_checking_admission(
        CheckingAdmission::Recent,
        128,
        &term(1),
        &ty,
        &another_let,
        256,
    );
    let snapshot = tracker.snapshot();
    assert_eq!(snapshot.checking_admission_sample, sample);
    assert_eq!(snapshot.recent_checking_admission_sample.sampled, 3);
    assert_eq!(
        snapshot
            .recent_checking_admission_sample
            .same_origin_repeats,
        1
    );
    assert_eq!(
        snapshot.recent_checking_admission_sample.distinct_judgments,
        2
    );
    assert_eq!(snapshot.recent_checking_admission_sample.other_origins, 0);
    assert_eq!(
        snapshot
            .recent_checking_admission_sample
            .inclusive_same_origin_repeat_steps,
        512
    );
}

#[test]
fn repeated_conversion_patterns_keep_scope_history_and_attempts_separate() {
    let mut tracker = CacheTracker::default();
    let mut first = KernelContext::new();
    first.judgment_scope = Some(Arc::new(0));
    let mut second = KernelContext::new();
    second.judgment_scope = Some(Arc::new(0));
    let term = Expr::Var(1);
    let mut record = |context: &KernelContext, key, steps, finished_at, succeeded| {
        tracker.conversion_miss(
            CacheKind::Conversion,
            ConversionWork {
                steps,
                exclusive_steps: if key == 1 { 1 } else { steps / 2 },
                finished_at,
                exact_entries: 2,
            },
            succeeded,
            context,
            [&term, &term],
            || Some(MissOperands::Shapes([0, key])),
        );
    };
    record(&first, 1, 300, 300, false);
    record(&first, 1, 600, 900, true);
    record(&first, 1, 450, 1350, false);
    record(&first, 2, 300, 1650, true);
    record(&first, 2, 800, 2450, true);
    record(&second, 1, 300, 2750, true);
    record(&second, 1, 700, 3450, true);
    let patterns = tracker.snapshot().repeated_conversion_patterns;
    let [Some(a), Some(b), Some(c), ..] = patterns else {
        panic!("expected three distinct patterns");
    };
    assert_eq!(a.scope, b.scope);
    assert_ne!(a.scope, c.scope);
    assert_ne!(a.pattern, b.pattern);
    assert_eq!(a.repeats, 2);
    assert_eq!(a.successful_repeats, 1);
    assert_eq!(a.inclusive_steps, 1050);
    assert_eq!(a.largest_steps, 600);
    assert_eq!(a.first_repeat_finished_at, 900);
    assert_eq!(a.last_repeat_finished_at, 1350);
    assert_eq!(a.first_success_steps, Some(600));
    assert_eq!(a.repeats_after_success, 1);
    assert_eq!(a.inclusive_steps_after_success, 450);
    assert_eq!(a.exclusive_steps, 2);
    assert_eq!(a.exclusive_steps_after_success, 1);

    let one = tracker.snapshot();
    let most_exclusive = one.exclusive_repeated_conversion_patterns[0].unwrap();
    assert_eq!(most_exclusive.pattern, b.pattern);
    assert_eq!(most_exclusive.scope, b.scope);
    assert_eq!(most_exclusive.exclusive_steps, 400);
    let mut merged = LeanReplayCacheStats::default();
    merged.add(one);
    merged.add(one);
    for patterns in [
        merged.repeated_conversion_patterns,
        merged.exclusive_repeated_conversion_patterns,
    ] {
        assert_eq!(
            patterns[..2]
                .iter()
                .flatten()
                .map(|sample| sample.attempt)
                .collect::<Vec<_>>(),
            [1, 2]
        );
    }
}

#[test]
fn repeated_cache_misses_require_the_same_scope_and_operation() {
    let mut tracker = CacheTracker::default();
    let scope = Arc::new(0);
    let other_scope = Arc::new(0);
    let operands = || Some(MissOperands::Shapes([42, 57]));
    for (kind, scope, steps) in [
        (CacheKind::Conversion, Some(&scope), 512),
        (CacheKind::Conversion, Some(&scope), 600),
        (CacheKind::Conversion, Some(&other_scope), 800),
        (CacheKind::ConversionByType, Some(&scope), 900),
        (CacheKind::Conversion, None, 1000),
        (CacheKind::Conversion, Some(&scope), 12),
    ] {
        tracker.miss(kind, steps, steps != 600, scope, operands);
    }
    tracker.miss(CacheKind::Conversion, 1024, false, Some(&scope), || None);
    let activity = tracker.stats.conversion;
    assert_eq!(activity.misses, 7);
    assert_eq!(activity.keyed_misses, 4);
    assert_eq!(activity.expensive_misses_without_scope, 1);
    assert_eq!(activity.inclusive_miss_steps_without_scope, 1000);
    assert_eq!(activity.expensive_misses_without_operands, 1);
    assert_eq!(activity.inclusive_miss_steps_without_operands, 1024);
    assert_eq!(activity.repeated_misses, 1);
    assert_eq!(activity.inclusive_repeated_miss_steps, 600);
    assert_eq!(activity.successful_repeats, 0);
    assert_eq!(activity.misses_after_success, 1);
    assert_eq!(activity.inclusive_miss_steps_after_success, 600);

    tracker.miss(CacheKind::Conversion, 700, true, Some(&scope), operands);
    let activity = tracker.stats.conversion;
    assert_eq!(activity.successful_repeats, 1);
    assert_eq!(activity.inclusive_successful_repeat_steps, 700);
    assert_eq!(activity.inclusive_repeated_miss_steps, 1300);
    assert_eq!(activity.misses_after_success, 2);
    assert_eq!(activity.inclusive_miss_steps_after_success, 1300);
    assert_eq!(activity.largest_miss_after_success, 700);

    let mut combined = LeanCacheActivity::default();
    combined.add(activity);
    combined.add(activity);
    assert_eq!(combined.expensive_misses_without_scope, 2);
    assert_eq!(combined.expensive_misses_without_operands, 2);
    assert_eq!(combined.inclusive_miss_steps_without_scope, 2000);
    assert_eq!(combined.inclusive_miss_steps_without_operands, 2048);
}

#[test]
fn largest_repeat_keeps_the_operand_signature_and_previous_result() {
    use std::sync::Arc;

    let mut tracker = CacheTracker::default();
    let mut context = KernelContext::new();
    context.judgment_scope = Some(Arc::new(0));
    let head = Expr::Global("lean:42".into(), Vec::new(), Arc::new(Expr::Var(7)), None);
    let left = Expr::Apply(Arc::new(head), Arc::new(Expr::Var(7)));
    let right = Expr::Var(7);
    let operands = || Some(MissOperands::Shapes([1, 2]));

    for (steps, succeeded) in [(200, false), (750, true), (530, false)] {
        tracker.conversion_miss(
            CacheKind::Conversion,
            ConversionWork {
                steps,
                exclusive_steps: steps / 2,
                finished_at: 1000 + steps,
                exact_entries: 7,
            },
            succeeded,
            &context,
            [&left, &right],
            operands,
        );
    }
    let highest = tracker.stats.largest_conversion_repeat.unwrap();
    let after_success = tracker
        .stats
        .largest_conversion_repeat_after_success
        .unwrap();
    assert_eq!(highest.steps, 750);
    assert_eq!(highest.finished_at, 1750);
    assert_eq!(highest.exact_entries, 7);
    assert!(!highest.previously_succeeded);
    assert_eq!(highest.first_success_steps, None);
    assert!(highest.structurally_keyed);
    assert!(highest.succeeded);
    assert_eq!(after_success.steps, 530);
    assert!(after_success.previously_succeeded);
    assert_eq!(after_success.first_success_steps, Some(750));
    assert!(!after_success.succeeded);
    assert_eq!(highest.operands[0].arguments, 1);
    assert_eq!(
        highest.operands[0].head,
        LeanConversionHead::Global {
            name_id: Some(42),
            transparent: false
        },
    );
    assert_eq!(highest.operands[1].head, LeanConversionHead::Local);
    assert_eq!(tracker.stats.conversion_miss_exclusive_steps, 740);
    assert_eq!(tracker.stats.conversion_repeat_exclusive_steps, 640);
    assert_eq!(
        tracker
            .stats
            .conversion_repeat_after_success_exclusive_steps,
        265
    );

    let mut collected = LeanReplayCacheStats::default();
    collected.add(tracker.stats);
    assert_eq!(collected.largest_conversion_repeat, Some(highest));
    assert_eq!(
        collected.largest_conversion_repeat_after_success,
        Some(after_success)
    );
    collected.add(tracker.stats);
    assert_eq!(collected.conversion_miss_exclusive_steps, 1480);
    assert_eq!(collected.conversion_repeat_exclusive_steps, 1280);
    assert_eq!(
        collected.conversion_repeat_after_success_exclusive_steps,
        530
    );
}

#[test]
fn retry_after_failure_is_counted_only_after_a_positive_result() {
    let mut tracker = CacheTracker::default();
    let scope = Arc::new(0);
    let operands = || Some(MissOperands::Shapes([1, 2]));

    tracker.miss(CacheKind::Conversion, 300, false, Some(&scope), operands);
    tracker.miss(CacheKind::Conversion, 500, true, Some(&scope), operands);
    let before = tracker.stats.conversion;
    assert_eq!(before.successful_repeats, 1);
    assert_eq!(before.misses_after_success, 0);

    tracker.miss(CacheKind::Conversion, 400, false, Some(&scope), operands);
    let after = tracker.stats.conversion;
    assert_eq!(after.successful_repeats, 1);
    assert_eq!(after.misses_after_success, 1);
    assert_eq!(after.inclusive_miss_steps_after_success, 400);
    assert_eq!(after.largest_miss_after_success, 400);
}
