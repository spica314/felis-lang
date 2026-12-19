use super::*;

#[test]
fn composed_proof_retry_selects_only_exhausted_medium_theorems() {
    for (occurrences, expected) in [
        (None, false),
        (Some(65_536), false),
        (Some(65_537), true),
        (Some(131_072), true),
        (Some(131_073), false),
    ] {
        assert_eq!(
            Kernel::can_retry_composed_medium_proof(occurrences, CHECKING_STEP_LIMIT),
            expected
        );
        assert!(!Kernel::can_retry_composed_medium_proof(
            occurrences,
            "logical term type mismatch"
        ));
    }
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.enable_cache_stats();
    kernel.retry_composed_medium_proof(Some(65_537));
    assert_eq!(kernel.budget.remaining, 100_000_000);
    assert!(kernel.conversion.canonical_judgments.is_some());
    kernel.tick().unwrap();
    assert_eq!(kernel.cache_stats().unwrap().composed_proof_retry_steps, 1);
}

#[test]
fn nested_abstract_proof_lets_share_one_budget() {
    for count in [24, 160] {
        let mut body = Expr::Var(2);
        for id in (3..3 + count).rev() {
            body = Expr::Let(
                id,
                Box::new(Expr::Var(1)),
                Box::new(Expr::Var(2)),
                Box::new(body),
            );
        }
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.set_checking_budget(4000);
        let mut context = KernelContext::from([
            (1, Expr::Sort(Sort::Lean(Level::number(0)))),
            (2, Expr::Var(1)),
        ]);
        let scope = Arc::new(0);
        context.judgment_scope = Some(scope.clone());
        assert!(matches!(
            kernel.infer(&body, &mut context).unwrap(),
            Expr::Var(1)
        ));
        assert_eq!(kernel.checking_steps_used(), 5 * count as usize + 1);
        assert_eq!(context.len(), 2);
        assert!(matches!(context.get(&2), Some(Expr::Var(1))));
        assert!(Arc::ptr_eq(
            context.judgment_scope.as_ref().unwrap(),
            &scope
        ));
    }
}

#[test]
fn nested_checking_allowances_preserve_the_global_step_count() {
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.set_checking_budget(100);
    let outer = kernel.reserve_checking_steps(60);
    assert_eq!(kernel.checking_steps_used(), 0);

    kernel.tick().unwrap();
    let inner = kernel.reserve_checking_steps(10);
    assert_eq!(kernel.checking_steps_used(), 1);
    kernel.tick().unwrap();
    assert_eq!(kernel.checking_steps_used(), 2);
    kernel.release_checking_steps(inner);
    assert_eq!(kernel.checking_steps_used(), 2);
    kernel.release_checking_steps(outer);
    assert_eq!(kernel.checking_steps_used(), 2);
    assert_eq!(kernel.budget.remaining, 98);
}

#[test]
fn composed_small_proof_let_retry_requires_exhaustion_and_uses_checked_lets() {
    for (occurrences, allowed) in [
        (None, false),
        (Some(SMALL_LEAN_THEOREM_OCCURRENCES), true),
        (Some(SMALL_LEAN_THEOREM_OCCURRENCES + 1), false),
    ] {
        assert_eq!(
            Kernel::can_retry_small_proof(occurrences, CHECKING_STEP_LIMIT),
            allowed,
        );
        assert!(!Kernel::can_retry_small_proof(
            occurrences,
            "logical term type mismatch",
        ));
    }
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.configure_lean_declaration(Some(5007), false);
    kernel.retry_composed_small_proof_lets();
    assert!(kernel.policy.use_proof_let_definitions);
    assert!(kernel.conversion.canonical_judgments.is_some());
    assert_eq!(kernel.budget.remaining, 4_000_000);
}

#[test]
fn extending_deep_lean_theorem_budget_preserves_spent_steps() {
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.configure_lean_declaration(Some(4_461_972), true);
    kernel.tick().unwrap();
    kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::Deep);
    kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::Deep);
    assert_eq!(kernel.budget.remaining, SHARED_LEAN_THEOREM_BUDGET - 1);
    assert_eq!(kernel.checking_steps_used(), 1);
}

#[test]
fn shared_ordinary_lean_theorem_budget_extends_only_the_default_ordinary_tier() {
    for (proof, occurrences, explicit, expected) in [
        (
            LeanTheoremBudget::SharedOrdinary,
            21_049_334,
            false,
            SHARED_ORDINARY_LEAN_THEOREM_BUDGET,
        ),
        (
            LeanTheoremBudget::SharedOrdinary,
            21_049_334,
            true,
            VERY_LARGE_LEAN_THEOREM_BUDGET,
        ),
        (
            LeanTheoremBudget::SharedOrdinary,
            MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES + 1,
            false,
            SHARED_LEAN_THEOREM_BUDGET,
        ),
        (
            LeanTheoremBudget::DeepSharedOrdinary,
            195_841_437,
            false,
            DEEP_SHARED_ORDINARY_LEAN_THEOREM_BUDGET,
        ),
        (
            LeanTheoremBudget::DeepSharedOrdinary,
            195_841_437,
            true,
            VERY_LARGE_LEAN_THEOREM_BUDGET,
        ),
    ] {
        let mut kernel = Kernel::for_lean(Arc::default());
        if explicit {
            kernel.set_checking_budget(VERY_LARGE_LEAN_THEOREM_BUDGET);
        }
        kernel.configure_lean_declaration(Some(occurrences), !explicit);
        kernel.tick().unwrap();
        kernel.extend_shared_lean_theorem_budget(!explicit, proof);
        assert_eq!(kernel.checking_step_limit(), expected);
        assert_eq!(kernel.checking_steps_used(), 1);
        let lookup_only = !explicit && matches!(proof, LeanTheoremBudget::DeepSharedOrdinary);
        assert_eq!(
            kernel
                .conversion
                .shaped_conversions
                .lookup_only_normalization_enabled(),
            lookup_only
        );
        assert_eq!(
            matches!(
                kernel.normalization.fix_normalization,
                FixNormalization::Pending { lookup_only: true }
            ),
            lookup_only,
        );
    }
}

#[test]
fn lean_large_definitions_respect_explicit_checking_steps() {
    for (occurrences, limit, default, wanted) in [
        (1_048_576, LEAN_CHECKING_BUDGET, true, LEAN_CHECKING_BUDGET),
        (1_048_577, LEAN_CHECKING_BUDGET, true, 32_000_000),
        (1_048_577, 9, false, 9),
    ] {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.set_checking_budget(limit);
        kernel.tick().unwrap();
        kernel.configure_lean_declaration(None, default);
        kernel.configure_lean_definition(occurrences, default);
        assert_eq!(kernel.budget.remaining, wanted - 1);
        assert_eq!(kernel.checking_steps_used(), 1);
        assert_eq!(
            kernel.conversion.canonical_judgments.is_some(),
            occurrences > 1_048_576
        );
    }
}

#[test]
fn shared_theorem_budget_extension_preserves_an_explicit_limit() {
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.configure_lean_declaration(Some(62_000_000), true);
    assert_eq!(
        kernel.budget.checking_budget,
        VERY_LARGE_LEAN_THEOREM_BUDGET
    );
    kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::Dense);
    assert_eq!(kernel.budget.checking_budget, DENSE_LEAN_THEOREM_BUDGET);
    assert!(!kernel.policy.reduce_two_branch_recursors);
    kernel.tick().unwrap();
    kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::LargeDense);
    assert_eq!(kernel.budget.checking_budget, WIDE_LEAN_THEOREM_BUDGET);
    assert_eq!(kernel.checking_steps_used(), 1);
    assert!(kernel.policy.reduce_two_branch_recursors);

    kernel.set_checking_budget(17);
    kernel.extend_shared_lean_theorem_budget(false, LeanTheoremBudget::LargeDense);
    assert_eq!(kernel.budget.checking_budget, 17);
    assert_eq!(kernel.budget.remaining, 17);
    assert!(!kernel.policy.reduce_two_branch_recursors);
    kernel.configure_lean_wide_theorem(false);
    assert_eq!(kernel.budget.remaining, 17);
    assert!(!kernel.policy.reduce_two_branch_recursors);
    kernel.configure_lean_wide_theorem(true);
    assert_eq!(kernel.budget.remaining, WIDE_LEAN_THEOREM_BUDGET);
    assert!(kernel.policy.reduce_two_branch_recursors);
}

#[test]
fn normalization_depth_diagnostics_sample_the_failing_call_and_its_callers() {
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.enable_cache_stats();
    kernel.normalization.whnf_depth = 3;
    let term = (0..3).fold(Expr::Var(42), |inner, _| Expr::Project(Box::new(inner), 0));
    let mut context = KernelContext::from([(42, prop())]);

    assert_eq!(
        kernel.whnf_in(&term, &mut context).unwrap_err(),
        WHNF_DEPTH_LIMIT
    );
    let stats = kernel.cache_stats().unwrap();
    assert_eq!(stats.normalization_depth_exhaustions, 1);
    let trace = stats.last_normalization_depth_trace.unwrap();
    assert_eq!(trace.steps, 3);
    assert_eq!(trace.leaf.local_bindings, 1);
    assert_eq!(trace.leaf.call, LeanNormalizationCall::ProjectionReceiver);
    assert_eq!(trace.calls_by_kind.projection_receiver, 2);
    assert_eq!(trace.calls_by_kind.other, 1);
    assert_eq!(
        trace.callers[0].unwrap().call,
        LeanNormalizationCall::ProjectionReceiver
    );
    assert_eq!(trace.propagated_calls, 3);
    assert!(trace.callers[0].is_some());
    assert!(trace.callers[1].is_some());
    assert!(trace.callers[2].is_none());
}

#[test]
fn large_dense_projection_budget_retains_explicit_probe_policy() {
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.configure_lean_declaration(Some(553_807_627), true);
    kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::LargeDense);
    assert!(kernel.policy.shorten_dense_projection_probes);
    assert!(!kernel.policy.paired_beta_enabled);
    assert!(kernel.normalization.fix_substitutions.is_some());

    kernel.set_checking_budget(17);
    kernel.configure_lean_declaration(Some(553_807_627), false);
    kernel.extend_shared_lean_theorem_budget(false, LeanTheoremBudget::LargeDense);
    assert!(kernel.policy.shorten_lean_probes);
    assert!(!kernel.policy.shorten_dense_projection_probes);
    assert!(kernel.policy.paired_beta_enabled);
    assert!(kernel.normalization.fix_substitutions.is_none());
    assert_eq!(kernel.budget.remaining, 17);
}

#[test]
fn short_dense_retry_requires_fuel_exhaustion_with_standard_probes() {
    let occurrences = Some(19_672_894);
    assert!(Kernel::can_retry_short_dense_proof(
        occurrences,
        CHECKING_STEP_LIMIT
    ));
    assert!(!Kernel::can_retry_short_dense_proof(
        occurrences,
        CONVERSION_DEPTH_LIMIT
    ));
    assert!(!Kernel::can_retry_short_dense_proof(
        Some(MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES + 1),
        CHECKING_STEP_LIMIT,
    ));

    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.retry_short_lean_proof(occurrences, Some(LeanTheoremBudget::Dense));
    assert!(kernel.policy.shorten_lean_probes);
    assert!(!kernel.policy.shorten_dense_projection_probes);
    assert_eq!(kernel.checking_step_limit(), DENSE_LEAN_THEOREM_BUDGET);
    assert_eq!(kernel.checking_steps_used(), 0);
}

#[test]
fn compact_dense_import_extends_only_the_initial_check() {
    let occurrences = Some(62_758_919);
    let mut initial = Kernel::for_lean(Arc::default());
    initial.configure_lean_declaration(occurrences, true);
    initial.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::Dense);
    initial.tick().unwrap();
    initial.extend_lean_compact_dense_checking_budget();
    assert_eq!(initial.checking_step_limit(), 384_000_000);
    assert_eq!(initial.replay_checking_steps_used(), 1);

    let mut retry = Kernel::for_lean(Arc::default());
    retry.retry_short_lean_proof(occurrences, Some(LeanTheoremBudget::Dense));
    assert_eq!(retry.checking_step_limit(), DENSE_LEAN_THEOREM_BUDGET);
}

#[test]
fn short_small_retry_keeps_the_ordinary_checking_budget() {
    let occurrences = Some(SMALL_LEAN_THEOREM_OCCURRENCES);
    assert!(Kernel::can_retry_small_proof(
        occurrences,
        CHECKING_STEP_LIMIT
    ));
    assert!(!Kernel::can_retry_small_proof(
        occurrences,
        WHNF_DEPTH_LIMIT
    ));
    assert!(!Kernel::can_retry_small_proof(
        Some(SMALL_LEAN_THEOREM_OCCURRENCES + 1),
        CHECKING_STEP_LIMIT,
    ));

    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.retry_short_lean_proof(occurrences, None);
    assert!(kernel.policy.shorten_lean_probes);
    assert_eq!(kernel.checking_step_limit(), LEAN_CHECKING_BUDGET);
    assert_eq!(kernel.checking_steps_used(), 0);
}

#[test]
fn lean_definition_retry_charges_the_initial_steps_against_the_total_budget() {
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.configure_lean_definition(1024, true);
    assert_eq!(
        kernel.lean_definition_retry_budget(CONVERSION_DEPTH_LIMIT),
        None
    );
    kernel.budget.remaining = 3;
    assert_eq!(
        kernel.lean_definition_retry_budget(CHECKING_STEP_LIMIT),
        Some(13_000_003)
    );
    kernel.normalization.natural_programs.remaining = Some(0);
    assert_eq!(
        kernel.lean_definition_retry_budget(CHECKING_STEP_LIMIT),
        None
    );

    let mut large = Kernel::for_lean(Arc::default());
    large.configure_lean_definition(1_048_577, true);
    assert_eq!(
        large.lean_definition_retry_budget(CHECKING_STEP_LIMIT),
        None
    );
}

#[test]
fn lean_theorem_budget_tracks_expanded_occurrence_boundaries() {
    for (occurrences, total, unary_probe) in [
        (65_536, 3_000_000, false),
        (65_537, 4_000_000, false),
        (131_072, 4_000_000, false),
        (131_073, 16_000_000, false),
        (MIN_SINGLE_ARGUMENT_PROOF_OCCURRENCES - 1, 16_000_000, false),
        (MIN_SINGLE_ARGUMENT_PROOF_OCCURRENCES, 16_000_000, true),
        (LARGE_JUDGMENT_PROOF_OCCURRENCES, 16_000_000, true),
        (LARGE_JUDGMENT_PROOF_OCCURRENCES + 1, 16_000_000, false),
        (MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES, 16_000_000, false),
        (MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES + 1, 32_000_000, false),
    ] {
        let large = occurrences > LARGE_JUDGMENT_PROOF_OCCURRENCES;
        let key_visits = if large {
            LARGE_JUDGMENT_KEY_VISITS
        } else {
            JUDGMENT_KEY_VISITS
        };
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.tick().unwrap();
        kernel.configure_lean_declaration(Some(occurrences), true);
        assert_eq!(kernel.budget.remaining, total - 1);
        assert!(kernel.conversion.checked_terms.is_some());
        assert_eq!(
            kernel.conversion.canonical_judgments.is_some(),
            occurrences > MAX_LARGE_LEAN_THEOREM_OCCURRENCES,
        );
        assert_eq!(
            kernel.conversion.judgment_key_search.visit_limit,
            key_visits
        );
        assert_eq!(kernel.normalization.absent_in_beta_bodies.is_some(), large);
        assert_eq!(kernel.normalization.batch_reduction_captures, large);
        assert_eq!(
            kernel.policy.shorten_lean_probes,
            occurrences > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES,
        );
        assert_eq!(kernel.policy.single_argument_known_proofs, unary_probe);
        assert_eq!(
            kernel.normalization.fix_substitutions.is_some(),
            occurrences > MAX_LARGE_LEAN_THEOREM_OCCURRENCES && !large,
        );
        assert_eq!(
            kernel.normalization.normalized_application_capacity,
            if large && occurrences <= MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES {
                LARGE_THEOREM_NORMALIZED_APPLICATION_CAPACITY
            } else {
                NORMALIZED_APPLICATION_CAPACITY
            },
        );
        assert_eq!(
            matches!(
                kernel.normalization.fix_normalization,
                FixNormalization::Pending { lookup_only: false }
            ),
            large && occurrences <= MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES,
        );

        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.set_checking_budget(98_765);
        kernel.tick().unwrap();
        kernel.configure_lean_declaration(Some(occurrences), false);
        assert_eq!(kernel.budget.remaining, 98_764);
        assert_eq!(kernel.checking_steps_used(), 1);
        assert!(kernel.normalization.fix_substitutions.is_none());
        assert!(kernel.conversion.checked_terms.is_some());
        assert_eq!(
            kernel.conversion.canonical_judgments.is_some(),
            occurrences > MAX_LARGE_LEAN_THEOREM_OCCURRENCES,
        );
        assert_eq!(
            kernel.conversion.judgment_key_search.visit_limit,
            key_visits
        );
        assert_eq!(kernel.normalization.absent_in_beta_bodies.is_some(), large);
        assert_eq!(kernel.normalization.batch_reduction_captures, large);
        assert_eq!(
            kernel.policy.shorten_lean_probes,
            occurrences > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES,
        );
        assert_eq!(kernel.policy.single_argument_known_proofs, unary_probe);
        assert_eq!(
            kernel.normalization.normalized_application_capacity,
            NORMALIZED_APPLICATION_CAPACITY
        );
        assert!(matches!(
            kernel.normalization.fix_normalization,
            FixNormalization::Disabled
        ));
    }
    for (occurrences, shorten) in [
        (LARGE_JUDGMENT_PROOF_OCCURRENCES + 1, false),
        (MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES, false),
        (MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES + 1, true),
    ] {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.set_checking_budget(1_000_000_000);
        kernel.configure_lean_declaration(Some(occurrences), false);
        assert_eq!(kernel.policy.shorten_lean_probes, shorten);
        assert_eq!(kernel.budget.remaining, 1_000_000_000);
    }
}

#[test]
fn nested_normalization_reports_depth_exhaustion_and_restores_budget() {
    let mut term = prop();
    for binder in 1..=4 {
        term = Expr::Let(binder, Box::new(prop()), Box::new(prop()), Box::new(term));
    }
    let mut kernel = Kernel::new();
    kernel.normalization.whnf_depth = 2;
    assert_eq!(kernel.whnf(&term).unwrap_err(), WHNF_DEPTH_LIMIT);
    assert!(kernel.whnf(&prop()).is_ok());
}

#[test]
fn composed_small_proof_retry_uses_the_ordinary_budget() {
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.configure_lean_declaration(Some(5_000), false);
    assert!(kernel.conversion.canonical_judgments.is_none());
    kernel.retry_composed_small_proof();
    assert!(kernel.conversion.canonical_judgments.is_some());
    assert_eq!(kernel.budget.remaining, LEAN_CHECKING_BUDGET);
    assert!(!kernel.policy.use_proof_let_definitions);
}

#[test]
fn normalization_retry_requires_computed_checked_division() {
    let mut kernel = Kernel::for_lean(Arc::default());
    assert!(!kernel.can_retry_checked_division(WHNF_DEPTH_LIMIT));
    kernel.record_natural_computation(NaturalFunction::Multiply);
    assert!(!kernel.can_retry_checked_division(WHNF_DEPTH_LIMIT));

    kernel.record_natural_computation(NaturalFunction::Remainder);
    assert!(!kernel.can_retry_checked_division(CHECKING_STEP_LIMIT));
    assert!(!kernel.can_retry_checked_division(CONVERSION_DEPTH_LIMIT));
    assert!(kernel.can_retry_checked_division(WHNF_DEPTH_LIMIT));
    assert_eq!(kernel.normalization.whnf_depth, 640);
    kernel.extend_lean_division_normalization_depth();
    assert_eq!(kernel.normalization.whnf_depth, 768);
}

#[test]
fn composed_small_proof_retries_use_fresh_application_result_arguments() {
    let argument = shared_var(2);
    let result = Arc::new(apply(Expr::Var(9), Expr::Var(1)));
    let retries: [fn(&mut Kernel); 2] = [
        Kernel::retry_composed_small_proof,
        Kernel::retry_composed_small_proof_lets,
    ];
    for retry in retries {
        let mut kernel = Kernel::for_lean(Arc::default());
        retry(&mut kernel);
        let updated = kernel.substitute_application_result(result.clone(), 1, &argument);
        let Expr::Apply(_, replacement) = updated else {
            panic!("substituted application");
        };
        assert!(matches!(replacement.as_ref(), Expr::Var(2)));
        assert!(!Arc::ptr_eq(&replacement, &argument));
    }
}

#[test]
fn natural_comparison_headroom_requires_completed_extended_probes_and_exhaustion() {
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.configure_lean_declaration(Some(MAX_LARGE_LEAN_THEOREM_OCCURRENCES + 1), true);
    let steps = kernel.checking_step_limit();
    let minimum = steps / 16;
    kernel
        .normalization
        .completed_natural_comparison_extension_steps = minimum - 1;
    assert!(!kernel.can_retry_natural_comparison_headroom(CHECKING_STEP_LIMIT));
    kernel
        .normalization
        .completed_natural_comparison_extension_steps = minimum;
    assert!(kernel.can_retry_natural_comparison_headroom(CHECKING_STEP_LIMIT));
    assert!(!kernel.can_retry_natural_comparison_headroom(WHNF_DEPTH_LIMIT));
    kernel.extend_lean_natural_comparison_headroom();
    assert_eq!(kernel.checking_step_limit(), 32_000_000);
    assert!(!kernel.can_retry_natural_comparison_headroom(CHECKING_STEP_LIMIT));
}

#[test]
fn checking_fuel_trace_samples_the_failing_inference_and_its_callers() {
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.enable_cache_stats();
    kernel.set_checking_budget(1);
    let mut context = KernelContext::new();
    let term = apply(prop(), Expr::Var(0));

    let limited =
        kernel.with_limited_checking(0, |kernel| kernel.infer(&term, &mut context).map(|_| ()));
    assert_eq!(limited.as_ref().unwrap_err(), CHECKING_STEP_LIMIT);
    kernel.finish_lean_checking_attempt(1, &limited);
    assert!(
        kernel
            .cache_stats()
            .unwrap()
            .last_checking_fuel_trace
            .is_none()
    );

    let result = kernel.check(&term, &prop(), &mut context);
    assert_eq!(result.as_ref().unwrap_err(), CHECKING_STEP_LIMIT);
    kernel.finish_lean_checking_attempt(2, &result);
    let trace = kernel
        .cache_stats()
        .unwrap()
        .last_checking_fuel_trace
        .unwrap();
    assert_eq!(trace.attempt, 2);
    assert_eq!(trace.steps, 1);
    assert_eq!(trace.checking_step_limit, 1);
    assert_eq!(trace.leaf.call, LeanCheckingFuelCall::Infer);
    assert!(
        trace
            .callers
            .iter()
            .flatten()
            .any(|caller| caller.call == LeanCheckingFuelCall::Check)
    );
}
