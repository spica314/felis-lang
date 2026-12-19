use super::*;

#[test]
fn cached_maximum_preserves_fresh_names_and_overflow() {
    let ty = Arc::new(Expr::Sort(Sort::Prop));
    let compatible = |identifier, sibling| {
        let term = Arc::new(Expr::Let(
            91,
            Box::new(Expr::Var(1)),
            Box::new(Expr::Var(2)),
            Box::new(Expr::Lambda(
                identifier,
                ty.clone(),
                Arc::new(Expr::Lambda(identifier, ty.clone(), Arc::new(Expr::Var(3)))),
            )),
        ));
        let combined = Expr::Apply(term.clone(), Arc::new(Expr::Var(sibling)));
        let mut footprints = CaptureFootprints::default();
        assert!(footprints.absent(&term, 4));
        assert_eq!(footprints.known_maximum(&term), Some(identifier));
        let context = KernelContext::from([(1, Expr::Var(102))]);
        let direct = fresh_for_comparison([&combined], &context);
        let cached = fresh_with_footprints([&combined], &context, Some(&footprints));
        assert_eq!(cached, direct);
        cached
    };
    assert_eq!(compatible(100, 6).unwrap(), 103);
    assert_eq!(compatible(120, 6).unwrap(), 121);
    assert_eq!(compatible(120, 700).unwrap(), 701);
    assert_eq!(
        compatible(u64::MAX, 6).unwrap_err(),
        "binder identity overflow"
    );
}

#[test]
fn fresh_name_context_maximum_tracks_binding_updates_and_shadowing() {
    let mut context = KernelContext::from([(3, Expr::Var(70)), (5, Expr::Var(31))]);
    assert_eq!(fresh_for_comparison([], &context).unwrap(), 71);

    let added = context.enter_binding(40, Expr::Var(100));
    assert_eq!(context.maximum_binding_id.get(), Some(100));
    assert_eq!(fresh_for_comparison([], &context).unwrap(), 101);

    let shadowed = context.enter_binding(40, Expr::Var(9));
    assert_eq!(fresh_for_comparison([], &context).unwrap(), 71);
    context.leave_binding(40, shadowed);
    assert_eq!(fresh_for_comparison([], &context).unwrap(), 101);
    context.leave_binding(40, added);
    assert_eq!(
        fresh_for_comparison([&Expr::Var(90)], &context).unwrap(),
        91
    );

    context.insert(3, Expr::Var(20));
    assert_eq!(fresh_for_comparison([], &context).unwrap(), 32);
    context.remove(&5);
    assert_eq!(fresh_for_comparison([], &context).unwrap(), 21);
}

#[test]
fn substitution_reuses_a_completed_capture_footprint_for_another_name() {
    let term = Arc::new(apply(Expr::Var(1), Expr::Var(2)));
    let retained = term.clone();
    let mut cache = AbsentVariables::new(true);
    assert!(!cache.contains(&term, 99));
    assert!(cache.capture_footprints.absent(&term, 98));
    assert!(cache.contains(&term, 99));
    assert!(!cache.contains(&term, 1));
    assert_eq!(cache.hits, 0);
    assert_eq!(cache.activity.unwrap().footprint_hits, 1);
    assert_eq!(Arc::strong_count(&retained), 2);
}

#[test]
fn lexical_scan_reuses_a_child_footprint_without_losing_free_names() {
    let ty = Arc::new(Expr::Sort(Sort::Prop));
    let child = Arc::new(apply(Expr::Var(4), Expr::Var(7)));
    let wrapped = Expr::Apply(ty.clone(), child.clone());
    let mut footprints = CaptureFootprints::default();
    assert!(footprints.absent(&child, 8));
    assert!(footprints.known_absent(&child, 8));
    assert!(!free_with_footprints(&wrapped, 8, Some(&footprints)));
    assert!(free_with_footprints(&wrapped, 7, Some(&footprints)));

    let shadowed = Expr::Lambda(7, ty.clone(), Arc::new(wrapped.clone()));
    assert!(!free_with_footprints(&shadowed, 7, Some(&footprints)));
    let body = Expr::Lambda(7, ty, Arc::new(Expr::Var(1)));
    let mut substitution = Substitution::<false>::new(1, &wrapped, false, None);
    substitution.capture_footprints = Some(&footprints);
    let changed = substitution.run(&body).unwrap();
    assert!(matches!(&changed, Expr::Lambda(binder, ..) if *binder != 7));
    assert!(free(&changed, 7));
}

#[test]
fn plain_substitution_reuses_a_completed_body_footprint() {
    let body = Arc::new(apply(Expr::Var(1), Expr::Var(2)));
    let root = Expr::Apply(body.clone(), Arc::new(Expr::Var(3)));
    let replacement = Expr::Var(4);
    let mut footprints = CaptureFootprints::default();
    assert!(footprints.absent(&body, 3));

    let mut substitution = Substitution::<false>::new(3, &replacement, false, None);
    substitution.capture_footprints = Some(&footprints);
    let Some(Expr::Apply(unchanged, updated)) = substitution.run(&root) else {
        panic!("substitution should replace the free variable");
    };
    assert!(Arc::ptr_eq(&unchanged, &body));
    assert!(matches!(updated.as_ref(), Expr::Var(4)));
    assert!(substitution.shared_cache_is_empty());

    let mut substitution = Substitution::<false>::new(2, &replacement, false, None);
    substitution.capture_footprints = Some(&footprints);
    assert!(substitution.run(&root).is_some());
}

#[test]
fn capture_footprint_does_not_skip_a_genuine_capture() {
    let body = Arc::new(Expr::Lambda(
        3,
        Arc::new(Expr::Sort(Sort::Prop)),
        Arc::new(Expr::Var(1)),
    ));
    let replacement = Arc::new(apply(Expr::Var(3), Expr::Var(4)));
    let changed = AbsentVariables::default().substitute(body, 1, &replacement, true);
    assert!(matches!(&changed, Expr::Lambda(name, ..) if *name != 3));
    assert!(free(&changed, 3));
}
#[test]
fn deferred_capture_renames_each_capturing_binder_and_matches_the_expected_tree() {
    let domain = Arc::new(prop());
    let lambda = |id, body| Expr::Lambda(id, domain.clone(), Arc::new(body));
    let replacement = Arc::new(apply(
        apply(Expr::Var(2), Expr::Var(4)),
        apply(lambda(3, Expr::Var(3)), Expr::Var(8000)),
    ));
    let labels = [6u64, 7, 3, 2, 4, 0];
    let original = Expr::Tuple(
        labels
            .into_iter()
            .map(|id| lambda(id, apply(Expr::Var(0), Expr::Var(id))))
            .collect(),
    );
    let expected: Vec<_> = labels
        .into_iter()
        .map(|id| {
            if id == 0 {
                lambda(id, apply(Expr::Var(0), Expr::Var(0)))
            } else {
                let binder = if matches!(id, 2 | 4) { 8001 } else { id };
                lambda(binder, Expr::Apply(replacement.clone(), shared_var(binder)))
            }
        })
        .collect();
    let coarse = variable_candidates(&replacement).unwrap();
    assert!(coarse.contains(&3));
    assert!(!free(&replacement, 3));
    assert!(free(&replacement, 2) && free(&replacement, 4));
    let mut optimized =
        Substitution::<true>::new_shared(0, &replacement, false, None).batch_captures(true);
    let Expr::Tuple(actual) = optimized.run(&original).unwrap() else {
        panic!("tuple")
    };
    for (want, got) in expected.iter().zip(&actual) {
        let (Expr::Lambda(want_id, _, _), Expr::Lambda(got_id, _, _)) = (want, got) else {
            panic!("lambda")
        };
        assert_eq!(*want_id, *got_id);
        assert!(SyntaxComparison::new(256, None).equal(want, got));
    }
    assert_eq!(expected.len(), actual.len());
}

#[test]
fn substitution_preserves_sharing_across_thousands_of_applications() {
    let terms = (2..3002)
        .map(|id| {
            let term = Arc::new(apply(Expr::Var(1), Expr::Var(id)));
            Expr::Apply(term.clone(), term)
        })
        .collect();
    let replaced = substitute(&Expr::Tuple(terms), 1, &Expr::Var(4000));
    let Expr::Tuple(terms) = replaced else {
        panic!("expected the substituted tuple");
    };
    for (id, term) in (2..).zip(terms) {
        let Expr::Apply(left, right) = term else {
            panic!("expected a shared application");
        };
        assert!(Arc::ptr_eq(&left, &right), "application {id}");
        assert!(matches!(
            left.as_ref(),
            Expr::Apply(function, argument)
                if matches!(function.as_ref(), Expr::Var(4000))
                    && matches!(argument.as_ref(), Expr::Var(actual) if *actual == id)
        ));
    }
}

#[test]
fn a_structural_guard_is_reused_only_for_its_recursive_binder() {
    let spine = (0..1024).fold(Expr::Var(7), |function, _| apply(function, Expr::Var(1)));
    let body = Arc::new(Expr::Lambda(1, Arc::new(prop()), Arc::new(spine)));
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.enable_cache_stats();
    assert_eq!(kernel.checked_structural_index(9, &body).unwrap(), 0);
    assert_eq!(kernel.checked_structural_index(9, &body).unwrap(), 0);
    assert!(kernel.checked_structural_index(7, &body).is_err());
    let stats = kernel.cache_stats().unwrap();
    assert_eq!(stats.structural_guard_checks, 2);
    assert_eq!(stats.structural_guard_reuses, 1);
}

#[test]
fn free_variable_search_and_substitution_reuse_shared_lambdas() {
    const DEPTH: u64 = 32;
    let variable = DEPTH + 1;
    let replacement = variable + 1;
    let mut graph = Arc::new(Expr::Var(variable));
    for binder in 1..=DEPTH {
        graph = Arc::new(Expr::Lambda(
            binder,
            Arc::new(prop()),
            Arc::new(Expr::Apply(graph.clone(), graph)),
        ));
    }
    let mut search = FreeVariable {
        footprints: None,
        variable: replacement,
        absent: AddressSet::default(),
    };
    assert!(!search.occurs(&graph));
    assert_eq!(search.absent.len(), DEPTH as usize - 1);

    let changed = substitute(&graph, variable, &Expr::Var(replacement));
    let mut term = &changed;
    for binder in (1..=DEPTH).rev() {
        let Expr::Lambda(actual, _, body) = term else {
            panic!("expected the substituted lambda");
        };
        assert_eq!(*actual, binder);
        let Expr::Apply(left, right) = body.as_ref() else {
            panic!("expected a shared body");
        };
        assert!(Arc::ptr_eq(left, right));
        term = left;
    }
    assert!(matches!(term, Expr::Var(id) if *id == replacement));
}

#[test]
fn revisiting_a_lean_binder_reuses_only_the_same_checked_scope() {
    let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
    let mut context = KernelContext::new();
    let annotation = apply(Expr::Var(1), Expr::Var(2));
    let previous = kernel.enter_checked_binding(&mut context, 3, &annotation);
    let identity = context.judgment_scope.clone().unwrap();
    context.leave_binding(3, previous);

    let previous = kernel.enter_checked_binding(&mut context, 3, &annotation);
    assert!(Arc::ptr_eq(
        &identity,
        context.judgment_scope.as_ref().unwrap()
    ));
    context.leave_binding(3, previous);

    let other_annotation = apply(Expr::Var(1), Expr::Var(4));
    let previous = kernel.enter_checked_binding(&mut context, 3, &other_annotation);
    assert!(!Arc::ptr_eq(
        &identity,
        context.judgment_scope.as_ref().unwrap()
    ));
    context.leave_binding(3, previous);

    context.insert(2, Expr::Sort(Sort::Lean(Level::number(0))));
    kernel.enter_checked_binding(&mut context, 3, &annotation);
    assert!(!Arc::ptr_eq(
        &identity,
        context.judgment_scope.as_ref().unwrap()
    ));
}

#[test]
fn binder_occurrence_cache_respects_the_domain_and_local_context() {
    let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
    kernel.enable_cache_stats();
    let sort = Expr::Sort(Sort::Lean(Level::number(0)));
    let mut context = KernelContext::new();
    for binder in 1..=8 {
        context.insert(binder, sort.clone());
    }
    let previous = kernel.enter_checked_binding(&mut context, 9, &Expr::Var(1));
    assert!(!kernel.opening_binder_captures(20, &sort, &context));
    assert!(!kernel.opening_binder_captures(20, &sort, &context));
    assert!(kernel.opening_binder_captures(20, &Expr::Var(20), &context));

    context.let_scope = 1;
    context.local_definitions.insert(9, Arc::new(Expr::Var(20)));
    assert!(kernel.opening_binder_captures(20, &sort, &context));
    context.local_definitions.remove(&9);
    context.let_scope = 0;
    assert!(!kernel.opening_binder_captures(20, &sort, &context));
    context.leave_binding(9, previous);

    kernel.enter_checked_binding(&mut context, 9, &Expr::Var(20));
    assert!(kernel.opening_binder_captures(20, &sort, &context));
    let diagnostics = kernel.cache_stats().unwrap();
    assert_eq!(diagnostics.binder_context_cache_hits, 2);
    assert_eq!(diagnostics.binder_context_terms_scanned, 28);
}

#[test]
fn binder_occurrence_cache_reuses_only_unshadowed_parent_contexts() {
    let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
    kernel.enable_cache_stats();
    let sort = Expr::Sort(Sort::Lean(Level::number(0)));
    let mut context = KernelContext::new();
    for binder in 1..=8 {
        context.insert(binder, sort.clone());
    }
    kernel.enter_checked_binding(&mut context, 9, &Expr::Var(1));
    assert!(!kernel.opening_binder_captures(20, &sort, &context));

    kernel.enter_checked_binding(&mut context, 10, &Expr::Var(20));
    assert!(kernel.opening_binder_captures(20, &sort, &context));
    let previous = kernel.enter_checked_binding(&mut context, 11, &Expr::Var(1));
    assert!(kernel.opening_binder_captures(20, &sort, &context));
    context.leave_binding(11, previous);

    kernel.enter_checked_binding(&mut context, 10, &Expr::Var(1));
    assert!(!kernel.opening_binder_captures(20, &sort, &context));
    let diagnostics = kernel.cache_stats().unwrap();
    assert_eq!(diagnostics.binder_parent_cache_hits, 2);
    assert_eq!(diagnostics.binder_context_terms_scanned, 20);
}

#[test]
fn exact_lean_application_inference_respects_the_binding_context() {
    let prop = Expr::Sort(Sort::Lean(Level::number(0)));
    let ty = Expr::Sort(Sort::Lean(Level::number(1)));
    let function = |result| Expr::Pi(10, Arc::new(ty.clone()), Arc::new(result));
    let mut argument = Expr::Var(2);
    for _ in 0..32 {
        argument = apply(Expr::Var(1), argument);
    }
    let term = apply(Expr::Var(3), argument);
    let mut context = KernelContext::from([
        (1, function(ty.clone())),
        (2, ty.clone()),
        (3, function(prop)),
    ]);
    let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));

    assert!(
        matches!(kernel.infer(&term, &mut context).unwrap(), Expr::Sort(sort) if sort.is_prop())
    );
    let steps = kernel.checking_steps_used();
    assert!(steps >= 64);
    kernel.normalization.whnf_used_conversion = false;
    assert!(
        matches!(kernel.infer(&term, &mut context).unwrap(), Expr::Sort(sort) if sort.is_prop())
    );
    assert_eq!(kernel.checking_steps_used() - steps, 1);
    assert!(kernel.normalization.whnf_used_conversion);

    let previous = context.enter_binding(3, function(ty.clone()));
    assert!(
        matches!(kernel.infer(&term, &mut context).unwrap(), Expr::Sort(sort) if !sort.is_prop())
    );
    context.leave_binding(3, previous);
    let steps = kernel.checking_steps_used();
    assert!(
        matches!(kernel.infer(&term, &mut context).unwrap(), Expr::Sort(sort) if sort.is_prop())
    );
    assert_eq!(kernel.checking_steps_used() - steps, 1);
}

#[test]
fn substitution_shares_a_value_inserted_in_distinct_application_children() {
    let source = apply(Expr::Var(1), Expr::Var(1));
    let value = Expr::Lambda(2, Arc::new(prop()), Arc::new(Expr::Var(2)));
    let Expr::Apply(function, argument) = substitute(&source, 1, &value) else {
        panic!("expected an application");
    };
    assert!(Arc::ptr_eq(&function, &argument));
    assert!(SyntaxComparison::new(16, None).equal(&function, &value));
}

#[test]
fn substitution_shares_the_changed_result_of_a_shared_application() {
    let shared = Arc::new(apply(Expr::Var(9), Expr::Var(1)));
    let application = Expr::Apply(shared.clone(), shared.clone());
    let Expr::Apply(function, argument) = substitute(&application, 1, &Expr::Var(2)) else {
        panic!("expected an application");
    };
    assert!(Arc::ptr_eq(&function, &argument));
    assert!(!Arc::ptr_eq(&function, &shared));
    assert!(matches!(
        function.as_ref(),
        Expr::Apply(_, argument) if matches!(argument.as_ref(), Expr::Var(2))
    ));
}

#[test]
fn substituting_a_fixpoint_preserves_unchanged_shared_payloads() {
    let ty = Arc::new(prop());
    let body = Arc::new(Expr::Var(2));
    let fixed = Expr::Fix(1, ty.clone(), body.clone());
    let Expr::Fix(_, unchanged_ty, unchanged_body) = substitute(&fixed, 1, &Expr::Var(3)) else {
        panic!("expected a fixpoint");
    };
    assert!(Arc::ptr_eq(&ty, &unchanged_ty));
    assert!(Arc::ptr_eq(&body, &unchanged_body));

    let Expr::Fix(_, unchanged_ty, updated_body) = substitute(&fixed, 2, &Expr::Var(3)) else {
        panic!("expected a fixpoint");
    };
    assert!(Arc::ptr_eq(&ty, &unchanged_ty));
    assert!(matches!(updated_body.as_ref(), Expr::Var(3)));
}

#[test]
fn substitution_keeps_an_unchanged_function_domain_shared() {
    let sort = Arc::new(Expr::Sort(Sort::Prop));
    let domain = Arc::new(Expr::Pi(2, sort.clone(), sort));
    let ty = Expr::Pi(3, domain.clone(), Arc::new(Expr::Var(1)));
    let Expr::Pi(3, specialized_domain, specialized_result) = substitute(&ty, 1, &Expr::Var(4))
    else {
        panic!("expected the original function binder");
    };
    assert!(Arc::ptr_eq(&domain, &specialized_domain));
    assert!(matches!(specialized_result.as_ref(), Expr::Var(4)));
}

#[test]
fn application_substitution_reuses_absence_only_for_the_same_root_and_variable() {
    let domain = Arc::new((0..24).fold(Expr::Var(9), |left, _| apply(left, Expr::Var(9))));
    let shadowed = Arc::new(Expr::Lambda(1, domain, shared_var(1)));
    let mut kernel = Kernel::new();
    kernel.normalization.absent_in_application_results = Some(AbsentVariables::new(true));
    let first = kernel.substitute_application_result(shadowed.clone(), 1, &shared_var(2));
    let again = kernel.substitute_application_result(shadowed.clone(), 1, &shared_var(7));
    assert!(matches!(first, Expr::Lambda(1, ..)));
    assert!(matches!(again, Expr::Lambda(1, ..)));
    let cache = kernel
        .normalization
        .absent_in_application_results
        .as_mut()
        .unwrap();
    assert!(cache.hits > 0);
    let activity = cache.activity.unwrap();
    assert_eq!(activity.root_hits, 1);
    assert_eq!(activity.traversals, 1);
    assert_eq!(activity.traversal_visits, activity.largest_traversal);
    assert!(activity.traversal_visits >= AbsentVariables::MIN_VISITS);
    assert_eq!(activity.capture_restarts, 0);
    assert!(activity.lookups > activity.root_hits);
    assert!(activity.admissions > 0);
    assert_eq!(activity.live_displacements, 0);
    let colliding_variable = 1 + AbsentVariables::CAPACITY as u64;
    cache.remember(&shadowed, colliding_variable);
    assert_eq!(cache.activity.unwrap().live_displacements, 1);
    assert!(!cache.contains(&shadowed, 1));
    assert!(cache.contains(&shadowed, colliding_variable));
    assert!(!cache.contains(&shadowed, 9));
    let another = Arc::new(shadowed.as_ref().clone());
    drop(shadowed);
    assert!(!cache.contains(&another, 1));
    let updated = kernel.substitute_application_result(another, 9, &shared_var(7));
    assert!(free(&updated, 7));
    assert!(!free(&updated, 9));
}

#[test]
fn application_substitution_does_not_save_an_aborted_capture_walk() {
    let unrelated_prefix = (0..24).fold(Expr::Var(9), |left, _| apply(left, Expr::Var(9)));
    let lambda = Expr::Lambda(2, shared_var(9), shared_var(1));
    let affected = Arc::new(apply(unrelated_prefix, lambda));
    let wrapper = Arc::new(Expr::Apply(affected.clone(), shared_var(9)));
    let mut kernel = Kernel::new();
    kernel.normalization.absent_in_application_results = Some(AbsentVariables::new(true));
    let result = kernel.substitute_application_result(wrapper.clone(), 1, &shared_var(2));
    assert!(free(&result, 2));
    let activity = kernel
        .normalization
        .absent_in_application_results
        .as_ref()
        .unwrap()
        .activity
        .unwrap();
    assert_eq!(activity.traversals, 1);
    assert_eq!(activity.capture_restarts, 1);
    assert!(!free(&result, 1));
    assert!(
        !kernel
            .normalization
            .absent_in_application_results
            .as_mut()
            .unwrap()
            .contains(&affected, 1)
    );
    let result = kernel.substitute_application_result(wrapper, 1, &shared_var(3));
    assert!(free(&result, 3));
    assert!(!free(&result, 1));
}

#[test]
fn changed_substitution_reuses_the_capture_avoiding_result_for_identical_operands() {
    let prefix = (0..24).fold(Expr::Var(9), |left, _| apply(left, Expr::Var(9)));
    let lambda = Expr::Lambda(2, shared_var(9), shared_var(1));
    let body = Arc::new(apply(prefix, lambda));
    let argument = shared_var(2);
    let mut cache = AbsentVariables::for_large_lean_proof(true);
    let first = cache.substitute(body.clone(), 1, &argument, true);
    assert!(!cache.reused_changed);
    let again = cache.substitute(body.clone(), 1, &argument, true);
    assert!(cache.reused_changed);
    assert!(SyntaxComparison::new(256, None).equal(&first, &again));
    assert!(free(&again, 2));
    assert!(!free(&again, 1));
    let stats = cache.activity.unwrap();
    assert_eq!(stats.changed_admissions, 1);
    assert_eq!(stats.changed_hits, 1);
    assert_eq!(stats.changed_skipped_visits, stats.traversal_visits);

    let other = cache.substitute(body, 1, &shared_var(3), true);
    assert!(free(&other, 3));
    assert!(!free(&other, 2));
    assert_eq!(cache.activity.unwrap().changed_hits, 1);
}

#[test]
fn shared_argument_substitution_reuses_argument_after_capture_avoidance() {
    let argument = shared_var(2);
    let body = Arc::new(Expr::Lambda(
        2,
        Arc::new(prop()),
        Arc::new(apply(Expr::Var(9), Expr::Var(1))),
    ));
    let expected = substitute(&body, 1, &argument);
    let mut kernel = Kernel::for_lean(Arc::default());
    for absent in [None, Some(AbsentVariables::default())] {
        kernel.normalization.absent_in_application_results = absent;
        let result = kernel.substitute_application_result(body.clone(), 1, &argument);
        assert!(SyntaxComparison::new(128, None).equal(&result, &expected));
        let Expr::Lambda(binder, _, body) = &result else {
            panic!("capture-avoiding lambda");
        };
        assert_ne!(*binder, 2);
        let Expr::Apply(_, replacement) = body.as_ref() else {
            panic!("substituted application");
        };
        assert!(Arc::ptr_eq(replacement, &argument));
    }
}

#[test]
fn substitution_reuses_a_body_shared_by_distinct_binders() {
    const LEVELS: usize = 16;
    let replacement = Expr::Var(1);
    let mut body = Arc::new(Expr::Var(0));
    let ty = Arc::new(prop());
    for depth in 0..LEVELS {
        let id = (2 + 2 * depth) as u64;
        body = Arc::new(Expr::Tuple(vec![
            Expr::Lambda(id, ty.clone(), body.clone()),
            Expr::Lambda(id + 1, ty.clone(), body),
        ]));
    }

    let mut substitution = Substitution::<true>::new(0, &replacement, false, None);
    let changed = substitution.run(&body).unwrap();
    assert!(substitution.visits < 8 * LEVELS);

    let mut node = &changed;
    for _ in 0..LEVELS {
        let Expr::Tuple(branches) = node else {
            panic!("expected pair");
        };
        let [Expr::Lambda(_, _, left), Expr::Lambda(_, _, right)] = branches.as_slice() else {
            panic!("expected two binders");
        };
        assert!(Arc::ptr_eq(left, right));
        node = left;
    }
    assert!(matches!(node, Expr::Var(1)));
}

#[test]
fn substitution_keeps_unchanged_application_children_shared() {
    let closed = Arc::new(apply(
        Expr::Lambda(9, Arc::new(prop()), shared_var(9)),
        prop(),
    ));
    let application = Expr::Apply(closed.clone(), Arc::new(Expr::Var(1)));
    let Expr::Apply(function, argument) = substitute(&application, 1, &Expr::Var(2)) else {
        panic!("expected an application");
    };
    assert!(Arc::ptr_eq(&closed, &function));
    assert!(matches!(argument.as_ref(), Expr::Var(2)));

    let Expr::Apply(function, argument) = substitute(&application, 3, &Expr::Var(2)) else {
        panic!("expected the original application");
    };
    assert!(Arc::ptr_eq(&closed, &function));
    assert!(matches!(argument.as_ref(), Expr::Var(1)));
}

#[test]
fn substitution_updates_elimination_fields_without_capturing_branch_variables() {
    let elimination = Expr::Eliminate(Box::new(Elimination {
        family: Box::new(prop()),
        parameters: 0,
        equality: false,
        lean_k: Some(vec![(Expr::Var(1), Expr::Var(3))]),
        lean_large_elimination: false,
        constructors: vec![("ctor".into(), Expr::Var(1))],
        motive: Box::new(prop()),
        scrutinee: var(1),
        branches: vec![
            Expr::Lambda(2, Arc::new(prop()), shared_var(1)),
            Expr::Lambda(1, Arc::new(prop()), shared_var(1)),
        ],
    }));
    let Expr::Eliminate(updated) = substitute(&elimination, 1, &Expr::Var(2)) else {
        panic!("expected elimination");
    };
    assert!(matches!(updated.scrutinee.as_ref(), Expr::Var(2)));
    assert!(matches!(
        updated.lean_k.as_deref(),
        Some([(Expr::Var(2), Expr::Var(3))])
    ));
    assert!(matches!(
        updated.constructors.as_slice(),
        [(_, Expr::Var(2))]
    ));
    assert!(free(&updated.branches[0], 2));
    assert!(!free(&updated.branches[0], 1));
    assert!(
        matches!(&updated.branches[1], Expr::Lambda(1, _, body) if matches!(body.as_ref(), Expr::Var(1)))
    );
}

#[test]
fn substitution_avoids_capture_and_respects_shadowing() {
    // (lambda y. x)[x := y] must leave the inserted y free.
    for x in 0..12 {
        for y in 12..24 {
            let lambda = Expr::Lambda(y, Arc::new(prop()), shared_var(x));
            let result = substitute(&lambda, x, &Expr::Var(y));
            assert!(free(&result, y));
            assert!(!free(&result, x));
            let expected = Expr::Lambda(100, Arc::new(prop()), shared_var(y));
            assert!(Kernel::new().equal(&result, &expected).unwrap());
            let shadow = Expr::Lambda(x, Arc::new(prop()), shared_var(x));
            assert!(
                Kernel::new()
                    .equal(&shadow, &substitute(&shadow, x, &Expr::Var(y)))
                    .unwrap()
            );
            // Weakening by an unrelated binder preserves free substitution.
            let pi = Expr::Pi(80, Arc::new(prop()), Arc::new(lambda));
            let substituted = substitute(&pi, x, &Expr::Var(y));
            assert!(free(&substituted, y));
            assert!(!free(&substituted, x));
        }
    }
}

#[test]
fn indexed_capture_check_respects_free_and_bound_replacement_variables() {
    let replacement = apply(
        Expr::Var(1),
        Expr::Lambda(2, Arc::new(prop()), shared_var(2)),
    );
    let term = (1..=24).rev().fold(Expr::Var(0), |body, id| {
        Expr::Lambda(id, Arc::new(prop()), Arc::new(body))
    });
    let substituted = substitute(&term, 0, &replacement);
    assert!(free(&substituted, 1));
    assert!(!free(&substituted, 2));
    assert!(!free(&substituted, 0));
    let Expr::Lambda(fresh, _, body) = substituted else {
        panic!("expected lambda");
    };
    assert_ne!(fresh, 1);
    assert!(matches!(*body, Expr::Lambda(2, ..)));
}

#[test]
fn substitution_does_not_capture_any_of_many_conflicting_binders() {
    let depth = 48;
    let mut term = Expr::Var(1);
    let replacement = Expr::Tuple((2..=depth + 1).map(Expr::Var).collect());
    for binder in (2..=depth + 1).rev() {
        term = Expr::Lambda(binder, Arc::new(Expr::Sort(Sort::Prop)), Arc::new(term));
    }
    let result = substitute(&term, 1, &replacement);
    let mut body = &result;
    for _ in 0..depth {
        let Expr::Lambda(id, _, rest) = body else {
            panic!("expected a lambda");
        };
        assert!(*id > depth + 1);
        body = rest;
    }
    let Expr::Tuple(values) = body else {
        panic!("expected the replacement tuple");
    };
    assert_eq!(values.len() as u64, depth);
    for (value, id) in values.iter().zip(2..=depth + 1) {
        assert!(matches!(value, Expr::Var(actual) if *actual == id));
    }
    assert!(!free(&result, 1));
}

#[test]
fn substitution_finds_a_fresh_id_in_a_deeply_shared_application() {
    let mut tail = Arc::new(Expr::Var(99));
    for _ in 0..64 {
        tail = Arc::new(Expr::Apply(tail.clone(), tail));
    }
    let lambda = Expr::Lambda(
        2,
        Arc::new(Expr::Sort(Sort::Prop)),
        Arc::new(Expr::Apply(Arc::new(Expr::Var(1)), tail.clone())),
    );
    let Expr::Lambda(fresh, _, body) = substitute(&lambda, 1, &Expr::Var(2)) else {
        panic!("expected substituted lambda");
    };
    assert_eq!(fresh, 100);
    let Expr::Apply(replacement, shared_tail) = body.as_ref() else {
        panic!("expected substituted application");
    };
    assert!(matches!(&**replacement, Expr::Var(2)));
    assert!(Arc::ptr_eq(shared_tail, &tail));
}
