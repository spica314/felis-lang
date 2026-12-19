use super::*;

#[test]
fn lean_whnf_reuses_open_applications_without_conversion() {
    let p = Expr::Global("p".into(), vec![], Arc::new(prop()), None);
    let ty = Arc::new(Expr::Pi(1, Arc::new(prop()), Arc::new(prop())));
    let mut function = Expr::Lambda(1, Arc::new(prop()), shared_var(1));
    for i in 0..40 {
        function = Expr::Global(
            format!("identity{i}"),
            vec![],
            ty.clone(),
            Some(Arc::new(function)),
        );
    }

    let mut kernel = Kernel::for_lean(Arc::default());
    let closed = apply(function.clone(), p);
    assert!(matches!(kernel.whnf(&closed).unwrap(), Expr::Global(..)));
    kernel.budget.remaining = 1;
    assert!(matches!(
        kernel.whnf(&closed.clone()).unwrap(),
        Expr::Global(..)
    ));
    assert_eq!(kernel.budget.remaining, 0);

    let open = apply(function, Expr::Var(2));
    let mut context = KernelContext::from([(2, prop())]);
    kernel.budget.remaining = 100;
    assert!(matches!(
        kernel.whnf_in(&open, &mut context).unwrap(),
        Expr::Var(2)
    ));
    kernel.budget.remaining = 1;
    assert!(matches!(kernel.whnf(&open).unwrap(), Expr::Var(2)));
    assert_eq!(kernel.budget.remaining, 0);
}

#[test]
fn lean_whnf_does_not_cache_open_reductions_that_use_conversion() {
    let proposition = |name: &str| Expr::Global(name.into(), vec![], Arc::new(prop()), None);
    let p = proposition("P");
    let q = proposition("Q");
    let output = Expr::Sort(Sort::Type(Level::number(0)));
    let checked = Expr::Global("checked".into(), vec![], Arc::new(output.clone()), None);
    let body = Expr::Eliminate(Box::new(Elimination {
        family: Box::new(p.clone()),
        parameters: 0,
        equality: false,
        lean_k: Some(vec![(Expr::Var(1), Expr::Var(5))]),
        lean_large_elimination: false,
        constructors: vec![("k".into(), p.clone())],
        motive: Box::new(p.clone()),
        scrutinee: var(1),
        branches: vec![Expr::Tuple(vec![checked])],
    }));
    let tuple_type = Expr::Product(vec![output]);
    let ty = Arc::new(Expr::Pi(
        1,
        Arc::new(p.clone()),
        Arc::new(Expr::Pi(
            5,
            Arc::new(p.clone()),
            Arc::new(tuple_type.clone()),
        )),
    ));
    let mut function = Expr::Lambda(
        1,
        Arc::new(p.clone()),
        Arc::new(Expr::Lambda(5, Arc::new(p.clone()), Arc::new(body))),
    );
    for i in 0..40 {
        function = Expr::Global(
            format!("case{i}"),
            vec![],
            ty.clone(),
            Some(Arc::new(function)),
        );
    }
    let open = apply(apply(function, Expr::Var(2)), Expr::Var(3));
    let projection = Expr::Lambda(4, Arc::new(tuple_type), Arc::new(Expr::Project(var(4), 0)));
    let nested = apply(projection, open);
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut same = KernelContext::from([(2, p.clone()), (3, p.clone())]);
    assert!(matches!(
        kernel.whnf_in(&nested, &mut same).unwrap(),
        Expr::Global(name, ..) if name == "checked"
    ));
    let mut different = KernelContext::from([(2, p), (3, q)]);
    assert!(matches!(
        kernel.whnf_in(&nested, &mut different).unwrap(),
        Expr::Project(..)
    ));
}

#[test]
fn exact_normalization_admission_respects_type_and_value_scopes() {
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.enable_cache_stats();
    assert_eq!(
        kernel.normalization.normalized_application_capacity,
        NORMALIZED_APPLICATION_CAPACITY
    );
    kernel.enable_scoped_normalization_admission();
    assert_eq!(
        kernel.normalization.normalized_application_capacity,
        SCOPED_NORMALIZED_APPLICATION_CAPACITY,
    );

    let body = (100..240).fold(
        Expr::Lambda(20, Arc::new(prop()), shared_var(20)),
        |body, id| Expr::Let(id, Box::new(prop()), Box::new(prop()), Box::new(body)),
    );
    let term = apply(Expr::Lambda(10, Arc::new(prop()), Arc::new(body)), prop());
    let Expr::Apply(function, argument) = &term else {
        unreachable!()
    };
    let mut context = KernelContext::new();
    context.judgment_scope = Some(Arc::new(0));
    assert!(matches!(
        kernel.whnf_in(&term, &mut context).unwrap(),
        Expr::Lambda(..)
    ));

    let key = (
        Arc::as_ptr(function) as usize,
        Arc::as_ptr(argument) as usize,
        0,
    );
    let entry = kernel
        .normalization
        .normalized_applications
        .get_mut(&key)
        .expect("scoped normalization");
    assert!(Arc::ptr_eq(
        entry.judgment_scope.as_ref().unwrap(),
        context.judgment_scope.as_ref().unwrap(),
    ));
    // Exercise the dependency bookkeeping for an admitted result that
    // needed conversion, independently of the long neutral reduction.
    entry.used_conversion = true;
    let initial = kernel.checking_steps_used();
    kernel.whnf_in(&term, &mut context).unwrap();
    assert_eq!(kernel.checking_steps_used() - initial, 1);
    assert!(kernel.normalization.whnf_used_conversion);
    assert_eq!(
        kernel
            .diagnostics
            .cache_stats
            .as_ref()
            .unwrap()
            .stats
            .scoped_normalization_hits,
        1
    );

    let mut other_value = context.clone();
    other_value.let_scope = 12;
    let mut other_type = context.clone();
    other_type.insert(3, prop());
    other_type.judgment_scope = Some(Arc::new(0));
    for other in [&mut other_type, &mut other_value] {
        kernel.normalization.whnf_used_conversion = false;
        kernel.whnf_in(&term, other).unwrap();
        assert!(!kernel.normalization.whnf_used_conversion);
    }
    assert_eq!(
        kernel
            .diagnostics
            .cache_stats
            .as_ref()
            .unwrap()
            .stats
            .scoped_normalization_hits,
        1
    );
}

#[test]
fn lean_eliminator_branch_chain_uses_one_normalization_frame() {
    let universe = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let family = Arc::new(Expr::Global(
        "Family".into(),
        vec![],
        universe.clone(),
        None,
    ));
    let constructor = Expr::Global("Family.mk".into(), vec![], family.clone(), None);
    let mut term = prop();
    let length = 1024;
    for index in 0..length {
        let continuation = Expr::Global(
            format!("branch{index}"),
            vec![],
            universe.clone(),
            Some(Arc::new(term)),
        );
        term = Expr::Eliminate(Box::new(Elimination {
            family: Box::new(family.as_ref().clone()),
            parameters: 0,
            equality: false,
            lean_k: None,
            lean_large_elimination: false,
            constructors: vec![("Family.mk".into(), family.as_ref().clone())],
            motive: Box::new(prop()),
            scrutinee: Box::new(constructor.clone()),
            branches: vec![continuation],
        }));
    }
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.normalization.whnf_depth = 8;
    let result = kernel.whnf(&term).unwrap();
    assert!(matches!(result, Expr::Sort(sort) if sort.is_prop()));
    assert!(kernel.checking_steps_used() < 5 * length);
}

#[test]
fn small_lean_theorems_without_outer_binders_retain_more_normal_forms() {
    let bound = SMALL_LEAN_THEOREM_OCCURRENCES;
    let forall = Expr::Pi(1, Arc::new(prop()), Arc::new(prop()));
    for (size, ty, expected) in [
        (
            Some(bound),
            prop(),
            CLOSED_THEOREM_NORMALIZED_APPLICATION_CAPACITY,
        ),
        (Some(bound + 1), prop(), NORMALIZED_APPLICATION_CAPACITY),
        (Some(bound), forall, NORMALIZED_APPLICATION_CAPACITY),
        (None, prop(), NORMALIZED_APPLICATION_CAPACITY),
    ] {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.configure_lean_theorem_normalization(size, &ty);
        assert_eq!(
            kernel.normalization.normalized_application_capacity,
            expected
        );
    }
}

#[test]
fn lean_whnf_cache_admits_new_results_after_reaching_capacity() {
    let p = Expr::Global("p".into(), vec![], Arc::new(prop()), None);
    let ty = Arc::new(Expr::Pi(1, Arc::new(prop()), Arc::new(prop())));
    let mut function = Expr::Lambda(1, Arc::new(prop()), shared_var(1));
    for i in 0..40 {
        function = Expr::Global(
            format!("identity{i}"),
            vec![],
            ty.clone(),
            Some(Arc::new(function)),
        );
    }

    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.enable_cache_stats();
    let oldest = apply(function.clone(), p.clone());
    kernel.whnf(&oldest).unwrap();
    let mut newest = oldest.clone();
    for _ in 0..NORMALIZED_APPLICATION_CAPACITY {
        newest = apply(function.clone(), p.clone());
        kernel.whnf(&newest).unwrap();
    }

    assert_eq!(
        kernel.normalization.normalized_applications.len(),
        NORMALIZED_APPLICATION_CAPACITY
    );
    let storage = kernel.cache_stats().unwrap().normalization_storage;
    assert_eq!(
        storage.application_capacity,
        NORMALIZED_APPLICATION_CAPACITY
    );
    assert_eq!(storage.application_entries, NORMALIZED_APPLICATION_CAPACITY);
    assert_eq!(storage.application_evictions, 1);
    kernel.budget.remaining = 1;
    assert!(matches!(kernel.whnf(&newest).unwrap(), Expr::Global(..)));
    kernel.budget.remaining = 1;
    assert_eq!(
        kernel.whnf(&oldest).unwrap_err(),
        "logical checking resource limit: incomplete"
    );
}

#[test]
fn fix_normalization_reuses_only_completed_unfolding() {
    let ty = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let function = Expr::Fix(
        1,
        Arc::new(Expr::Pi(2, ty.clone(), ty.clone())),
        Arc::new(Expr::Lambda(2, ty.clone(), shared_var(2))),
    );
    let alias = |result| {
        (0..180).fold(result, |body, id| {
            Expr::Global(
                format!("alias{id}"),
                vec![],
                ty.clone(),
                Some(Arc::new(body)),
            )
        })
    };
    let mut kernel = Kernel::new();
    kernel.enable_cache_stats();
    kernel.normalization.fix_normalization =
        FixNormalization::Active(Box::new(ShapeConversions::new()));
    kernel.normalization.whnf_used_conversion = true;
    let neutral = apply(function.clone(), alias(Expr::Var(7)));
    assert!(matches!(kernel.whnf(&neutral).unwrap(), Expr::Apply(..)));
    assert_eq!(kernel.cache_stats().unwrap().fix_normalization_entries, 0);
    assert!(kernel.normalization.whnf_used_conversion);

    let constructor = Expr::Global("constructor".into(), vec![], ty.clone(), None);
    let argument = alias(constructor);
    let expensive = apply(function.clone(), argument.clone());
    kernel.set_checking_budget(3);
    assert_eq!(kernel.whnf(&expensive).unwrap_err(), CHECKING_STEP_LIMIT);
    assert_eq!(kernel.cache_stats().unwrap().fix_normalization_entries, 0);
    assert!(kernel.normalization.whnf_used_conversion);

    kernel.set_checking_budget(512);
    assert!(
        matches!(kernel.whnf(&expensive).unwrap(), Expr::Global(name, ..) if name == "constructor")
    );
    let stats = kernel.cache_stats().unwrap();
    assert_eq!(stats.fix_normalization_entries, 1);
    assert_eq!(stats.fix_normalization_hits, 0);

    let invalid = Expr::Fix(
        20,
        Arc::new(Expr::Pi(21, ty.clone(), ty.clone())),
        Arc::new(Expr::Lambda(
            21,
            ty.clone(),
            Arc::new(apply(Expr::Var(20), Expr::Var(21))),
        )),
    );
    kernel.set_checking_budget(512);
    assert!(kernel.whnf(&apply(invalid, argument.clone())).is_err());
    assert_eq!(kernel.cache_stats().unwrap().fix_normalization_entries, 1);

    let independently_wrapped = apply(function, argument);
    kernel.set_checking_budget(8);
    assert!(
        matches!(kernel.whnf(&independently_wrapped).unwrap(), Expr::Global(name, ..) if name == "constructor")
    );
    assert_eq!(kernel.cache_stats().unwrap().fix_normalization_hits, 1);
    assert!(kernel.normalization.whnf_used_conversion);
}

#[test]
fn lean_structural_guard_worklist_reduces_deep_constructor_chains() {
    std::thread::Builder::new()
        .stack_size(64 * 1024 * 1024)
        .spawn(check_lean_structural_guard_chain)
        .unwrap()
        .join()
        .unwrap();
}

fn check_lean_structural_guard_chain() {
    let ty = Arc::new(Expr::Sort(Sort::Type(Level::number(0))));
    let fix = Expr::Fix(
        20,
        Arc::new(Expr::Pi(21, ty.clone(), ty.clone())),
        Arc::new(Expr::Lambda(21, ty.clone(), shared_var(21))),
    );
    let constructor = Expr::Global("constructor".into(), vec![], ty, None);
    let nested = (0..1_024).fold(constructor, |argument, _| apply(fix.clone(), argument));

    let mut ordinary = Kernel::for_lean(Arc::default());
    ordinary.normalization.whnf_depth = 128;
    let error = ordinary.whnf(&nested).unwrap_err();
    assert!(ordinary.can_retry_structural_guards(&error));

    let mut worklist = Kernel::for_lean(Arc::default());
    worklist.retry_lean_structural_guards(None);
    assert!(matches!(
        worklist.whnf(&nested).unwrap(),
        Expr::Global(name, ..) if name == "constructor"
    ));
    assert_eq!(worklist.normalization.whnf_depth, 640);

    let neutral = apply(fix, Expr::Var(99));
    assert!(matches!(
        worklist.whnf(&neutral).unwrap(),
        Expr::Apply(function, argument)
            if matches!(function.as_ref(), Expr::Fix(..))
                && matches!(argument.as_ref(), Expr::Var(99))
    ));
}

#[test]
fn inner_fix_memo_respects_conversion_scope_in_the_guard() {
    let proposition = |name: &str| Expr::Global(name.into(), vec![], Arc::new(prop()), None);
    let p = proposition("P");
    let q = proposition("Q");
    let argument_type = Arc::new(Expr::Sort(Sort::Type(Level::number(0))));
    let checked = Expr::Global("checked".into(), vec![], argument_type.clone(), None);
    let elimination = Expr::Eliminate(Box::new(Elimination {
        family: Box::new(p.clone()),
        parameters: 0,
        equality: false,
        lean_k: Some(vec![(Expr::Var(1), Expr::Var(5))]),
        lean_large_elimination: false,
        constructors: vec![("k".into(), p.clone())],
        motive: Box::new(p.clone()),
        scrutinee: var(1),
        branches: vec![checked],
    }));
    let p_type = Arc::new(p.clone());
    let case_type = Arc::new(Expr::Pi(
        1,
        p_type.clone(),
        Arc::new(Expr::Pi(5, p_type.clone(), argument_type.clone())),
    ));
    let mut case = Expr::Lambda(
        1,
        p_type.clone(),
        Arc::new(Expr::Lambda(5, p_type, Arc::new(elimination))),
    );
    for i in 0..180 {
        case = Expr::Global(
            format!("case{i}"),
            vec![],
            case_type.clone(),
            Some(Arc::new(case)),
        );
    }
    let guard = apply(apply(case, Expr::Var(2)), Expr::Var(3));
    let fix = Expr::Fix(
        20,
        Arc::new(Expr::Pi(21, argument_type.clone(), argument_type.clone())),
        Arc::new(Expr::Lambda(21, argument_type, shared_var(21))),
    );
    let application = apply(fix.clone(), guard.clone());

    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.enable_cache_stats();
    kernel.configure_lean_declaration(Some(195_841_437), true);
    kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::DeepSharedOrdinary);
    kernel.budget.remaining -= FIX_NORMALIZATION_START_STEPS;
    let mut same = KernelContext::from([(2, p.clone()), (3, p.clone())]);
    assert!(matches!(
        kernel.whnf_inner_fix(&application, &fix, vec![&guard], &mut same).unwrap(),
        Some(Expr::Global(name, ..)) if name == "checked"
    ));
    assert!(matches!(
        &kernel.normalization.fix_normalization,
        FixNormalization::Active(cache) if cache.lookup_only_normalization_enabled(),
    ));
    assert_eq!(kernel.cache_stats().unwrap().fix_normalization_entries, 1);
    assert!(kernel.normalization.whnf_used_conversion);

    kernel.normalization.whnf_used_conversion = false;
    assert!(matches!(
        kernel.whnf_inner_fix(&application, &fix, vec![&guard], &mut same).unwrap(),
        Some(Expr::Global(name, ..)) if name == "checked"
    ));
    assert_eq!(kernel.cache_stats().unwrap().fix_normalization_hits, 1);
    assert!(kernel.normalization.whnf_used_conversion);

    let mut different = KernelContext::from([(2, p), (3, q)]);
    assert_eq!(same.let_scope, different.let_scope);
    assert!(
        kernel
            .whnf_inner_fix(&application, &fix, vec![&guard], &mut different)
            .unwrap()
            .is_none()
    );
    assert_eq!(kernel.cache_stats().unwrap().fix_normalization_hits, 1);
}

#[test]
fn fixpoint_unfolding_reuses_the_normalized_major_argument() {
    let ty = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let mut argument = Expr::Global("constructor".into(), vec![], ty.clone(), None);
    for index in 0..60 {
        argument = Expr::Global(
            format!("constructorAlias{index}"),
            vec![],
            ty.clone(),
            Some(Arc::new(argument)),
        );
    }
    let body = Expr::Lambda(2, Arc::new(ty.as_ref().clone()), shared_var(2));
    let signature = Expr::Pi(
        2,
        Arc::new(ty.as_ref().clone()),
        Arc::new(ty.as_ref().clone()),
    );
    let function = Expr::Fix(1, Arc::new(signature), Arc::new(body));
    let mut kernel = Kernel::new();
    kernel.set_checking_budget(80);
    let result = kernel.whnf(&apply(function, argument)).unwrap();
    assert!(matches!(result, Expr::Global(name, ..) if name == "constructor"));
}

#[test]
fn long_whnf_spine_skips_only_neutral_heads_and_preserves_limits() {
    let ty = Expr::Sort(Sort::Lean(Level::number(1)));
    let result = Expr::Sort(Sort::Lean(Level::number(2)));
    let prefix = |head| (0..8).fold(head, |term, _| apply(term, ty.clone()));
    let callable = (1..=8).rev().fold(result.clone(), |body, id| {
        Expr::Lambda(id, Arc::new(ty.clone()), Arc::new(body))
    });
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut context = KernelContext::new();
    assert!(matches!(
        kernel
            .whnf_in(&prefix(Expr::Var(11)), &mut context)
            .unwrap(),
        Expr::Apply(..)
    ));
    let opaque = Expr::Global("opaque".into(), vec![], Arc::new(ty.clone()), None);
    let term = prefix(opaque);
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.normalization.whnf_depth = 8;
    assert_eq!(kernel.whnf(&term).unwrap_err(), WHNF_DEPTH_LIMIT);
    kernel.normalization.whnf_depth = 9;
    assert!(matches!(kernel.whnf(&term).unwrap(), Expr::Apply(..)));
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.budget.remaining = 8;
    assert_eq!(kernel.whnf(&term).unwrap_err(), CHECKING_STEP_LIMIT);
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.budget.remaining = 9;
    assert!(matches!(kernel.whnf(&term).unwrap(), Expr::Apply(..)));
    assert_eq!(kernel.budget.remaining, 0);

    let projection = Arc::new(Projection {
        family: "Structure".into(),
        constructor: "Structure.mk".into(),
        universes: vec![],
        parameters: 0,
        fields: 8,
        proof_only: false,
        constructor_type: ty.clone(),
    });
    let constructor = Expr::Global(
        projection.constructor.clone(),
        vec![],
        Arc::new(ty.clone()),
        None,
    );
    let structure = prefix(constructor);
    let projected = Expr::LeanProject(Box::new(structure), 7, projection);
    let mut kernel = Kernel::for_lean(Arc::default());
    let normalized = kernel.whnf(&projected).unwrap();
    assert!(SyntaxComparison::new(32, None).equal(&normalized, &ty));

    let mut kernel = Kernel::for_lean(Arc::default());
    context
        .local_definitions
        .insert(12, Arc::new(callable.clone()));
    let normalized = kernel
        .whnf_in(&prefix(Expr::Var(12)), &mut context)
        .unwrap();
    assert!(SyntaxComparison::new(32, None).equal(&normalized, &result));

    let transparent = Expr::Global(
        "transparent".into(),
        vec![],
        Arc::new(ty.clone()),
        Some(Arc::new(callable)),
    );
    let normalized = kernel.whnf(&prefix(transparent)).unwrap();
    assert!(SyntaxComparison::new(32, None).equal(&normalized, &result));
}

#[test]
fn transparent_application_normalization_scans_each_left_edge_once() {
    for width in [32, 64, 128] {
        let mut kernel = Kernel::for_lean(Arc::default());
        let domain = Arc::new(prop());
        let mut body = prop();
        for binder in 0..width {
            body = Expr::Lambda(binder, domain.clone(), Arc::new(body));
        }
        for _ in 0..width {
            body = apply(body, Expr::Var(width + 1));
        }

        let result = kernel.whnf(&body).unwrap();
        assert!(matches!(result, Expr::Sort(Sort::Prop)));
        let width = width as usize;
        assert_eq!(kernel.diagnostics.neutral_spine_visits, width);
        assert_eq!(kernel.checking_steps_used(), 2 * width + 1);
    }
}

#[test]
fn beta_reduction_keeps_the_shared_application_argument() {
    let body = Arc::new(apply(Expr::Var(9), Expr::Var(1)));
    let lambda = Arc::new(Expr::Lambda(1, Arc::new(prop()), body));
    let argument = shared_var(2);
    let term = Expr::Apply(lambda, argument.clone());
    let mut kernel = Kernel::for_lean(Arc::default());
    for absent in [None, Some(AbsentVariables::default())] {
        kernel.normalization.absent_in_beta_bodies = absent;
        let result = kernel.whnf(&term).unwrap();
        let Expr::Apply(_, replacement) = result else {
            panic!("normal application");
        };
        assert!(Arc::ptr_eq(&replacement, &argument));
    }
}

#[test]
fn structural_two_branch_selection_agrees_with_checked_reduction() {
    let ty_sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let family = Expr::Global("Choice".into(), vec![], ty_sort.clone(), None);
    let field_ty = Expr::Global("Field".into(), vec![], ty_sort, None);
    let ty = Expr::Pi(11, Arc::new(field_ty.clone()), Arc::new(family.clone()));
    let element = Expr::Global("element".into(), vec![], Arc::new(field_ty.clone()), None);
    let left = Expr::Global("left".into(), vec![], Arc::new(ty.clone()), None);
    let right = Expr::Global("right".into(), vec![], Arc::new(ty.clone()), None);
    let identity = Expr::Lambda(10, Arc::new(field_ty.clone()), shared_var(10));
    let constant = Expr::Lambda(10, Arc::new(field_ty.clone()), shared_var(42));
    let build = |right_minor| {
        let mut value = Expr::Eliminate(Box::new(Elimination {
            family: Box::new(family.clone()),
            parameters: 0,
            equality: false,
            lean_k: None,
            lean_large_elimination: true,
            constructors: vec![("left".into(), ty.clone()), ("right".into(), ty.clone())],
            motive: var(1),
            scrutinee: var(4),
            branches: vec![Expr::Var(2), Expr::Var(right_minor)],
        }));
        for binder in (1..=4).rev() {
            value = Expr::Lambda(binder, Arc::new(prop()), Arc::new(value));
        }
        Expr::Global(
            "select".into(),
            vec![],
            Arc::new(prop()),
            Some(Arc::new(value)),
        )
    };
    let applied = |constructor, right_minor| {
        let term = apply(
            apply(apply(build(right_minor), prop()), constant.clone()),
            identity.clone(),
        );
        apply(term, apply(constructor, element.clone()))
    };
    for (input, expected_field, expected_selections) in [
        (applied(left, 3), false, 1),
        (applied(right.clone(), 3), true, 1),
        (applied(right, 2), false, 0),
    ] {
        let mut ordinary = Kernel::for_lean(Arc::default());
        let expected = ordinary.whnf(&input).unwrap();
        let mut selected = Kernel::for_lean(Arc::default());
        selected.policy.reduce_two_branch_recursors = true;
        let result = selected.whnf(&input).unwrap();
        assert!(SyntaxComparison::new(64, None).equal(&expected, &result));
        assert_eq!(
            matches!(result, Expr::Global(ref name, ..) if name == "element"),
            expected_field
        );
        let recognized = TwoBranchRecursor::from_application(&input).is_some();
        assert_eq!(recognized, expected_selections != 0);
    }
    let neutral = apply(
        apply(apply(apply(build(3), prop()), constant), identity),
        Expr::Var(30),
    );
    let mut ordinary = Kernel::for_lean(Arc::default());
    let expected = ordinary.whnf(&neutral).unwrap();
    let mut selected = Kernel::for_lean(Arc::default());
    selected.policy.reduce_two_branch_recursors = true;
    let result = selected.whnf(&neutral).unwrap();
    assert!(matches!(result, Expr::Eliminate(..)));
    assert!(SyntaxComparison::new(128, None).equal(&expected, &result));
}
