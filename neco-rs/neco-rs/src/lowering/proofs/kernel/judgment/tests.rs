use super::super::tests::shared_var;
use super::super::*;
use super::*;

#[test]
fn lean_reuses_successful_closed_conversions_across_allocations() {
    let sort = Expr::Sort(Sort::Lean(Level::number(1)));
    let ty = Arc::new(Expr::Global("A".into(), vec![], Arc::new(sort), None));
    let value = Expr::Global("value".into(), vec![], ty.clone(), None);
    let alias = Expr::Global(
        "alias".into(),
        vec![],
        ty.clone(),
        Some(Arc::new(value.clone())),
    );
    let function_type = Arc::new(Expr::Pi(
        1,
        Arc::new(ty.as_ref().clone()),
        Arc::new(ty.as_ref().clone()),
    ));
    let mut function = Expr::Lambda(1, Arc::new(ty.as_ref().clone()), shared_var(1));
    for i in 0..160 {
        function = Expr::Global(
            format!("identity{i}"),
            vec![],
            function_type.clone(),
            Some(Arc::new(function)),
        );
    }
    let call = |arg| apply(function.clone(), arg);
    let mut kernel = Kernel::for_lean(Arc::default());
    assert!(kernel.equal(&alias, &call(value.clone())).unwrap());
    assert_eq!(kernel.conversion.closed_conversions.len(), 1);
    kernel.budget.remaining = 1;
    assert!(kernel.equal(&call(value), &alias).unwrap());

    let different = Expr::Global("different".into(), vec![], ty, None);
    kernel.budget.remaining = 1000;
    assert!(!kernel.equal(&alias, &call(different)).unwrap());
    assert_eq!(kernel.conversion.closed_conversions.len(), 1);
}

#[test]
fn lean_reuses_open_application_conversions_under_the_same_types() {
    let ty = Expr::Global(
        "A".into(),
        vec![],
        Arc::new(Expr::Sort(Sort::Lean(Level::number(1)))),
        None,
    );
    let function_type = Arc::new(Expr::Pi(1, Arc::new(ty.clone()), Arc::new(ty.clone())));
    let mut identity = Expr::Lambda(1, Arc::new(ty.clone()), shared_var(1));
    let fast = Expr::Global(
        "identity".into(),
        vec![],
        function_type.clone(),
        Some(Arc::new(identity.clone())),
    );
    for i in 0..160 {
        identity = Expr::Global(
            format!("identityAlias{i}"),
            vec![],
            function_type.clone(),
            Some(Arc::new(identity)),
        );
    }
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut context = KernelContext::from([(10, ty.clone())]);
    let slow_call = || apply(identity.clone(), Expr::Var(10));
    let fast_call = || apply(fast.clone(), Expr::Var(10));
    assert!(
        kernel
            .equal_in(&slow_call(), &fast_call(), &mut context)
            .unwrap()
    );
    assert_eq!(kernel.conversion.scoped_conversions.len(), 1);

    context.insert(11, ty);
    kernel.budget.remaining = 128;
    assert!(
        kernel
            .equal_in(&fast_call(), &slow_call(), &mut context)
            .unwrap()
    );
    assert_eq!(kernel.budget.remaining, 127);
}

#[test]
fn open_conversion_keys_include_types_of_transitive_dependencies() {
    let head = Expr::Global(
        "family".into(),
        vec![],
        Arc::new(Expr::Sort(Sort::Lean(Level::number(1)))),
        None,
    );
    let left = apply(head.clone(), Expr::Var(1));
    let right = apply(head, Expr::Var(2));
    let mut context = KernelContext::from([
        (1, Expr::Var(3)),
        (2, Expr::Var(3)),
        (3, Expr::Sort(Sort::Lean(Level::number(0)))),
    ]);
    let proof_key = ScopedConversion::new(&left, &right, &context).unwrap();
    context.insert(3, Expr::Sort(Sort::Lean(Level::number(1))));
    let data_key = ScopedConversion::new(&left, &right, &context).unwrap();
    assert!(proof_key != data_key);
    context.remove(&3);
    assert!(ScopedConversion::new(&left, &right, &context).is_none());
}

#[test]
fn exhausted_scans_only_skip_known_insufficient_allowances() {
    fn tree(depth: usize, id: u64) -> Expr {
        if depth == 0 {
            Expr::Var(id)
        } else {
            apply(tree(depth - 1, id), tree(depth - 1, id))
        }
    }

    let term = tree(8, 4);
    let unrelated = tree(8, 5);
    let mut memo = ExhaustedScans::default();
    let mut run = |term: &Expr, allowance| {
        let mut locals = LocalRenaming::default();
        let mut scan = JudgmentScan::new(allowance);
        let encoded = memo.scan(term, &mut locals, &mut scan).is_some();
        (encoded, scan.reused_exhaustions, allowance - scan.remaining)
    };
    assert_eq!(run(&term, 300), (false, 0, 300));
    assert_eq!(run(&term.clone(), 256), (false, 1, 256));
    assert_eq!(run(&unrelated, 256), (false, 0, 256));
    assert_eq!(run(&term, 400), (false, 0, 400));
    assert_eq!(run(&term, 400), (false, 1, 400));
    assert_eq!(run(&term, 512), (true, 0, 511));
}

#[test]
fn deep_judgment_walk_restores_shadowed_binder_indices() {
    let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(0))));
    let outer_variable = Arc::new(Expr::Var(1));
    let mut nested = Expr::Pi(1, outer_variable.clone(), outer_variable.clone());
    for binder in (2..=21).rev() {
        nested = Expr::Pi(binder, sort.clone(), Arc::new(nested));
    }
    let term = Expr::Pi(
        1,
        sort,
        Arc::new(Expr::Apply(Arc::new(nested), outer_variable)),
    );
    let mut renaming = LocalRenaming::default();
    let nodes = CallNode::encode(&term, &mut 128, LocalNames::Renamed(&mut renaming))
        .expect("the binder telescope fits the syntax scan");
    let bound_indices: Vec<_> = nodes
        .into_iter()
        .filter_map(|node| match node {
            CallNode::Bound(index) => Some(index),
            _ => None,
        })
        .collect();
    assert_eq!(bound_indices, [20, 0, 0]);
    assert!(renaming.original_ids.is_empty());
}

#[test]
fn scoped_judgments_compress_shared_applications() {
    fn shared_tree(leaf: Expr, depth: usize) -> Expr {
        let mut tree = Arc::new(leaf);
        for _ in 0..depth {
            tree = Arc::new(Expr::Apply(tree.clone(), tree));
        }
        tree.as_ref().clone()
    }

    fn unshared_tree(leaf: &Expr, depth: usize) -> Expr {
        if depth == 0 {
            leaf.clone()
        } else {
            apply(
                unshared_tree(leaf, depth - 1),
                unshared_tree(leaf, depth - 1),
            )
        }
    }

    let prop = Expr::Sort(Sort::Lean(Level::number(0)));
    let data = Expr::Sort(Sort::Lean(Level::number(1)));
    let context = KernelContext::new();
    let encode = |term: &Expr| ScopedJudgment::new(term, &prop, &context, JUDGMENT_KEY_VISITS);
    let (key, nodes) = encode(&shared_tree(prop.clone(), 14)).unwrap();
    let (same, _) = encode(&shared_tree(prop.clone(), 14)).unwrap();
    let (different, _) = encode(&shared_tree(data, 14)).unwrap();
    assert!(nodes < 100);
    assert!(key == same);
    assert!(key != different);

    let shared_term = shared_tree(prop.clone(), 7);
    let unshared_term = unshared_tree(&prop, 7);
    let (shared, shared_nodes) = encode(&shared_term).unwrap();
    let (unshared, unshared_nodes) = encode(&unshared_term).unwrap();
    assert_eq!(
        judgment_signature(&shared_term, &prop),
        judgment_signature(&unshared_term, &prop),
    );
    assert_eq!(shared_nodes, unshared_nodes);
    assert!(shared == unshared);
    assert!(shared.matches(&unshared_term, &prop, &context, &mut 4096));
    assert!(unshared.matches(&shared_term, &prop, &context, &mut 4096));
    assert!(!shared.matches(&shared_term, &prop, &context, &mut 1));

    // The same large argument fills the bounded argument sample.
    // Distinct application heads must still filter independently.
    let global = |name: &str| Expr::Global(name.into(), Vec::new(), Arc::new(prop.clone()), None);
    let argument = shared_tree(prop.clone(), 10);
    assert_ne!(
        judgment_signature(&apply(global("lean:123"), argument.clone()), &prop),
        judgment_signature(&apply(global("lean:456"), argument), &prop),
    );

    let broad = unshared_tree(&prop, 12);
    assert!(encode(&broad).is_none());
    assert!(ScopedJudgment::new(&broad, &prop, &context, LARGE_JUDGMENT_KEY_VISITS).is_some());

    let mut adaptive = JudgmentKeySearch {
        exhausted: ExhaustedScans::default(),
        visit_limit: JUDGMENT_KEY_VISITS,
        failed_at_limit: Some(0),
        activity: Some(Box::default()),
    };
    let unsupported = Expr::Product(Vec::new());
    for _ in 0..16 {
        assert!(
            adaptive
                .find(JudgmentKind::Conversion, &unsupported, &prop, &context)
                .is_none()
        );
    }
    assert_eq!(adaptive.failed_at_limit, Some(0));
    for _ in 0..15 {
        assert!(
            adaptive
                .find(JudgmentKind::Conversion, &broad, &prop, &context)
                .is_none()
        );
    }
    assert_eq!(adaptive.visit_limit, JUDGMENT_KEY_VISITS);
    assert!(
        adaptive
            .find(JudgmentKind::Conversion, &broad, &prop, &context)
            .is_none()
    );
    assert_eq!(adaptive.visit_limit, LARGE_JUDGMENT_KEY_VISITS);
    assert!(
        adaptive
            .find(JudgmentKind::Conversion, &broad, &prop, &context)
            .is_some()
    );
    let activity = adaptive.activity_mut(JudgmentKind::Conversion).unwrap();
    assert_eq!(activity.attempts, 33);
    assert_eq!(activity.encoded, 1);
    assert_eq!(activity.exhausted, 16);
}

#[test]
fn lean_binder_comparison_does_not_capture_values_from_an_outer_binding() {
    let domain = Expr::Sort(Sort::Lean(Level::number(0)));
    let mut context = KernelContext::from([(1, domain.clone()), (2, domain.clone())]);
    context.local_definitions.insert(2, Arc::new(Expr::Var(1)));
    let mut kernel = Kernel::for_lean(Arc::default());

    // The left body refers to the outer proposition through a local
    // definition. The right body refers to the binder being compared.
    assert!(
        !kernel
            .equal_under_binder(1, &domain, &Expr::Var(2), 1, &Expr::Var(1), &mut context)
            .unwrap()
    );
    assert!(matches!(context.get(&1), Some(Expr::Sort(Sort::Lean(_)))));
    assert!(matches!(
        kernel.whnf_in(&Expr::Var(2), &mut context).unwrap(),
        Expr::Var(1)
    ));
}

#[test]
fn lean_argument_prefix_reuses_only_proved_equalities_in_the_same_scope() {
    let sort = Expr::Sort(Sort::Lean(Level::number(1)));
    let ty = Arc::new(sort.clone());
    let global = |name: &str| Expr::Global(name.into(), vec![], ty.clone(), None);
    let left_argument = global("left");
    let mut right_argument = left_argument.clone();
    for i in 0..160 {
        right_argument = Expr::Global(
            format!("argumentAlias{i}"),
            vec![],
            ty.clone(),
            Some(Arc::new(right_argument)),
        );
    }
    let function = Expr::Global(
        "binary".into(),
        vec![],
        Arc::new(Expr::Pi(
            1,
            Arc::new(sort.clone()),
            Arc::new(Expr::Pi(2, Arc::new(sort.clone()), Arc::new(sort.clone()))),
        )),
        None,
    );
    let left = apply(apply(function.clone(), left_argument), global("otherLeft"));
    let right = apply(apply(function, right_argument), global("otherRight"));
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut context = KernelContext::new();
    kernel.enable_cache_stats();

    assert_eq!(
        kernel.equal_neutral_applications(&left, &right, &mut context),
        Ok(Some(false))
    );
    assert_eq!(kernel.conversion.checked_argument_prefixes.len(), 1);
    assert_eq!(
        kernel.equal_neutral_applications(&right, &left, &mut context),
        Ok(Some(false))
    );
    let stats = kernel.cache_stats().unwrap();
    assert_eq!(stats.argument_prefix_hits, 1);
    assert_eq!(stats.arguments_reused, 1);

    context.insert(10, sort);
    assert_eq!(
        kernel.equal_neutral_applications(&left, &right, &mut context),
        Ok(Some(false))
    );
    assert_eq!(kernel.cache_stats().unwrap().argument_prefix_hits, 1);
}

#[test]
fn scoped_judgments_do_not_reuse_applications_across_binders() {
    let sort = Expr::Sort(Sort::Lean(Level::number(0)));
    let shared = Arc::new(apply(Expr::Var(1), Expr::Var(2)));
    let under = |binder| {
        Expr::Lambda(
            binder,
            Arc::new(sort.clone()),
            Arc::new(Expr::Apply(Arc::new(Expr::Var(3)), shared.clone())),
        )
    };
    let same_binding = apply(under(1), under(1));
    let different_binding = apply(under(1), under(2));
    let context = KernelContext::from([(1, sort.clone()), (2, sort.clone()), (3, sort.clone())]);
    let (same, _) =
        ScopedJudgment::new(&same_binding, &sort, &context, JUDGMENT_KEY_VISITS).unwrap();
    let (different, _) =
        ScopedJudgment::new(&different_binding, &sort, &context, JUDGMENT_KEY_VISITS).unwrap();
    assert!(same != different);
    assert!(same.matches(&same_binding, &sort, &context, &mut 4096));
    assert!(!same.matches(&different_binding, &sort, &context, &mut 4096));
}

#[test]
fn scoped_conversion_does_not_rename_away_local_values() {
    let sort = Expr::Sort(Sort::Lean(Level::number(1)));
    let ty = Expr::Global("lean:70".into(), vec![], Arc::new(sort), None);
    let f = Expr::Global(
        "lean:71".into(),
        vec![],
        Arc::new(Expr::Pi(20, Arc::new(ty.clone()), Arc::new(ty.clone()))),
        None,
    );
    let wrap = |id| (0..160).fold(Expr::Var(id), |value, _| apply(f.clone(), value));
    let mut context =
        KernelContext::from([(1, ty.clone()), (2, ty.clone()), (3, ty.clone()), (4, ty)]);
    // The outer local definition refers to local 1 only through local 3.
    context.local_definitions.insert(3, Arc::new(Expr::Var(1)));
    context.local_definitions.insert(4, Arc::new(Expr::Var(3)));
    context.let_scope = 1;

    let from_definition = wrap(4);
    let same_value = wrap(1);
    let different_value = wrap(2);
    for composed in [false, true] {
        let mut kernel = Kernel::for_lean(Arc::default());
        if composed {
            kernel.configure_lean_declaration(Some(LARGE_JUDGMENT_PROOF_OCCURRENCES + 1), true);
        } else {
            kernel.enable_checked_term_cache();
        }
        assert!(
            kernel
                .equal_in(&from_definition, &same_value, &mut context)
                .unwrap()
        );
        if let Some(memo) = &kernel.conversion.canonical_judgments {
            assert!(memo.observed(
                JudgmentKind::Conversion,
                judgment_signature(&from_definition, &same_value)
            ));
        } else {
            assert!(
                !kernel
                    .conversion
                    .checked_terms
                    .as_ref()
                    .unwrap()
                    .conversions
                    .is_empty()
            );
        }
        assert!(
            !kernel
                .equal_in(&from_definition, &different_value, &mut context)
                .unwrap()
        );
    }
}

#[test]
fn scoped_keys_preserve_binder_structure_and_free_domains() {
    let term = |outer, inner, reference| {
        Expr::Lambda(
            outer,
            Arc::new(Expr::Var(90)),
            Arc::new(Expr::Lambda(
                inner,
                Arc::new(Expr::Var(outer)),
                Arc::new(Expr::Var(reference)),
            )),
        )
    };
    let context = KernelContext::from([(90, Expr::Sort(Sort::Lean(Level::number(1))))]);
    // The outer binder may shadow a free variable from its own domain.
    let original = term(90, 91, 91);
    let renamed = term(92, 93, 93);
    let other_binding = term(92, 93, 92);
    let key = ScopedConversion::new(&original, &original, &context).unwrap();
    assert!(Some(&key) == ScopedConversion::new(&renamed, &original, &context).as_ref());
    assert!(Some(&key) != ScopedConversion::new(&renamed, &other_binding, &context).as_ref());
    assert!(ScopedConversion::new(&original, &renamed, &KernelContext::new()).is_none());

    let sort = |level| Expr::Sort(Sort::Lean(Level::number(level)));
    let dependent = KernelContext::from([(90, Expr::Var(94)), (94, sort(0))]);
    let renamed_context = KernelContext::from([(90, Expr::Var(95)), (95, sort(0))]);
    let changed = KernelContext::from([(90, Expr::Var(95)), (95, sort(1))]);
    let missing = KernelContext::from([(90, Expr::Var(95))]);
    let mut other_let_scope = renamed_context.clone();
    other_let_scope.let_scope = 1;
    let (key, _) = ScopedJudgment::new(&original, &original, &dependent, 4096).unwrap();
    assert!(key.matches(&renamed, &original, &renamed_context, &mut 4096));
    assert!(!key.matches(&renamed, &original, &changed, &mut 4096));
    assert!(!key.matches(&renamed, &original, &missing, &mut 4096));
    assert!(!key.matches(&renamed, &original, &other_let_scope, &mut 4096));
}

#[test]
fn large_proof_checks_reuse_only_the_same_scoped_typing_judgment() {
    let sort = Expr::Sort(Sort::Lean(Level::number(1)));
    let mut function_type = Expr::Pi(
        1,
        Arc::new(sort.clone()),
        Arc::new(Expr::Pi(2, shared_var(1), shared_var(1))),
    );
    let function_sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(2))));
    for index in 0..160 {
        function_type = Expr::Global(
            format!("dependentTypeAlias{index}"),
            vec![],
            function_sort.clone(),
            Some(Arc::new(function_type)),
        );
    }
    let function_type = Arc::new(function_type);
    let function = Expr::Global("f".into(), vec![], function_type.clone(), None);
    let term = |ty, value| apply(apply(function.clone(), Expr::Var(ty)), Expr::Var(value));
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.enable_checked_term_cache();
    kernel.enable_cache_stats();
    let mut original = KernelContext::from([(10, sort.clone()), (11, Expr::Var(10))]);
    kernel
        .check(&term(10, 11), &Expr::Var(10), &mut original)
        .unwrap();

    let other_function = Expr::Global("g".into(), vec![], function_type, None);
    let other_term = apply(apply(other_function, Expr::Var(10)), Expr::Var(11));
    kernel
        .check(&other_term, &Expr::Var(10), &mut original)
        .unwrap();
    assert!(kernel.cache_stats().unwrap().checking_keys.filtered > 0);
    kernel.budget.remaining = 1;
    kernel
        .check(&other_term, &Expr::Var(10), &mut original)
        .unwrap();
    assert_eq!(kernel.budget.remaining, 0);

    let mut renamed = KernelContext::from([(20, sort.clone()), (21, Expr::Var(20))]);
    kernel.budget.remaining = 1;
    kernel
        .check(&term(20, 21), &Expr::Var(20), &mut renamed)
        .unwrap();
    assert_eq!(kernel.budget.remaining, 0);

    // The argument still mentions the same local type, but its sort
    // changed. Using the cached judgment would miss this dependency.
    renamed.insert(20, Expr::Sort(Sort::Lean(Level::number(2))));
    kernel.budget.remaining = 10_000;
    assert!(
        kernel
            .check(&term(20, 21), &Expr::Var(20), &mut renamed)
            .is_err()
    );

    renamed.insert(20, sort.clone());
    renamed.insert(22, sort);
    kernel.budget.remaining = 10_000;
    assert!(
        kernel
            .check(&term(20, 21), &Expr::Var(22), &mut renamed)
            .is_err()
    );
}

#[test]
fn exact_lean_conversion_is_reused_only_in_its_binding_context() {
    let prop = Expr::Sort(Sort::Lean(Level::number(0)));
    let ty = Expr::Sort(Sort::Lean(Level::number(1)));
    let step = Expr::Pi(10, Arc::new(ty.clone()), Arc::new(ty.clone()));
    let mut domain = Expr::Var(2);
    for _ in 0..96 {
        domain = apply(Expr::Var(1), domain);
    }
    let proof_function = |proposition| {
        Expr::Pi(
            10,
            Arc::new(domain.clone()),
            Arc::new(Expr::Var(proposition)),
        )
    };
    let mut context = KernelContext::from([
        (1, step),
        (2, ty),
        (3, prop.clone()),
        (4, prop),
        (5, proof_function(3)),
        (6, proof_function(3)),
        (7, domain.clone()),
    ]);
    let left = apply(Expr::Var(5), Expr::Var(7));
    let right = apply(Expr::Var(6), Expr::Var(7));
    let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));

    kernel.enable_cache_stats();
    assert!(kernel.equal_in(&left, &right, &mut context).unwrap());
    let steps = kernel.checking_steps_used();
    assert!(steps >= 256);
    let previous_stats = kernel.cache_stats().unwrap();
    let previous_activity = previous_stats.conversion;
    assert!(previous_stats.exact_conversion.admitted > 0);
    assert_eq!(previous_stats.exact_conversion.rejected_at_capacity, 0);
    assert!(previous_activity.inclusive_miss_steps >= steps);
    assert!(kernel.equal_in(&right, &left, &mut context).unwrap());
    let stats = kernel.cache_stats().unwrap();
    let activity = stats.conversion;
    assert_eq!(
        stats.exact_conversion.hits,
        previous_stats.exact_conversion.hits + 1
    );
    assert_eq!(
        stats.exact_conversion.admitted,
        previous_stats.exact_conversion.admitted
    );
    assert_eq!(activity.hits, previous_activity.hits + 1);
    assert_eq!(activity.structural_hits, previous_activity.structural_hits);
    assert_eq!(
        activity.inclusive_miss_steps,
        previous_activity.inclusive_miss_steps
    );
    assert_eq!(kernel.checking_steps_used() - steps, 1);

    let previous = context.enter_binding(6, proof_function(4));
    assert!(!kernel.equal_in(&left, &right, &mut context).unwrap());
    context.leave_binding(6, previous);
    let steps = kernel.checking_steps_used();
    assert!(kernel.equal_in(&left, &right, &mut context).unwrap());
    assert_eq!(kernel.checking_steps_used() - steps, 1);
}

#[test]
fn costly_exact_conversions_replace_cheaper_overflow_entries_only() {
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.enable_cache_stats();
    let term = Arc::new(Expr::Var(1));
    let operands = || ConversionApplications([&term; 4]);
    let comparison = |scope: &Arc<u8>| ExactConversion {
        _context: scope.clone(),
        _operands: std::array::from_fn(|_| Arc::downgrade(&term)),
    };
    let primary = Arc::new(0);
    kernel
        .conversion
        .exact_conversions
        .insert(operands().key(&primary), comparison(&primary));
    for _ in 1..EXACT_CONVERSION_CAPACITY {
        let scope = Arc::new(0);
        kernel
            .conversion
            .exact_conversions
            .insert(operands().key(&scope), comparison(&scope));
    }

    let cost = MIN_COSTLY_EXACT_CONVERSION_STEPS;
    let mut first = KernelContext::new();
    kernel.remember_exact_conversion(operands(), &mut first, cost);
    let first_key = operands().key(first.judgment_scope.as_ref().unwrap());
    for _ in 1..COSTLY_EXACT_CONVERSION_CAPACITY {
        kernel.remember_exact_conversion(operands(), &mut KernelContext::new(), cost);
    }
    let mut tied = KernelContext::new();
    kernel.remember_exact_conversion(operands(), &mut tied, cost);
    assert!(tied.judgment_scope.is_none());
    assert!(kernel.conversion.exact_conversions.contains_key(&first_key));

    let mut expensive = KernelContext::new();
    kernel.remember_exact_conversion(operands(), &mut expensive, cost + 1);
    assert!(!kernel.conversion.exact_conversions.contains_key(&first_key));
    assert!(
        kernel
            .conversion
            .exact_conversions
            .contains_key(&operands().key(&primary))
    );
    assert!(
        kernel
            .conversion
            .exact_conversions
            .contains_key(&operands().key(expensive.judgment_scope.as_ref().unwrap()))
    );
    assert_eq!(
        kernel.conversion.exact_conversions.len(),
        EXACT_CONVERSION_CAPACITY + COSTLY_EXACT_CONVERSION_CAPACITY
    );
    let stats = kernel.cache_stats().unwrap().exact_conversion;
    assert_eq!(stats.rejected_at_capacity, 1);
    assert_eq!(stats.priority_evictions, 1);
}

#[test]
fn conversion_symbols_preserve_noncanonical_spellings() {
    assert_eq!(ConversionSymbol::new("lean:1"), ConversionSymbol::Lean(1));
    assert_eq!(ConversionSymbol::new("lean:0"), ConversionSymbol::Lean(0));
    for name in ["lean:01", "lean:+1", "lean:4294967296", "native"] {
        assert_eq!(
            ConversionSymbol::new(name),
            ConversionSymbol::Other(name.into())
        );
    }
}
