use super::*;

#[test]
fn proof_type_probe_preserves_fuel_error_with_steps_left() {
    let universe = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let carrier = Arc::new(Expr::Global("Carrier".into(), vec![], universe, None));
    let predicate_type = Arc::new(Expr::Pi(1, carrier.clone(), Arc::new(prop())));
    let predicate = Expr::Global("predicate".into(), vec![], predicate_type, None);
    let index = Expr::Global("index".into(), vec![], carrier.clone(), None);
    let proposition = || Arc::new(apply(predicate.clone(), index.clone()));
    let witness = Expr::Global("witness".into(), vec![], proposition(), None);
    let function_type = Arc::new(Expr::Pi(2, proposition(), carrier));
    let function = Expr::Global("function".into(), vec![], function_type, None);
    let application = apply(function, witness);
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.set_checking_budget(6);

    assert_eq!(
        kernel.equal_by_type(&application, &index, &mut KernelContext::new()),
        Err(CHECKING_STEP_LIMIT.into()),
    );
    // The syntax comparison needed three visits and its charge is atomic.
    assert_eq!(kernel.budget.remaining, 2);

    kernel.set_checking_budget(128);
    assert_eq!(
        kernel.equal_by_type(&application, &index, &mut KernelContext::new()),
        Ok(false),
    );
}

#[test]
fn lean_proof_let_inference_reuses_the_checked_witness_type() {
    let proposition = Expr::Var(1);
    let proof = Expr::Var(2);
    let unary = Expr::Pi(5, shared_var(1), shared_var(1));
    let binary = Expr::Pi(
        5,
        shared_var(1),
        Arc::new(Expr::Pi(6, shared_var(1), shared_var(1))),
    );
    let mut context = KernelContext::from([
        (1, Expr::Sort(Sort::Lean(Level::number(0)))),
        (2, proposition.clone()),
        (3, unary),
        (4, binary),
    ]);
    let expensive = (0..40).fold(proof, |term, _| apply(Expr::Var(3), term));
    let body = apply(apply(Expr::Var(4), Expr::Var(7)), Expr::Var(7));
    let term = Expr::Let(
        7,
        Box::new(proposition.clone()),
        Box::new(expensive),
        Box::new(body),
    );

    let mut native = Kernel::new();
    let native_before = native.budget.remaining;
    let expected = native.infer(&term, &mut context).unwrap();
    let mut lean = Kernel::for_lean(Arc::new(BTreeMap::new()));
    let lean_before = lean.budget.remaining;
    let actual = lean.infer(&term, &mut context).unwrap();
    assert!(lean.equal_in(&actual, &expected, &mut context).unwrap());
    assert!(lean_before - lean.budget.remaining < native_before - native.budget.remaining);
}

#[test]
fn comparisons_of_checked_lean_theorem_applications_still_check_result_types_and_arguments() {
    let prop_sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(0))));
    let proposition = |name: &str| Expr::Global(name.into(), vec![], prop_sort.clone(), None);
    let p = proposition("P");
    let q = proposition("Q");
    let proof = |name: &str, ty| Expr::Global(name.into(), vec![], Arc::new(ty), None);
    let witness = proof("witness", p.clone());
    let other_witness = proof("otherWitness", q.clone());
    let lemma = |name, result| {
        proof(
            name,
            Expr::Pi(
                1,
                Arc::new(p.clone()),
                Arc::new(Expr::Pi(2, Arc::new(p.clone()), Arc::new(result))),
            ),
        )
    };
    let left_partial = apply(lemma("left", p.clone()), witness.clone());
    let same_partial = apply(lemma("same", p.clone()), witness.clone());
    let left = apply(left_partial.clone(), witness.clone());
    let same = apply(same_partial.clone(), witness.clone());
    let different = apply(apply(lemma("different", q), witness.clone()), witness);
    let invalid = apply(same_partial.clone(), other_witness.clone());
    let invalid_partial = apply(lemma("same", p.clone()), other_witness);

    let mut kernel = Kernel::for_lean(Arc::default());
    let checked_theorems = Arc::new(
        ["left", "same", "different"]
            .into_iter()
            .map(str::to_owned)
            .collect(),
    );
    kernel.set_checked_lean_theorems(Arc::clone(&checked_theorems));
    kernel.enable_cache_stats();
    assert!(kernel.equal(&left_partial, &same_partial).unwrap());
    assert_eq!(
        kernel
            .cache_stats()
            .unwrap()
            .conversion_probes
            .known_proofs
            .attempts,
        0
    );

    let mut large = Kernel::for_lean(Arc::default());
    large.set_checked_lean_theorems(checked_theorems);
    large.configure_lean_declaration(Some(MIN_SINGLE_ARGUMENT_PROOF_OCCURRENCES), false);
    large.enable_cache_stats();
    assert!(large.equal(&left_partial, &same_partial).unwrap());
    assert_eq!(
        large
            .cache_stats()
            .unwrap()
            .conversion_probes
            .known_proofs
            .successes,
        1
    );
    assert!(!large.compare_known_proofs(
        &left_partial,
        &invalid_partial,
        &mut KernelContext::new()
    ));

    assert!(kernel.equal(&left, &same).unwrap());
    assert_eq!(
        kernel
            .cache_stats()
            .unwrap()
            .conversion_probes
            .known_proofs
            .successes,
        1
    );
    assert!(!kernel.equal(&left, &different).unwrap());
    assert!(!kernel.compare_known_proofs(&left, &invalid, &mut KernelContext::new()));
}

#[test]
fn lambda_inference_checks_a_dependent_telescope_in_linear_steps() {
    let proposition = Expr::Sort(Sort::Lean(Level::number(0)));
    let mut term = Expr::Var(128);
    let mut expected = Expr::Var(1);
    for id in (2..=128).rev() {
        term = Expr::Lambda(id, shared_var(1), Arc::new(term));
        expected = Expr::Pi(id, shared_var(1), Arc::new(expected));
    }
    term = Expr::Lambda(1, Arc::new(proposition.clone()), Arc::new(term));
    expected = Expr::Pi(1, Arc::new(proposition), Arc::new(expected));

    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.set_checking_budget(2_000);
    let mut context = KernelContext::new();
    let inferred = kernel.infer(&term, &mut context).unwrap();
    assert!(kernel.equal(&inferred, &expected).unwrap());
    assert!(context.is_empty());

    kernel.set_checking_budget(2_000);
    let mixed = Expr::Lambda(
        129,
        Arc::new(Expr::Sort(Sort::Type(Level::number(0)))),
        Arc::new(term),
    );
    let error = kernel.infer(&mixed, &mut context).unwrap_err();
    assert!(error.contains("mixed Felis and Lean sorts"), "{error}");
    assert!(context.is_empty());
}

#[test]
fn a_proof_let_can_be_rechecked_as_a_local_definition_after_exhaustion() {
    let proposition = Expr::Var(1);
    let proof = Expr::Var(2);
    let unary = Expr::Pi(4, shared_var(1), shared_var(1));
    let original = KernelContext::from([
        (1, Expr::Sort(Sort::Lean(Level::number(0)))),
        (2, proposition.clone()),
        (3, unary),
    ]);
    let body = (0..40).fold(Expr::Var(5), |term, _| apply(Expr::Var(3), term));
    let term = Expr::Let(
        5,
        Box::new(proposition.clone()),
        Box::new(proof),
        Box::new(body),
    );

    let mut limited = Kernel::for_lean(Arc::default());
    limited.set_checking_budget(20);
    let error = limited.infer(&term, &mut original.clone()).unwrap_err();
    assert!(limited.can_retry_proof_lets(&error));
    assert!(!limited.can_retry_proof_lets("unbound logical variable"));

    let mut checked = Kernel::for_lean(Arc::default());
    checked.enable_cache_stats();
    checked.retry_with_checked_proof_lets();
    let mut context = original;
    checked.check(&term, &proposition, &mut context).unwrap();
    assert!(context.local_definitions.is_empty());
    assert_eq!(context.let_scope, 0);
    assert_eq!(context.keys().copied().collect::<Vec<_>>(), [1, 2, 3]);
    assert!(checked.cache_stats().unwrap().proof_let_retry_steps > 0);
}

#[test]
fn checked_lean_lets_keep_captured_binders_and_isolate_conversion_results() {
    let sort = Expr::Sort(Sort::Lean(Level::number(1)));
    let carrier = Expr::Global("A".into(), vec![], Arc::new(sort.clone()), None);
    let pi = |binder, domain: Expr, body: Expr| Expr::Pi(binder, Arc::new(domain), Arc::new(body));
    let family = Expr::Global(
        "F".into(),
        vec![],
        Arc::new(pi(10, carrier.clone(), sort)),
        None,
    );
    let consumer = Expr::Global(
        "consume".into(),
        vec![],
        Arc::new(pi(
            11,
            carrier.clone(),
            pi(12, apply(family.clone(), Expr::Var(11)), carrier.clone()),
        )),
        None,
    );
    let mut context = KernelContext::from([
        (1, carrier.clone()),
        (2, apply(family, Expr::Var(1))),
        (4, carrier.clone()),
    ]);
    let term = |value, argument| {
        Expr::Let(
            3,
            Box::new(carrier.clone()),
            Box::new(value),
            Box::new(Expr::Lambda(
                1,
                Arc::new(carrier.clone()),
                Arc::new(apply(apply(consumer.clone(), argument), Expr::Var(2))),
            )),
        )
    };

    let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
    kernel.enable_checked_term_cache();
    kernel
        .infer(&term(Expr::Var(1), Expr::Var(3)), &mut context)
        .unwrap();
    assert!(
        kernel
            .infer(&term(Expr::Var(4), Expr::Var(3)), &mut context)
            .is_err()
    );
    assert!(
        kernel
            .infer(&term(Expr::Var(1), Expr::Var(1)), &mut context)
            .is_err()
    );
    let shadow = Expr::Let(
        1,
        Box::new(carrier),
        var(1),
        Box::new(apply(apply(consumer, Expr::Var(1)), Expr::Var(2))),
    );
    kernel.infer(&shadow, &mut context).unwrap();
    assert!(context.local_definitions.is_empty());
    assert_eq!(context.let_scope, 0);
    assert_eq!(context.keys().copied().collect::<Vec<_>>(), [1, 2, 4]);
}

#[test]
fn lean_application_cache_distinguishes_local_definition_scopes() {
    let sort = Expr::Sort(Sort::Lean(Level::number(1)));
    let carrier = Expr::Global("A".into(), vec![], Arc::new(sort), None);
    let function_type = Expr::Pi(8, Arc::new(carrier.clone()), Arc::new(carrier.clone()));
    let value = |result| {
        let body = (10..30).fold(Expr::Var(result), |body, binder| {
            Expr::Let(
                binder,
                Box::new(carrier.clone()),
                Box::new(Expr::Var(2)),
                Box::new(body),
            )
        });
        Arc::new(Expr::Lambda(9, Arc::new(carrier.clone()), Arc::new(body)))
    };
    let mut first = KernelContext::from([
        (1, function_type),
        (2, carrier.clone()),
        (3, carrier.clone()),
    ]);
    first.let_scope = 1;
    first.local_definitions.insert(1, value(2));
    let mut second = first.clone();
    second.let_scope = 2;
    second.local_definitions.insert(1, value(3));

    let term = apply(Expr::Var(1), Expr::Var(2));
    let first_key = ScopedJudgment::new(&term, &term, &first, JUDGMENT_KEY_VISITS).unwrap();
    let second_key = ScopedJudgment::new(&term, &term, &second, JUDGMENT_KEY_VISITS).unwrap();
    assert!(first_key.0 != second_key.0);
    let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
    assert!(matches!(
        kernel.whnf_in(&term, &mut first).unwrap(),
        Expr::Var(2)
    ));
    assert_eq!(kernel.normalization.normalized_applications.len(), 1);
    assert!(matches!(
        kernel.whnf_in(&term, &mut second).unwrap(),
        Expr::Var(3)
    ));
    assert!(matches!(
        kernel.whnf_in(&term, &mut first).unwrap(),
        Expr::Var(2)
    ));
}

#[test]
fn a_proof_type_can_require_conversion_of_its_own_proof_arguments() {
    // F takes a proof of P, and g accepts a proof of F at that argument.
    // Checking g p h needs F p = F q before comparing the resulting Q proof.
    let prop = Expr::Sort(Sort::Lean(Level::number(0)));
    let family = |proof| apply(Expr::Var(4), Expr::Var(proof));
    let pi = |id, domain, result| Expr::Pi(id, Arc::new(domain), Arc::new(result));
    let mut context = KernelContext::from([
        (1, prop.clone()), // P
        (2, Expr::Var(1)), // p : P
        (3, Expr::Var(1)), // q : P
        (4, pi(10, Expr::Var(1), prop.clone())),
        (5, family(3)), // h : F q
        (6, prop),      // Q
        (7, Expr::Var(6)),
        (8, pi(11, Expr::Var(1), pi(12, family(11), Expr::Var(6)))),
    ]);
    let proof = apply(apply(Expr::Var(8), Expr::Var(2)), Expr::Var(5));
    let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
    assert!(
        kernel
            .equal_in(&proof, &Expr::Var(7), &mut context)
            .unwrap()
    );
    assert!(
        !kernel
            .equal_in(&proof, &Expr::Var(2), &mut context)
            .unwrap()
    );
}

#[test]
fn checked_theorem_applications_still_check_arguments_and_proposition_identity() {
    let prop = Expr::Sort(Sort::Lean(Level::number(0)));
    let p = Expr::Global("P".into(), vec![], Arc::new(prop.clone()), None);
    let q = Expr::Global("Q".into(), vec![], Arc::new(prop.clone()), None);
    let theorem_type = Arc::new(Expr::Pi(1, Arc::new(prop), Arc::new(p.clone())));
    let h = Expr::Global("h".into(), vec![], theorem_type.clone(), None);
    let g = Expr::Global("g".into(), vec![], theorem_type, None);
    let other = Expr::Global("other".into(), vec![], Arc::new(q), None);
    let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
    kernel.set_checked_lean_theorems(Arc::new(HashSet::from([
        "h".into(),
        "g".into(),
        "other".into(),
    ])));
    let mut context = KernelContext::new();
    assert!(kernel.equal_by_type(&h, &g, &mut context).unwrap());
    let valid = apply(h.clone(), p.clone());
    assert!(
        kernel
            .equal_by_type(&valid, &apply(g, p), &mut context)
            .unwrap()
    );
    assert!(!kernel.equal_by_type(&valid, &other, &mut context).unwrap());
    let invalid = apply(h, Expr::Sort(Sort::Lean(Level::number(1))));
    assert!(
        !kernel
            .equal_by_type(&valid, &invalid, &mut context)
            .unwrap()
    );
}

#[test]
fn by_type_rejects_data_constructor_applications_after_reusing_proved_pairs() {
    let universe = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let family_type = Arc::new(Expr::Pi(1, universe.clone(), universe.clone()));
    let family = Expr::Global("lean:1".into(), vec![], family_type, None);
    let result = apply(family, Expr::Var(1));
    let ty = Expr::Pi(
        1,
        universe.clone(),
        Arc::new(Expr::Pi(2, Arc::new(Expr::Var(1)), Arc::new(result))),
    );
    let constructor = Expr::Global("lean:2".into(), vec![], Arc::new(ty.clone()), None);
    let metadata = Arc::new(Projection {
        family: "lean:1".into(),
        constructor: "lean:2".into(),
        universes: vec![],
        parameters: 1,
        fields: 1,
        proof_only: false,
        constructor_type: ty,
    });
    let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::from([("lean:2".into(), metadata)])));
    let mut context = KernelContext::from([(3, (*universe).clone()), (4, Expr::Var(3))]);
    let partial = apply(constructor, Expr::Var(3));
    let full = apply(partial.clone(), Expr::Var(4));
    assert!(kernel.checked_data_constructor_application(&partial));
    assert!(kernel.checked_data_constructor_application(&full));
    assert!(!kernel.checked_data_constructor_application(&apply(full.clone(), Expr::Var(4))));
    let before = kernel.checking_steps_used();
    assert!(!kernel.equal_by_type(&full, &full, &mut context).unwrap());
    assert_eq!(kernel.checking_steps_used(), before);

    // This cache also holds exact ordinary conversions on data.
    let shape = kernel
        .conversion
        .shaped_conversions
        .prepare(&full, &full)
        .unwrap();
    kernel
        .conversion
        .shaped_conversions
        .remember(shape, &full, &full, &mut context.judgment_scope);
    assert!(kernel.equal_by_type(&full, &full, &mut context).unwrap());

    let ill_typed = apply(partial, (*universe).clone());
    assert!(kernel.infer(&ill_typed, &mut context).is_err());
}

#[test]
fn fieldless_lean_conversion_checks_family_parameters() {
    let ty = Expr::Sort(Sort::Lean(Level::number(1)));
    let family_type = Expr::Pi(1, Arc::new(ty.clone()), Arc::new(ty.clone()));
    let family = Expr::Global("unit".into(), vec![], Arc::new(family_type), None);
    let first = apply(family.clone(), Expr::Var(2));
    let second = apply(family, Expr::Var(3));
    let mut context = KernelContext::from([
        (2, ty.clone()),
        (3, ty),
        (4, first.clone()),
        (5, first),
        (6, second),
    ]);
    let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
    kernel.set_lean_fieldless_type_heads(Arc::new(BTreeMap::from([("unit".into(), 1)])));
    assert!(
        kernel
            .equal_in(&Expr::Var(4), &Expr::Var(5), &mut context)
            .unwrap()
    );
    assert!(
        !kernel
            .equal_in(&Expr::Var(4), &Expr::Var(6), &mut context)
            .unwrap()
    );
}

#[test]
fn fieldless_lean_conversion_normalizes_a_local_type() {
    let universe = Expr::Sort(Sort::Lean(Level::number(1)));
    let family_type = Expr::Pi(1, Arc::new(universe.clone()), Arc::new(universe.clone()));
    let family = Expr::Global("unit".into(), vec![], Arc::new(family_type), None);
    let delayed_type = apply(
        Expr::Lambda(
            2,
            Arc::new(universe.clone()),
            Arc::new(apply(family.clone(), Expr::Var(2))),
        ),
        Expr::Var(3),
    );
    let mut context = KernelContext::from([
        (3, universe.clone()),
        (4, universe),
        (5, delayed_type),
        (6, apply(family.clone(), Expr::Var(3))),
        (7, apply(family, Expr::Var(4))),
    ]);
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.set_lean_fieldless_type_heads(Arc::new(BTreeMap::from([("unit".into(), 1)])));
    assert!(
        kernel
            .equal_in(&Expr::Var(5), &Expr::Var(6), &mut context)
            .unwrap()
    );
    assert!(
        kernel
            .equal_in(&Expr::Var(6), &Expr::Var(5), &mut context)
            .unwrap()
    );
    assert!(
        !kernel
            .equal_in(&Expr::Var(5), &Expr::Var(7), &mut context)
            .unwrap()
    );
}

#[test]
fn failed_constructor_motive_check_keeps_the_outer_context() {
    let sort = Expr::Sort(Sort::Lean(Level::number(1)));
    let family = Expr::Global("family".into(), vec![], Arc::new(sort.clone()), None);
    let invalid_constructor = Expr::Pi(2, Arc::new(family.clone()), Arc::new(sort));
    let eliminate = Expr::Eliminate(Box::new(Elimination {
        family: Box::new(family.clone()),
        parameters: 0,
        equality: false,
        lean_k: None,
        lean_large_elimination: true,
        constructors: vec![("constructor".into(), invalid_constructor)],
        motive: Box::new(Expr::Lambda(
            3,
            Arc::new(family.clone()),
            Arc::new(family.clone()),
        )),
        scrutinee: var(1),
        branches: vec![Expr::Var(1)],
    }));
    let mut context = KernelContext::from([(1, family)]);
    let mut kernel = Kernel::for_lean(Arc::default());
    assert_eq!(
        kernel.infer(&eliminate, &mut context).unwrap_err(),
        "constructor result family mismatch"
    );
    assert_eq!(context.len(), 1);
    assert!(context.contains_key(&1));
}

#[test]
fn products_check_fields_universes_and_neutral_projection() {
    let ty = Expr::Sort(Sort::Type(Level::number(0)));
    let a = Expr::Global("A".into(), vec![], Arc::new(ty.clone()), None);
    let x = Expr::Global("x".into(), vec![], Arc::new(a.clone()), None);
    let pair = Expr::Tuple(vec![x.clone(), x.clone()]);
    let product = Expr::Product(vec![a.clone(), a.clone()]);
    let mut k = Kernel::new();
    k.check(&pair, &product, &mut KernelContext::new()).unwrap();
    assert!(
        k.equal(&Expr::Project(Box::new(pair.clone()), 1), &x)
            .unwrap()
    );
    assert!(
        k.infer(&Expr::Project(Box::new(pair), 2), &mut KernelContext::new())
            .is_err()
    );
    let context = &mut KernelContext::from([(20, product.clone())]);
    let projected_ty = k.infer(&Expr::Project(var(20), 0), context).unwrap();
    assert!(k.equal(&projected_ty, &a).unwrap());
    assert!(
        k.check(&Expr::Tuple(vec![x]), &product, &mut KernelContext::new())
            .is_err()
    );
    assert!(
        k.sort(&Expr::Product(vec![prop()]), &mut KernelContext::new())
            .is_ok()
    );
    // Prop itself is in Type[1], but a proposition is not a Type field.
    let p = Expr::Global("P".into(), vec![], Arc::new(prop()), None);
    assert!(
        k.sort(&Expr::Product(vec![p]), &mut KernelContext::new())
            .is_err()
    );
    let high = Expr::Product(vec![ty]);
    assert_eq!(
        k.sort(&high, &mut KernelContext::new()).unwrap(),
        Sort::Type(Level::number(1))
    );
    // Product/projection traversal participates in capture avoidance.
    let body = Expr::Tuple(vec![Expr::Lambda(2, Arc::new(a), shared_var(1))]);
    let replaced = substitute(&body, 1, &Expr::Var(2));
    assert!(free(&replaced, 2));
    assert!(!free(&replaced, 1));
}
#[test]
fn proof_irrelevance_checks_the_proposition_in_context() {
    let mut context = KernelContext::from([
        (1, prop()),
        (2, prop()),
        (3, Expr::Var(1)),
        (4, Expr::Var(1)),
        (5, Expr::Var(2)),
    ]);
    let mut kernel = Kernel::new();
    assert!(
        kernel
            .equal_in(&Expr::Var(3), &Expr::Var(4), &mut context)
            .unwrap()
    );
    assert!(
        !kernel
            .equal_in(&Expr::Var(3), &Expr::Var(5), &mut context)
            .unwrap()
    );
    assert!(
        !kernel
            .equal_in(&Expr::Var(1), &Expr::Var(2), &mut context)
            .unwrap()
    );
}
#[test]
fn beta_let_dependent_application_and_bidirectional_lambda() {
    let id = Expr::Lambda(
        0,
        Arc::new(prop()),
        Arc::new(Expr::Lambda(1, shared_var(0), shared_var(1))),
    );
    let ty = Expr::Pi(
        10,
        Arc::new(prop()),
        Arc::new(Expr::Pi(11, shared_var(10), shared_var(10))),
    );
    let p = Expr::Global("P".into(), vec![], Arc::new(prop()), None);
    let witness = Expr::Global("P::p".into(), vec![], Arc::new(p.clone()), None);
    Kernel::new()
        .check(&id, &ty, &mut KernelContext::new())
        .unwrap();
    let app = apply(apply(id, p.clone()), witness.clone());
    Kernel::new()
        .check(&app, &p, &mut KernelContext::new())
        .unwrap();
    assert!(Kernel::new().equal(&app, &witness).unwrap());
    let let_term = Expr::Let(
        30,
        Box::new(prop()),
        Box::new(p),
        Box::new(Expr::Let(31, var(30), Box::new(witness.clone()), var(31))),
    );
    assert!(Kernel::new().equal(&let_term, &witness).unwrap());
    Kernel::new()
        .infer(&let_term, &mut KernelContext::new())
        .unwrap();
}
