use super::*;

#[test]
fn reduction_candidates_preserve_order_and_charge_skipped_pairs() {
    let left = Expr::Var(1);
    let first = apply(Expr::Var(2), Expr::Var(3));
    let other_arity = apply(first.clone(), Expr::Var(4));
    let other_head = apply(Expr::Var(5), Expr::Var(3));
    let query = apply(Expr::Var(2), Expr::Var(6));
    let mut candidates = ReductionCandidates::new(&left);
    assert_eq!(candidates.matching(&query), None);
    for id in 10..20 {
        candidates.push(Expr::Var(id));
    }
    let start = candidates.terms.len();
    for term in [first.clone(), other_arity, query.clone(), other_head] {
        candidates.push(term);
    }
    assert_eq!(candidates.matching(&query), Some(&[start, start + 2][..]),);

    let mut kernel = Kernel::new();
    let mut context = KernelContext::new();
    kernel.set_checking_budget(5);
    assert!(
        kernel
            .compare_projection_candidates(&query, &candidates, &mut context)
            .unwrap()
    );
    assert_eq!(kernel.budget.remaining, 0);

    let mut compared = Vec::new();
    kernel.set_checking_budget(candidates.terms.len());
    assert!(
        !kernel
            .compare_reduction_candidates(&query, &candidates, |_, term| {
                let (_, arguments) = spine(term);
                let [Expr::Var(argument)] = arguments.as_slice() else {
                    panic!("expected the matching unary application");
                };
                compared.push(*argument);
                Ok(false)
            })
            .unwrap()
    );
    assert_eq!(compared, [6, 3]);
    assert_eq!(kernel.budget.remaining, 0);

    kernel.set_checking_budget(candidates.terms.len() - 1);
    assert_eq!(
        kernel.compare_projection_candidates(&Expr::Var(9), &candidates, &mut context),
        Err(CHECKING_STEP_LIMIT.into()),
    );
    assert_eq!(kernel.budget.remaining, 0);
}

#[test]
fn opaque_heads_compare_arguments_without_rewalking_each_prefix() {
    let p = Expr::Global("p".into(), vec![], Arc::new(prop()), None);
    let q = Expr::Global("q".into(), vec![], Arc::new(prop()), None);
    let alias = Expr::Global(
        "alias".into(),
        vec![],
        Arc::new(prop()),
        Some(Arc::new(p.clone())),
    );
    let function_type = (0..16).fold(prop(), |ty, id| {
        Expr::Pi(id, Arc::new(prop()), Arc::new(ty))
    });
    let head = Expr::Global("function".into(), vec![], Arc::new(function_type), None);
    let prefix = (0..15).fold(head, |term, _| apply(term, p.clone()));
    let left = apply(prefix.clone(), p);
    let right = apply(prefix.clone(), alias);
    let mut kernel = Kernel::new();
    kernel.budget.remaining = 70;
    assert!(kernel.equal(&left, &right).unwrap());

    let different = apply(prefix, q);
    assert!(!Kernel::new().equal(&left, &different).unwrap());
}

#[test]
fn convertible_global_arguments_avoid_unfolding_the_shared_body() {
    let proposition = |name: &str, body| Expr::Global(name.into(), vec![], Arc::new(prop()), body);
    let p = proposition("p", None);
    let alias = proposition("alias", Some(Arc::new(p.clone())));
    let ty = Arc::new(Expr::Pi(1, Arc::new(prop()), Arc::new(prop())));
    let mut expensive = Expr::Lambda(1, Arc::new(prop()), shared_var(1));
    for i in 0..96 {
        expensive = Expr::Global(
            format!("identity{i}"),
            vec![],
            ty.clone(),
            Some(Arc::new(expensive)),
        );
    }
    let mut kernel = Kernel::new();
    kernel.budget.remaining = 32;
    assert!(
        kernel
            .equal(
                &apply(expensive.clone(), p.clone()),
                &apply(expensive, alias)
            )
            .unwrap()
    );

    let constant = Expr::Global(
        "constant".into(),
        vec![],
        ty,
        Some(Arc::new(Expr::Lambda(
            1,
            Arc::new(prop()),
            Arc::new(p.clone()),
        ))),
    );
    let q = proposition("q", None);
    // Unequal inputs to a constant function still yield equal results.
    assert!(
        Kernel::new()
            .equal(&apply(constant.clone(), p), &apply(constant, q))
            .unwrap()
    );
}

#[test]
fn nested_lean_congruence_uses_one_speculative_allowance() {
    let p = Expr::Global("p".into(), vec![], Arc::new(prop()), None);
    let mut alias = p.clone();
    for i in 0..15 {
        alias = Expr::Global(
            format!("alias{i}"),
            vec![],
            Arc::new(prop()),
            Some(Arc::new(alias)),
        );
    }

    let ty = Arc::new(Expr::Pi(1, Arc::new(prop()), Arc::new(prop())));
    let mut identity_body = Expr::Lambda(1, Arc::new(prop()), shared_var(1));
    for i in 0..256 {
        identity_body = Expr::Global(
            format!("identity{i}"),
            vec![],
            ty.clone(),
            Some(Arc::new(identity_body)),
        );
    }
    let mut left = p;
    let mut right = alias;
    for _ in 0..4 {
        left = apply(identity_body.clone(), left);
        right = apply(identity_body.clone(), right);
    }

    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.budget.remaining = 192;
    assert!(kernel.equal(&left, &right).unwrap());
    assert!(!kernel.policy.comparing_lean_global_arguments);
}

#[test]
fn exposing_a_recursor_head_requires_the_constructor_and_matching_result() {
    let sort = Expr::Sort(Sort::Lean(Level::number(1)));
    let family = Expr::Global("family".into(), vec![], Arc::new(sort), None);
    let zero = Expr::Global("zero".into(), vec![], Arc::new(family.clone()), None);
    let result = Expr::Global("result".into(), vec![], Arc::new(family.clone()), None);
    let different = Expr::Global("different".into(), vec![], Arc::new(family.clone()), None);
    let ty = Expr::Pi(1, Arc::new(family.clone()), Arc::new(family.clone()));
    let closure = Expr::Lambda(
        1,
        Arc::new(family.clone()),
        Arc::new(Expr::Eliminate(Box::new(Elimination {
            family: Box::new(family.clone()),
            parameters: 0,
            equality: false,
            lean_k: None,
            lean_large_elimination: true,
            constructors: vec![("zero".into(), family.clone())],
            motive: Box::new(Expr::Lambda(
                2,
                Arc::new(family.clone()),
                Arc::new(family.clone()),
            )),
            scrutinee: var(1),
            branches: vec![result.clone()],
        }))),
    );
    let fix = Expr::Fix(3, Arc::new(ty), Arc::new(closure));
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut context = KernelContext::from([(4, family)]);
    assert!(
        kernel
            .compare_exposed_recursor_head(apply(fix.clone(), zero.clone()), &result, &mut context)
            .unwrap()
    );
    assert!(
        !kernel
            .compare_exposed_recursor_head(apply(fix.clone(), zero), &different, &mut context)
            .unwrap()
    );
    assert!(
        !kernel
            .compare_exposed_recursor_head(apply(fix, Expr::Var(4)), &result, &mut context)
            .unwrap()
    );
}

#[test]
fn exact_fix_substitution_retains_the_capture_avoiding_result_and_distinguishes_types() {
    let type_a = Arc::new(Expr::Var(1));
    let type_b = Arc::new(Expr::Var(2));
    let body = Arc::new(Expr::Lambda(
        1,
        Arc::new(prop()),
        Arc::new(apply(Expr::Var(200), Expr::Var(1))),
    ));
    let weak_body = Arc::downgrade(&body);
    let head_a = Expr::Fix(200, type_a.clone(), body.clone());
    let head_b = Expr::Fix(200, type_b.clone(), body.clone());
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.enable_cache_stats();
    kernel.normalization.fix_substitutions = Some(FixSubstitutions::default());

    let first = kernel.substitute_fix(&head_a, true);
    let second = kernel.substitute_fix(&head_a, true);
    let other = kernel.substitute_fix(&head_b, true);
    let Expr::Lambda(first_binder, _, first_body) = &first else {
        panic!("lambda expected")
    };
    let Expr::Lambda(second_binder, _, second_body) = &second else {
        panic!("lambda expected")
    };
    let Expr::Lambda(other_binder, _, _) = &other else {
        panic!("lambda expected")
    };
    assert_eq!(first_binder, second_binder);
    assert_ne!(*first_binder, 1);
    assert_eq!(*other_binder, 1);
    assert!(Arc::ptr_eq(first_body, second_body));
    let expected = substitute(&body, 200, &head_a);
    assert!(SyntaxComparison::new(256, None).equal(&first, &expected));

    let stats = kernel.cache_stats().unwrap();
    assert_eq!(stats.fix_substitution_hits, 1);
    assert_eq!(stats.fix_substitution_admitted, 2);
    assert!(stats.fix_substitution_skipped_visits > 0);
    drop((first, second, other, expected, head_a, head_b, body));
    assert!(weak_body.upgrade().is_some());
    drop(kernel);
    assert!(weak_body.upgrade().is_none());
}

#[test]
fn exposed_head_projection_requires_the_checked_slot_and_constructor() {
    let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let family = Expr::Global("Record".into(), vec![], sort.clone(), None);
    let value_type = Expr::Global("Value".into(), vec![], sort, None);
    let constructor_type = Expr::Pi(
        1,
        Arc::new(value_type.clone()),
        Arc::new(Expr::Pi(2, Arc::new(value_type.clone()), Arc::new(family))),
    );
    let constructor = Expr::Global(
        "Record.mk".into(),
        vec![],
        Arc::new(constructor_type.clone()),
        None,
    );
    let value = |name: &str| Expr::Global(name.into(), vec![], Arc::new(value_type.clone()), None);
    let left = value("left");
    let right = value("right");
    let receiver = apply(apply(constructor, left.clone()), right);
    let projection = |constructor: &str, field| {
        Expr::LeanProject(
            Box::new(receiver.clone()),
            field,
            Arc::new(Projection {
                family: "Record".into(),
                constructor: constructor.into(),
                universes: vec![],
                parameters: 0,
                fields: 2,
                proof_only: false,
                constructor_type: constructor_type.clone(),
            }),
        )
    };
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut context = KernelContext::new();
    assert!(
        kernel
            .compare_exposed_recursor_head(projection("Record.mk", 0), &left, &mut context,)
            .unwrap()
    );
    assert!(
        !kernel
            .compare_exposed_recursor_head(projection("Record.mk", 1), &left, &mut context,)
            .unwrap()
    );
    assert!(
        !kernel
            .compare_exposed_recursor_head(projection("Record.other", 0), &left, &mut context,)
            .unwrap()
    );
    assert!(
        !kernel
            .compare_exposed_recursor_head(projection("Record.mk", 2), &left, &mut context,)
            .unwrap()
    );
}

#[test]
fn lean_delta_priority_aligns_two_checked_definition_heads() {
    let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let constant = |id| Expr::Global(format!("lean:{id}"), vec![], sort.clone(), None);
    let definition = |id, body| {
        Expr::Global(
            format!("lean:{id}"),
            vec![],
            sort.clone(),
            Some(Arc::new(body)),
        )
    };
    let common = definition(0, constant(4));
    let left = definition(1, common.clone());
    let right = definition(2, common);
    let unequal = definition(3, constant(5));
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.extend_shared_lean_theorem_budget(true, LeanTheoremBudget::ShallowSharedOrdinary);
    kernel.set_lean_delta_priorities(Arc::new(HashMap::from([
        (0, LeanDeltaPriority::Regular(1)),
        (1, LeanDeltaPriority::Abbrev),
        (2, LeanDeltaPriority::Regular(5)),
        (3, LeanDeltaPriority::Regular(5)),
    ])));
    kernel.enable_cache_stats();
    let mut context = KernelContext::new();
    assert!(kernel.compare_lean_aliases(&left, &right, &mut context));
    assert!(!kernel.equal_in(&left, &unequal, &mut context).unwrap());
    assert_eq!(
        kernel
            .diagnostics
            .cache_stats
            .as_ref()
            .unwrap()
            .stats
            .conversion_probes
            .priority_delta_successes,
        1,
    );
}

#[test]
fn paired_beta_can_discard_different_first_arguments() {
    let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let nat = Arc::new(Expr::Global("Nat".into(), vec![], sort, None));
    let zero = Expr::Global("Nat.zero".into(), vec![], nat.clone(), None);
    let successor = Expr::Global(
        "Nat.succ".into(),
        vec![],
        Arc::new(Expr::Pi(1, nat.clone(), nat.clone())),
        None,
    );
    let application = |body, first| {
        apply(
            apply(
                Expr::Lambda(
                    2,
                    nat.clone(),
                    Arc::new(Expr::Lambda(3, nat.clone(), Arc::new(body))),
                ),
                first,
            ),
            Expr::Var(4),
        )
    };
    let left = application(Expr::Var(3), zero.clone());
    let different_first = apply(successor, zero);
    let same_result = application(Expr::Var(3), different_first.clone());
    let different_result = application(Expr::Var(2), different_first);
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut context = KernelContext::from([(4, nat.as_ref().clone())]);
    let before = kernel.checking_steps_used();
    assert!(kernel.compare_beta_heads(&left, &same_result, &mut context));
    assert_eq!(kernel.checking_steps_used() - before, 3);
    assert!(!kernel.compare_beta_heads(&left, &different_result, &mut context));
}

#[test]
fn recursive_heads_align_with_a_checked_natural_operation_exposed_by_a_projection() {
    let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let nat = Arc::new(Expr::Global("Nat".into(), vec![], sort.clone(), None));
    let zero = Expr::Global("zero".into(), vec![], nat.clone(), None);
    let successor_type = Expr::Pi(1, nat.clone(), nat.clone());
    let naturals = Arc::new(NaturalNumbers {
        family: nat.as_ref().clone(),
        zero: zero.clone(),
        successor: Expr::Global("succ".into(), vec![], Arc::new(successor_type), None),
    });
    let binary_type = Arc::new(Expr::Pi(
        1,
        nat.clone(),
        Arc::new(Expr::Pi(2, nat.clone(), nat.clone())),
    ));
    let implementation = Arc::new(Expr::Global(
        "multiply_body".into(),
        vec![],
        binary_type.clone(),
        None,
    ));
    let operation = Expr::LeanNatOperation(Arc::new(NaturalOperation {
        function: NaturalFunction::Multiply,
        naturals: naturals.clone(),
        ty: binary_type.clone(),
        body: implementation,
        closed_results: OnceLock::new(),
        booleans: None,
    }));
    let multiply = Expr::Global(
        "multiply".into(),
        vec![],
        binary_type.clone(),
        Some(Arc::new(operation)),
    );
    let record = Arc::new(Expr::Global("Record".into(), vec![], sort, None));
    let constructor_type = Expr::Pi(4, binary_type.clone(), record);
    let constructor = Expr::Global(
        "Record.mk".into(),
        vec![],
        Arc::new(constructor_type.clone()),
        None,
    );
    let projection = Arc::new(Projection {
        family: "Record".into(),
        constructor: "Record.mk".into(),
        universes: vec![],
        parameters: 0,
        fields: 1,
        proof_only: false,
        constructor_type,
    });
    let heads = |operator: Expr| {
        let eliminate = Expr::Eliminate(Box::new(Elimination {
            family: Box::new(nat.as_ref().clone()),
            parameters: 0,
            equality: false,
            lean_k: None,
            lean_large_elimination: true,
            constructors: vec![("zero".into(), nat.as_ref().clone())],
            motive: Box::new(Expr::Lambda(3, nat.clone(), binary_type.clone())),
            scrutinee: Box::new(zero.clone()),
            branches: vec![operator.clone()],
        }));
        let project = Expr::LeanProject(
            Box::new(apply(constructor.clone(), operator)),
            0,
            projection.clone(),
        );
        (
            Expr::Global(
                "recursive".into(),
                vec![],
                binary_type.clone(),
                Some(Arc::new(eliminate)),
            ),
            Expr::Global(
                "projected".into(),
                vec![],
                binary_type.clone(),
                Some(Arc::new(project)),
            ),
        )
    };
    let call = |head, digits: &str| {
        apply(
            apply(head, Expr::LeanNat(digits.into(), naturals.clone())),
            Expr::LeanNat("2".into(), naturals.clone()),
        )
    };
    let (recursive, projected) = heads(multiply);
    let left = call(recursive, "4");
    let right = call(projected.clone(), "4");
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut context = KernelContext::new();
    assert!(kernel.compare_paired_recursive_heads(&left, &right, &mut context));
    assert!(kernel.compare_paired_recursive_heads(&right, &left, &mut context));
    assert!(!kernel.compare_paired_recursive_heads(&left, &call(projected, "5"), &mut context));

    let opaque = Expr::Global("opaque".into(), vec![], binary_type.clone(), None);
    let (recursive, projected) = heads(opaque);
    assert!(!kernel.compare_paired_recursive_heads(
        &call(recursive, "4"),
        &call(projected, "4"),
        &mut context,
    ));
}

#[test]
fn paired_recursive_aliases_require_a_constructor_and_matching_result() {
    let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let family = Expr::Global("Family".into(), vec![], sort, None);
    let value = |name: &str| Expr::Global(name.into(), vec![], Arc::new(family.clone()), None);
    let ty = Arc::new(Expr::Pi(
        1,
        Arc::new(family.clone()),
        Arc::new(family.clone()),
    ));
    let alias = |name: &str, branch: &str| {
        let body = Expr::Lambda(
            1,
            Arc::new(family.clone()),
            Arc::new(Expr::Eliminate(Box::new(Elimination {
                family: Box::new(family.clone()),
                parameters: 0,
                equality: false,
                lean_k: None,
                lean_large_elimination: true,
                constructors: vec![("zero".into(), family.clone())],
                motive: Box::new(Expr::Lambda(
                    2,
                    Arc::new(family.clone()),
                    Arc::new(family.clone()),
                )),
                scrutinee: var(1),
                branches: vec![value(branch)],
            }))),
        );
        Expr::Global(
            name.into(),
            vec![],
            ty.clone(),
            Some(Arc::new(Expr::Fix(3, ty.clone(), Arc::new(body)))),
        )
    };
    let left = alias("leftRecursor", "result");
    let same = alias("sameRecursor", "result");
    let different = alias("differentRecursor", "different");
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut context = KernelContext::from([(4, family.clone())]);
    assert!(kernel.compare_paired_recursive_heads(
        &apply(left.clone(), value("zero")),
        &apply(same, value("zero")),
        &mut context,
    ));
    assert!(!kernel.compare_paired_recursive_heads(
        &apply(left.clone(), value("zero")),
        &apply(different.clone(), value("zero")),
        &mut context,
    ));
    assert!(!kernel.compare_paired_recursive_heads(
        &apply(left, Expr::Var(4)),
        &apply(different, Expr::Var(4)),
        &mut context,
    ));
    assert!(!kernel.policy.comparing_lean_aliases);
}

#[test]
fn lean_string_literal_preserves_unicode_and_compares_contents() {
    let ty = Arc::new(Expr::Global(
        "String".into(),
        vec![],
        Arc::new(Expr::Sort(Sort::Lean(Level::number(1)))),
        None,
    ));
    let literal = |text: &str| Expr::LeanString(text.into(), ty.clone());
    let mut kernel = Kernel::new();
    let text = literal("日本語\n𝒜");
    assert!(kernel.equal(&text, &literal("日本語\n𝒜")).unwrap());
    assert!(!kernel.equal(&text, &literal("日本語\nA")).unwrap());
    let inferred = kernel.infer(&text, &mut KernelContext::new()).unwrap();
    assert!(kernel.equal(&inferred, &ty).unwrap());
}

#[test]
fn alpha_equal_eliminators_compare_renamed_branch_binders_directly() {
    let sort = Expr::Sort(Sort::Lean(Level::number(1)));
    let family = Expr::Global("Choice".into(), vec![], Arc::new(sort), None);
    let ctor_ty = Expr::Pi(100, Arc::new(family.clone()), Arc::new(family.clone()));
    let constructor = Expr::Global(
        "Choice.some".into(),
        vec![],
        Arc::new(ctor_ty.clone()),
        None,
    );
    let different_value = Expr::Global("value".into(), vec![], Arc::new(family.clone()), None);
    let case = |binder, body| {
        Expr::Eliminate(Box::new(Elimination {
            family: Box::new(family.clone()),
            parameters: 0,
            equality: false,
            lean_k: None,
            lean_large_elimination: true,
            constructors: vec![("Choice.some".into(), ctor_ty.clone())],
            motive: Box::new(Expr::Lambda(
                binder,
                Arc::new(family.clone()),
                Arc::new(family.clone()),
            )),
            scrutinee: var(99),
            branches: vec![Expr::Lambda(
                binder,
                Arc::new(family.clone()),
                Arc::new(body),
            )],
        }))
    };
    let make_body = |binder| {
        apply(
            constructor.clone(),
            apply(constructor.clone(), Expr::Var(binder)),
        )
    };
    let left = case(1, make_body(1));
    let right = case(2, make_body(2));
    let unequal = case(2, different_value);
    let mut context = KernelContext::from([(99, family)]);
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.normalization.conversion_depth = 1;
    assert!(kernel.equal_in(&left, &right, &mut context).unwrap());
    assert!(
        !Kernel::for_lean(Arc::default())
            .equal_in(&left, &unequal, &mut context)
            .unwrap()
    );
}

#[test]
fn lean_compares_deep_neutral_application_trees_at_a_shallow_conversion_depth() {
    let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let element = Expr::Global("Element".into(), vec![], sort.clone(), None);
    let operator = Expr::Global("Operator".into(), vec![], sort, None);
    let method_type = Expr::Pi(
        1,
        Arc::new(element.clone()),
        Arc::new(Expr::Pi(
            2,
            Arc::new(element.clone()),
            Arc::new(element.clone()),
        )),
    );
    let field = Arc::new(Projection {
        family: "Operator".into(),
        constructor: "Operator.mk".into(),
        universes: vec![],
        parameters: 0,
        fields: 1,
        proof_only: false,
        constructor_type: Expr::Pi(3, Arc::new(method_type), Arc::new(operator.clone())),
    });
    let receiver = Expr::Global("operator".into(), vec![], Arc::new(operator), None);
    let method = Expr::LeanProject(Box::new(receiver), 0, field);
    let element = Arc::new(element);
    let zero = Expr::Global("zero".into(), vec![], element.clone(), None);
    let one = Expr::Global("one".into(), vec![], element, None);
    let chain = |leaf| {
        (0..300).fold(leaf, |tail, _| {
            apply(apply(method.clone(), zero.clone()), tail)
        })
    };
    let left = chain(zero.clone());
    let same = chain(zero.clone());
    let different = chain(one);
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.normalization.conversion_depth = 8;
    assert!(kernel.equal(&left, &same).unwrap());
    assert_eq!(kernel.normalization.conversion_depth, 8);
    assert!(!matches!(kernel.equal(&left, &different), Ok(true)));
    assert_eq!(kernel.normalization.conversion_depth, 8);
}

#[test]
fn projected_recursors_compare_convertible_arguments_without_counting_down() {
    let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let family = |name: &str| Arc::new(Expr::Global(name.into(), vec![], sort.clone(), None));
    let nat = family("Nat");
    let atom = family("Atom");
    let element = Arc::new(Expr::Pi(7, atom.clone(), atom.clone()));
    let record = family("Record");
    let successor_ty = Expr::Pi(3, nat.clone(), nat.clone());
    let naturals = Arc::new(NaturalNumbers {
        family: nat.as_ref().clone(),
        zero: Expr::Global("zero".into(), vec![], nat.clone(), None),
        successor: Expr::Global("succ".into(), vec![], Arc::new(successor_ty.clone()), None),
    });
    let constructor_ty = Expr::Pi(2, element.clone(), record.clone());
    let constructor = Expr::Global(
        "Record.mk".into(),
        vec![],
        Arc::new(constructor_ty.clone()),
        None,
    );
    let field = Arc::new(Projection {
        family: "Record".into(),
        constructor: "Record.mk".into(),
        universes: vec![],
        parameters: 0,
        fields: 1,
        proof_only: false,
        constructor_type: constructor_ty.clone(),
    });
    let eliminate = Expr::Eliminate(Box::new(Elimination {
        family: Box::new(nat.as_ref().clone()),
        parameters: 0,
        equality: false,
        lean_k: None,
        lean_large_elimination: true,
        constructors: vec![
            ("zero".into(), nat.as_ref().clone()),
            ("succ".into(), successor_ty),
        ],
        motive: Box::new(Expr::Lambda(4, nat.clone(), record)),
        scrutinee: var(1),
        branches: vec![
            apply(constructor, Expr::Var(2)),
            Expr::Lambda(
                5,
                nat.clone(),
                Arc::new(apply(apply(Expr::Var(6), Expr::Var(5)), Expr::Var(2))),
            ),
        ],
    }));
    let recursor = Expr::Fix(
        6,
        Arc::new(Expr::Pi(1, nat.clone(), Arc::new(constructor_ty))),
        Arc::new(Expr::Lambda(
            1,
            nat,
            Arc::new(Expr::Lambda(2, element.clone(), Arc::new(eliminate))),
        )),
    );
    let value = Expr::Global("value".into(), vec![], element.clone(), None);
    let alias = Expr::Global(
        "alias".into(),
        vec![],
        element.clone(),
        Some(Arc::new(value.clone())),
    );
    let other = Expr::Global("other".into(), vec![], element, None);
    let project = |digits: &str, argument: Expr| {
        let major = Expr::LeanNat(digits.into(), naturals.clone());
        let applied = apply(apply(recursor.clone(), major), argument);
        Expr::LeanProject(Box::new(applied), 0, field.clone())
    };
    let outer = Expr::Global("outer".into(), vec![], atom.clone(), None);
    let outer_alias = Expr::Global(
        "outerAlias".into(),
        vec![],
        atom.clone(),
        Some(Arc::new(outer.clone())),
    );
    let outer_other = Expr::Global("outerOther".into(), vec![], atom, None);
    let compare = |digits| {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.normalization.whnf_depth = 16;
        kernel.enable_cache_stats();
        assert!(
            kernel
                .equal(
                    &project(digits, value.clone()),
                    &project(digits, alias.clone())
                )
                .unwrap()
        );
        let stats = kernel.cache_stats().unwrap();
        assert_eq!(stats.conversion_probes.projected_recursors.successes, 1);
        let steps = kernel.checking_steps_used();
        assert!(!matches!(
            kernel.equal(
                &project(digits, value.clone()),
                &project(digits, other.clone())
            ),
            Ok(true)
        ));
        assert_eq!(kernel.budget.reserved_steps, 0);
        assert!(!kernel.policy.comparing_projected_recursors);

        let remaining = kernel.budget.remaining;
        assert!(!kernel.compare_projected_recursors(
            &project(digits, value.clone()),
            &project("9999", alias.clone()),
            &mut KernelContext::new(),
        ));
        assert_eq!(kernel.budget.remaining, remaining);

        let applied_left = apply(project(digits, value.clone()), outer.clone());
        let applied_right = apply(project(digits, alias.clone()), outer_alias.clone());
        let applied_other = apply(project(digits, alias.clone()), outer_other.clone());
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.normalization.whnf_depth = 16;
        kernel.enable_cache_stats();
        assert!(kernel.equal(&applied_left, &applied_right).unwrap());
        assert_eq!(
            kernel
                .cache_stats()
                .unwrap()
                .conversion_probes
                .projected_recursors
                .successes,
            1
        );
        let applied_steps = kernel.checking_steps_used();
        assert!(!kernel.compare_projected_recursors(
            &applied_left,
            &applied_other,
            &mut KernelContext::new(),
        ));
        assert!(!matches!(
            kernel.equal(&applied_left, &applied_other),
            Ok(true)
        ));
        let remaining = kernel.budget.remaining;
        assert!(!kernel.compare_projected_recursors(
            &applied_left,
            &project(digits, alias.clone()),
            &mut KernelContext::new(),
        ));
        assert_eq!(kernel.budget.remaining, remaining);
        assert_eq!(kernel.budget.reserved_steps, 0);
        assert!(!kernel.policy.comparing_projected_recursors);
        (steps, applied_steps)
    };
    assert_eq!(compare("1024"), compare("999999999999"));
}

#[test]
fn lean_congruence_reuses_branches_in_a_shared_projection_tree() {
    let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let element = Arc::new(Expr::Global("Element".into(), vec![], sort.clone(), None));
    let family = Arc::new(Expr::Global("Record".into(), vec![], sort, None));
    let record_type = Expr::Pi(1, element.clone(), family.clone());
    let field = Arc::new(Projection {
        family: "Record".into(),
        constructor: "Record.mk".into(),
        universes: vec![],
        parameters: 0,
        fields: 1,
        proof_only: false,
        constructor_type: record_type.clone(),
    });
    let combine = Arc::new(Expr::Global(
        "combine".into(),
        vec![],
        Arc::new(Expr::Pi(2, element.clone(), Arc::new(record_type))),
        None,
    ));
    let value = Expr::Global("value".into(), vec![], element.clone(), None);
    let alias = Expr::Global(
        "alias".into(),
        vec![],
        element.clone(),
        Some(Arc::new(value.clone())),
    );
    let different = Expr::Global("different".into(), vec![], element, None);
    let tree = |leaf: Expr, depth: usize| {
        (0..depth).fold(leaf, |child, _| {
            let child = Arc::new(child);
            let prefix = Arc::new(Expr::Apply(combine.clone(), child.clone()));
            Expr::LeanProject(Box::new(Expr::Apply(prefix, child)), 0, field.clone())
        })
    };
    let compare = |depth| {
        let mut kernel = Kernel::for_lean(Arc::default());
        kernel.normalization.conversion_depth = 8;
        let left = tree(value.clone(), depth);
        let right = tree(alias.clone(), depth);
        assert!(kernel.equal(&left, &right).unwrap());
        let steps = kernel.checking_steps_used();
        assert_eq!(kernel.normalization.conversion_depth, 8);
        assert!(!matches!(
            kernel.equal(&left, &tree(different.clone(), depth)),
            Ok(true)
        ));
        assert_eq!(kernel.normalization.conversion_depth, 8);
        steps
    };
    let small = compare(16);
    let large = compare(32);
    assert!(large <= 3 * small, "{small} steps grew to {large}");
}

#[test]
fn sequential_beta_steps_use_fuel_without_accumulating_depth() {
    let identity = Expr::Lambda(1, Arc::new(prop()), shared_var(1));
    let mut term = prop();
    for _ in 0..24 {
        term = apply(identity.clone(), term);
    }

    let mut kernel = Kernel::new();
    kernel.normalization.whnf_depth = 2;
    assert!(matches!(
        kernel.whnf(&term).unwrap(),
        Expr::Sort(Sort::Prop)
    ));
    assert_eq!(kernel.normalization.whnf_depth, 2);

    kernel.budget.remaining = 8;
    assert_eq!(
        kernel.whnf(&term).unwrap_err(),
        "logical checking resource limit: incomplete"
    );
    assert_eq!(kernel.normalization.whnf_depth, 2);
}

#[test]
fn conversion_reports_depth_exhaustion_and_restores_the_limit() {
    let mut term = Expr::Sort(Sort::Type(Level::number(0)));
    for _ in 0..5 {
        term = Expr::Product(vec![term]);
    }
    let other = term.clone();
    let mut kernel = Kernel::new();
    kernel.normalization.conversion_depth = 3;
    kernel.enable_cache_stats();
    assert_eq!(
        kernel.equal(&term, &other).unwrap_err(),
        CONVERSION_DEPTH_LIMIT
    );
    assert_eq!(kernel.normalization.conversion_depth, 3);
    let first = kernel.cache_stats().unwrap().conversion_depth;
    assert_eq!(first.outside_worklist, 1);
    assert!(first.first_outside_worklist.is_some());
    assert_eq!(first.in_worklist, 0);
    let trace = first.last_outside_worklist_trace.unwrap();
    assert_eq!(Some(trace.leaf), first.first_outside_worklist);
    assert_eq!(trace.propagated_calls, 3);
    assert!(trace.callers[0].is_some());
    assert!(trace.callers[1].is_some());
    assert!(trace.callers[2].is_none());

    kernel.policy.comparing_applications = true;
    assert_eq!(
        kernel.equal(&term, &other).unwrap_err(),
        CONVERSION_DEPTH_LIMIT
    );
    let summary = kernel.cache_stats().unwrap().conversion_depth;
    assert_eq!(summary.outside_worklist, 1);
    assert_eq!(summary.first_outside_worklist, first.first_outside_worklist);
    assert_eq!(summary.in_worklist, 1);
    assert!(summary.first_in_worklist.is_some());
    assert_eq!(summary.last_outside_worklist_trace, Some(trace));
    assert!(kernel.equal(&prop(), &prop()).unwrap());
}

#[test]
fn a_forwarding_lean_definition_can_match_its_target_without_evaluating_it() {
    let proposition = Expr::Global("p".into(), vec![], Arc::new(prop()), None);
    let domain = Box::new(prop());
    let ty = Arc::new(Expr::Pi(1, domain.clone().into(), domain.clone().into()));
    let mut target = Expr::Lambda(1, domain.clone().into(), shared_var(1));
    for i in 0..96 {
        target = Expr::Global(
            format!("target{i}"),
            vec![],
            ty.clone(),
            Some(Arc::new(target)),
        );
    }
    let alias = Expr::Global(
        "forward".into(),
        vec![],
        ty,
        Some(Arc::new(Expr::Lambda(
            2,
            domain.into(),
            Arc::new(apply(target.clone(), Expr::Var(2))),
        ))),
    );
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.budget.remaining = 64;
    assert!(
        kernel
            .equal(
                &apply(alias, proposition.clone()),
                &apply(target, proposition)
            )
            .unwrap()
    );
}

#[test]
fn alpha_comparison_reuses_shared_syntax_under_identical_binders() {
    let sort = Expr::Sort(Sort::Lean(Level::number(1)));
    let ty = Expr::Global("A".into(), vec![], Arc::new(sort), None);
    let combine_type = Expr::Pi(
        3,
        Arc::new(ty.clone()),
        Arc::new(Expr::Pi(4, Arc::new(ty.clone()), Arc::new(ty.clone()))),
    );
    let combine = Arc::new(Expr::Global(
        "combine".into(),
        vec![],
        Arc::new(combine_type),
        None,
    ));
    let variable = Arc::new(Expr::Var(1));
    let pair = |value: Arc<Expr>| {
        Expr::Apply(Arc::new(Expr::Apply(combine.clone(), value.clone())), value)
    };
    let mut shared = variable.clone();
    for _ in 0..12 {
        shared = Arc::new(pair(shared));
    }
    let term = || Expr::Lambda(1, Arc::new(ty.clone()), Arc::new(shared.as_ref().clone()));
    let mut kernel = Kernel::new();
    kernel.budget.remaining = 8;
    assert!(kernel.equal(&term(), &term()).unwrap());

    let body = pair(variable);
    let term = |outer, inner| {
        Expr::Lambda(
            outer,
            Arc::new(ty.clone()),
            Arc::new(Expr::Lambda(
                inner,
                Arc::new(ty.clone()),
                Arc::new(body.clone()),
            )),
        )
    };
    assert!(!Kernel::new().equal(&term(1, 2), &term(2, 1)).unwrap());
}

#[test]
fn alpha_equal_calls_do_not_unfold_transparent_alias_chains() {
    let p = Expr::Global("P".into(), vec![], Arc::new(prop()), None);
    let ty = Arc::new(Expr::Pi(10, Arc::new(p.clone()), Arc::new(p.clone())));
    let mut function = Expr::Lambda(10, Arc::new(p.clone()), shared_var(10));
    for alias in 0..48 {
        function = Expr::Global(
            format!("alias{alias}"),
            vec![],
            ty.clone(),
            Some(Arc::new(function)),
        );
    }
    let left = Expr::Lambda(
        19,
        Arc::new(p.clone()),
        Arc::new(apply(function.clone(), Expr::Var(19))),
    );
    let right = Expr::Lambda(20, Arc::new(p), Arc::new(apply(function, Expr::Var(20))));
    let mut kernel = Kernel::new();
    kernel.budget.remaining = 16;
    assert!(kernel.equal(&left, &right).unwrap());
}

#[test]
fn lean_paired_beta_preserves_free_arguments_and_compares_the_results() {
    let sort = Expr::Sort(Sort::Lean(Level::number(1)));
    let ty = Expr::Global("Data".into(), vec![], Arc::new(sort), None);
    let ty = Arc::new(ty);
    let left = apply(Expr::Lambda(10, ty.clone(), shared_var(10)), Expr::Var(2));
    let right = |result| {
        apply(
            Expr::Lambda(11, ty.clone(), shared_var(result)),
            Expr::Var(2),
        )
    };
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut context = KernelContext::from([(2, ty.as_ref().clone()), (3, ty.as_ref().clone())]);
    assert!(kernel.compare_beta_heads(&left, &right(2), &mut context));
    assert!(!kernel.compare_beta_heads(&left, &right(3), &mut context));
}

#[test]
fn lean_projection_congruence_compares_receivers_after_a_shared_prefix() {
    let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let data = Expr::Global("Data".into(), vec![], sort.clone(), None);
    let record = Expr::Global("Record".into(), vec![], sort, None);
    let data = Arc::new(data);
    let constructor_type = Expr::Pi(1, data.clone(), Arc::new(record.clone()));
    let metadata = Arc::new(Projection {
        family: "Record".into(),
        constructor: "Record.mk".into(),
        universes: vec![],
        parameters: 0,
        fields: 1,
        proof_only: false,
        constructor_type,
    });
    let project = |term| Expr::LeanProject(Box::new(term), 0, metadata.clone());
    let prefix = Expr::Global(
        "identity".into(),
        vec![],
        Arc::new(Expr::Pi(4, data.clone(), data.clone())),
        Some(Arc::new(Expr::Lambda(4, data, shared_var(4)))),
    );
    let left = apply(prefix.clone(), project(Expr::Var(2)));
    let right = |receiver| apply(prefix.clone(), project(receiver));
    let alias = Expr::Let(5, Box::new(record.clone()), var(2), var(5));
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut context = KernelContext::from([(2, record.clone()), (3, record)]);
    let equal = right(alias);
    let unequal = right(Expr::Var(3));
    assert!(Kernel::shared_projection_argument(&left, &equal));
    assert!(kernel.compare_deep_congruence(&left, &equal, &mut context));
    assert!(!kernel.compare_deep_congruence(&left, &unequal, &mut context));
}

#[test]
fn alpha_equivalence_preserves_binding_order_not_spelling() {
    for x in 0..12 {
        for y in 20..32 {
            let a = Expr::Pi(
                x,
                Arc::new(prop()),
                Arc::new(Expr::Pi(x + 1, shared_var(x), shared_var(x + 1))),
            );
            let b = Expr::Pi(
                y,
                Arc::new(prop()),
                Arc::new(Expr::Pi(y + 1, shared_var(y), shared_var(y + 1))),
            );
            assert!(Kernel::new().equal(&a, &b).unwrap());
            let wrong = Expr::Pi(
                y,
                Arc::new(prop()),
                Arc::new(Expr::Pi(y + 1, shared_var(y), shared_var(y))),
            );
            assert!(!Kernel::new().equal(&a, &wrong).unwrap());
        }
    }
}
#[test]
fn opaque_theorems_do_not_delta_reduce_and_exhaustion_is_an_error() {
    let a = Expr::Global("a".into(), vec![], Arc::new(prop()), None);
    let b = Expr::Global("b".into(), vec![], Arc::new(prop()), None);
    assert!(!Kernel::new().equal(&a, &b).unwrap());
    assert!(
        {
            let mut exhausted = Kernel::new();
            exhausted.budget.remaining = 0;
            exhausted
        }
        .equal(&a, &a)
        .unwrap_err()
        .contains("incomplete")
    );
    assert!(
        {
            let mut exhausted = Kernel::new();
            exhausted.budget.remaining = 0;
            exhausted
        }
        .equal(&a, &b)
        .unwrap_err()
        .contains("incomplete")
    );
}
