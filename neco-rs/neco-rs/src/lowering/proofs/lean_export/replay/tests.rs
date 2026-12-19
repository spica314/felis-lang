use super::*;

#[test]
fn deep_ordinary_theorem_budget_accounts_for_physical_expansion() {
    let selected = |depth, nodes| {
        theorem_body_checking_budget(depth, nodes, MAX_THEOREM_BODY_MATERIALIZATIONS, false, None)
    };
    let depth = LARGE_ORDINARY_THEOREM_BODY_DEPTH;
    let nodes = MAX_THEOREM_BODY_MATERIALIZATIONS / 2;
    assert!(selected(depth - 1, nodes).is_none());
    assert!(selected(depth, nodes - 1).is_none());
    assert!(matches!(
        selected(depth, nodes),
        Some(LeanTheoremBudget::Deep)
    ));
    assert!(matches!(
        selected(STANDARD_THEOREM_BODY_DEPTH + 1, 1),
        Some(LeanTheoremBudget::Deep),
    ));
}

#[test]
fn deep_shared_ordinary_theorem_budget_requires_all_expansion_bounds() {
    let selected = |depth, nodes, occurrences| {
        theorem_body_checking_budget(
            depth,
            nodes,
            MAX_THEOREM_BODY_MATERIALIZATIONS,
            false,
            Some(occurrences),
        )
    };
    let depth = DEEP_SHARED_ORDINARY_THEOREM_BODY_DEPTH;
    let nodes = DEEP_SHARED_ORDINARY_THEOREM_BODY_MATERIALIZATIONS;
    let occurrences = DEEP_SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES;
    assert!(selected(depth - 1, nodes, occurrences).is_none());
    assert!(selected(depth, nodes - 1, occurrences).is_none());
    assert!(selected(depth, nodes, occurrences - 1).is_none());
    assert!(selected(depth, nodes, MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES + 1).is_none());
    assert!(matches!(
        selected(depth, nodes, occurrences),
        Some(LeanTheoremBudget::DeepSharedOrdinary),
    ));
}

#[test]
fn shared_ordinary_theorem_budget_requires_large_physical_and_logical_expansions() {
    let select = |depth, nodes, occurrences| {
        theorem_body_checking_budget(
            depth,
            nodes,
            MAX_THEOREM_BODY_MATERIALIZATIONS,
            false,
            occurrences,
        )
    };
    let depth = SHARED_ORDINARY_THEOREM_BODY_DEPTH;
    let nodes = SHARED_ORDINARY_THEOREM_BODY_MATERIALIZATIONS;
    let occurrences = SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES;
    assert!(matches!(
        select(depth - 1, nodes, Some(occurrences)),
        Some(LeanTheoremBudget::ShallowSharedOrdinary),
    ));
    assert!(select(depth, nodes - 1, Some(occurrences)).is_none());
    assert!(select(depth, nodes, Some(occurrences - 1)).is_none());
    assert!(select(depth, nodes, None).is_none());
    assert!(matches!(
        select(depth, nodes, Some(occurrences)),
        Some(LeanTheoremBudget::SharedOrdinary),
    ));
}

#[test]
fn larger_proactive_body_indexes_raw_ids_without_enabling_dense_checking() {
    let size = LeanRawExpressionSize {
        distinct_nodes: 330_902,
        logical_occurrences_le: [4_057_353_819, 0, 0, 0, 0],
    };
    assert_eq!(proactive_body_import_shapes(size), Some((330_902, false)));
    assert_eq!(
        proactive_body_import_shapes(LeanRawExpressionSize {
            distinct_nodes: MAX_THEOREM_BODY_MATERIALIZATIONS,
            ..size
        }),
        Some((MAX_WIDE_BODY_IMPORT_SHAPE_NODES, true)),
    );
    assert_eq!(
        proactive_body_import_shapes(LeanRawExpressionSize {
            distinct_nodes: MAX_LARGE_DENSE_BODY_MATERIALIZATIONS + 1,
            ..size
        }),
        None,
    );
}

#[test]
fn dense_body_budgets_are_bounded_by_graph_and_occurrence_counts() {
    let budgets = |distinct_nodes, occurrences| {
        dense_body_budgets(LeanRawExpressionSize {
            distinct_nodes,
            logical_occurrences_le: [occurrences, 0, 0, 0, 0],
        })
    };
    let medium = MAX_THEOREM_BODY_MATERIALIZATIONS;
    let large = MAX_LARGE_DENSE_BODY_MATERIALIZATIONS;
    assert_eq!(budgets(MIN_DENSE_BODY_RAW_NODES - 1, 1), None);
    assert_eq!(
        budgets(MIN_DENSE_BODY_RAW_NODES, 1),
        Some((medium, MAX_WIDE_BODY_IMPORT_SHAPE_NODES)),
    );
    assert_eq!(
        budgets(medium, MAX_MEDIUM_DENSE_BODY_OCCURRENCES - 1),
        Some((medium, MAX_WIDE_BODY_IMPORT_SHAPE_NODES))
    );
    assert_eq!(budgets(medium, MAX_MEDIUM_DENSE_BODY_OCCURRENCES), None);
    assert_eq!(
        budgets(large, MAX_LARGE_DENSE_BODY_OCCURRENCES - 1),
        Some((large, MAX_LARGE_DENSE_IMPORT_SHAPE_NODES))
    );
    assert_eq!(budgets(large, MAX_LARGE_DENSE_BODY_OCCURRENCES), None);
    assert_eq!(
        budgets(large + 1, MAX_LARGE_DENSE_BODY_OCCURRENCES - 1),
        None
    );
}

#[test]
fn theorem_application_sharing_preserves_scope_and_the_unshared_budget() {
    let mut replay = Replay::new(&[]);
    for expression in [
        Expression::Bound(2),
        Expression::Bound(0),
        Expression::Apply {
            function: 0,
            argument: 1,
        },
    ] {
        replay.push_expression(expression);
    }
    let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
    let mut parse = |outer, middle, inner| {
        let ExpansionNode::Shared(term) = replay
            .expression_node(
                2,
                &[],
                &mut vec![outer, middle, inner],
                MAX_DEPTH,
                &mut expansion,
                false,
            )
            .unwrap()
        else {
            panic!("expected application");
        };
        let Expr::Apply(f, a) = term.as_ref() else {
            panic!("expected application");
        };
        assert!(matches!(f.as_ref(), Expr::Var(id) if *id == outer));
        assert!(matches!(a.as_ref(), Expr::Var(id) if *id == inner));
        term
    };
    let first = parse(40, 45, 50);
    assert!(Arc::ptr_eq(&first, &parse(40, 45, 50)));
    assert!(Arc::ptr_eq(&first, &parse(40, 46, 50)));
    assert!(!Arc::ptr_eq(&first, &parse(40, 45, 51)));
    assert!(!Arc::ptr_eq(&first, &parse(41, 45, 50)));
    assert_eq!(expansion.term_visits, 11);
    assert_eq!(MAX_THEOREM_BODY_MATERIALIZATIONS - expansion.term_nodes, 7);
    assert_eq!(MAX_UNSHARED_THEOREM_NODES - expansion.unshared_nodes, 15);
}

#[test]
fn theorem_applications_reuse_expansion_across_irrelevant_outer_binders() {
    let mut replay = Replay::new(&[]);
    for expression in [
        Expression::Bound(1),
        Expression::Sort(0),
        Expression::Lambda(super::super::Binder {
            name: 0,
            ty: 1,
            body: 0,
            info: super::super::BinderInfo::Default,
        }),
        Expression::Apply {
            function: 2,
            argument: 1,
        },
    ] {
        replay.push_expression(expression);
    }

    let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
    let mut expand =
        |mut binders| replay.expression(3, &[], &mut binders, MAX_DEPTH, &mut expansion);
    let (Expr::Apply(first, _), Expr::Apply(reused, _), Expr::Apply(distinct, _)) = (
        expand(vec![7, 99]).unwrap(),
        expand(vec![8, 9, 99]).unwrap(),
        expand(vec![8, 9, 100]).unwrap(),
    ) else {
        panic!("expected three applications");
    };
    assert!(Arc::ptr_eq(&first, &reused));
    assert!(!Arc::ptr_eq(&first, &distinct));
    assert!(
        matches!(first.as_ref(), Expr::Lambda(_, _, body) if matches!(body.as_ref(), Expr::Var(99)))
    );
    assert!(
        matches!(distinct.as_ref(), Expr::Lambda(_, _, body) if matches!(body.as_ref(), Expr::Var(100)))
    );
    assert_eq!(
        expand(vec![]).unwrap_err(),
        "out-of-scope de Bruijn variable"
    );
}

#[test]
fn proactive_import_shapes_preserve_existing_raw_entries() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Bound(0));
    replay.push_expression(Expression::Bound(1));
    replay.push_expression(Expression::Apply {
        function: 0,
        argument: 0,
    });
    replay.push_expression(Expression::Apply {
        function: 1,
        argument: 1,
    });
    let mut expansion = Expansion::theorem_body(MIN_PROACTIVE_IMPORT_SHAPE_OCCURRENCES + 10);
    let ExpansionNode::Shared(first) = replay
        .expression_node(2, &[], &mut vec![10], 2, &mut expansion, true)
        .unwrap()
    else {
        panic!("expected shared application");
    };
    assert!(expansion.import_shapes.is_none());

    expansion.term_nodes =
        MAX_THEOREM_BODY_MATERIALIZATIONS - MIN_PROACTIVE_IMPORT_SHAPE_MATERIALIZATIONS;
    expansion.unshared_nodes = 10;
    let ExpansionNode::Shared(same_raw) = replay
        .expression_node(2, &[], &mut vec![10], 2, &mut expansion, true)
        .unwrap()
    else {
        panic!("expected shared application");
    };
    assert!(Arc::ptr_eq(&first, &same_raw));
    assert!(expansion.import_shapes.is_none());
    replay
        .expression_node(3, &[], &mut vec![10, 11], 2, &mut expansion, true)
        .unwrap();
    assert!(expansion.import_shapes.is_some());
}

#[test]
fn proactive_import_shapes_can_reuse_the_earlier_census() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
    expansion.body_census = Some(BodyOccurrenceCensus::Counted(Some(LeanRawExpressionSize {
        distinct_nodes: 64,
        logical_occurrences_le: [MAX_UNSHARED_THEOREM_NODES as u64 + 1, 0, 0, 0, 0],
    })));
    expansion.term_nodes =
        MAX_THEOREM_BODY_MATERIALIZATIONS - MIN_PROACTIVE_IMPORT_SHAPE_MATERIALIZATIONS;
    expansion.unshared_nodes = 100;
    assert!(matches!(
        replay.expansion_key(0, &[], &mut expansion).unwrap(),
        Some(ExpansionKey::Shape(..)),
    ));
    assert!(expansion.prechecked_occurrences);
    assert_eq!(expansion.unshared_nodes, 100);
}

#[test]
fn import_shapes_preserve_scope_and_raw_accounting() {
    let mut replay = Replay::new(&[]);
    for term in [
        Expression::Bound(0),
        Expression::Bound(1),
        Expression::Bound(2),
        Expression::Apply {
            function: 0,
            argument: 1,
        },
        Expression::Apply {
            function: 1,
            argument: 2,
        },
        Expression::Apply {
            function: 2,
            argument: 1,
        },
    ] {
        replay.push_expression(term);
    }
    let mut expansion = Expansion::theorem_body_with_import_shapes(9);
    let mut expand = |id, binders: &[u64], depth| {
        replay.expression_node(id, &[], &mut binders.to_vec(), depth, &mut expansion, true)
    };
    let ExpansionNode::Shared(first) = expand(3, &[10, 11], 2).unwrap() else {
        panic!("expected application");
    };
    let ExpansionNode::Shared(shifted) = expand(4, &[10, 11, 12], 2).unwrap() else {
        panic!("expected application");
    };
    let ExpansionNode::Shared(reversed) = expand(5, &[10, 11, 12], 2).unwrap() else {
        panic!("expected application");
    };
    assert!(Arc::ptr_eq(&first, &shifted));
    assert!(!Arc::ptr_eq(&first, &reversed));
    assert_eq!(expansion.term_visits, 7);
    assert_eq!(expansion.unshared_nodes, 0);
    assert_eq!(MAX_THEOREM_BODY_MATERIALIZATIONS - expansion.term_nodes, 4);

    let mut limited = Expansion::theorem_body_with_import_shapes(9);
    limited.term_visit_limit = 2;
    let error = replay
        .expression(3, &[], &mut vec![10, 11], 2, &mut limited)
        .unwrap_err();
    assert_eq!(error, "Lean replay expansion limit exceeded (term visits)");
    assert_eq!(limited.term_visits, 2);

    expansion.unshared_nodes = 10;
    assert!(matches!(
        replay.expression_node(4, &[], &mut vec![10, 11, 12], 1, &mut expansion, true),
        Err(e) if e.contains("depth limit")
    ));
    assert!(matches!(
        replay.expression_node(4, &[], &mut vec![10, 11], 2, &mut expansion, true),
        Err(e) if e == "out-of-scope de Bruijn variable"
    ));
    expansion.unshared_nodes = 2;
    assert!(matches!(
        replay.expression_node(4, &[], &mut vec![10, 11, 12], 2, &mut expansion, true),
        Err(e) if e.contains("expression occurrences")
    ));
}

#[test]
fn import_shape_binders_keep_the_local_slot_separate() {
    let mut replay = Replay::new(&[]);
    for term in [
        Expression::Sort(0),
        Expression::Bound(0),
        Expression::Bound(1),
        Expression::Bound(2),
        Expression::Apply {
            function: 1,
            argument: 2,
        },
        Expression::Apply {
            function: 1,
            argument: 3,
        },
        Expression::Apply {
            function: 2,
            argument: 1,
        },
    ] {
        replay.push_expression(term);
    }
    for body in [4, 5, 6] {
        replay.push_expression(Expression::Lambda(super::super::Binder {
            name: 0,
            ty: 0,
            body,
            info: super::super::BinderInfo::Default,
        }));
    }
    let mut expansion = Expansion::theorem_body_with_import_shapes(15);
    let mut expand = |id, binders: &[u64]| {
        replay.expression_node(id, &[], &mut binders.to_vec(), 3, &mut expansion, true)
    };
    let ExpansionNode::Shared(first) = expand(7, &[10]).unwrap() else {
        panic!("expected lambda");
    };
    let ExpansionNode::Shared(shifted) = expand(8, &[10, 11]).unwrap() else {
        panic!("expected lambda");
    };
    let ExpansionNode::Shared(swapped) = expand(9, &[10]).unwrap() else {
        panic!("expected lambda");
    };
    assert!(Arc::ptr_eq(&first, &shifted));
    assert!(!Arc::ptr_eq(&first, &swapped));
    assert_eq!(expansion.unshared_nodes, 0);
}

#[test]
fn import_shape_falls_back_for_high_masks_or_incomplete_walk() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    replay.push_expression(Expression::Bound(127));
    replay.push_expression(Expression::Apply {
        function: 0,
        argument: 1,
    });
    replay.push_expression(Expression::Apply {
        function: 0,
        argument: 0,
    });
    replay.push_expression(Expression::Metadata {
        expression: 0,
        data: JsonValue::Object(Vec::new()),
    });
    replay.push_expression(Expression::Apply {
        function: 4,
        argument: 0,
    });
    let mut expansion = Expansion::theorem_body_with_import_shapes(20);
    let scope = (0..128).collect::<Vec<_>>();
    assert!(
        replay
            .expansion_key(2, &scope, &mut expansion)
            .unwrap()
            .is_none()
    );
    expansion.binder_scope = Some(128);
    assert!(matches!(
        replay.expansion_key(2, &scope, &mut expansion).unwrap(),
        Some(ExpansionKey::Scope(2, 128)),
    ));
    assert!(matches!(
        replay.expansion_key(5, &[], &mut expansion).unwrap(),
        Some(ExpansionKey::Imports(5, bindings)) if bindings.is_empty(),
    ));
    assert!(ImportShapes::default().shape(&replay, 3, 1, None).is_none());
    assert!(ImportShapes::default().shape(&replay, 3, 2, None).is_some());
}

#[test]
fn theorem_application_variables_share_by_resolved_binder() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Bound(0));
    replay.push_expression(Expression::Bound(1));
    let mut expansion = Expansion::theorem_body(4);

    let mut visit = |id, binders: &[u64], depth, keep_shared| {
        replay.expression_node(
            id,
            &[],
            &mut binders.to_vec(),
            depth,
            &mut expansion,
            keep_shared,
        )
    };
    let ExpansionNode::Shared(first) = visit(0, &[10], 2, true).unwrap() else {
        panic!("expected shared variable");
    };
    let ExpansionNode::Shared(outer) = visit(1, &[10, 11], 1, true).unwrap() else {
        panic!("expected shared variable");
    };
    let ExpansionNode::Shared(inner) = visit(0, &[10, 11], 1, true).unwrap() else {
        panic!("expected shared variable");
    };
    assert!(Arc::ptr_eq(&first, &outer));
    assert!(matches!(inner.as_ref(), Expr::Var(11)));
    assert!(!Arc::ptr_eq(&outer, &inner));
    assert!(matches!(
        visit(1, &[10, 11], 1, false).unwrap(),
        ExpansionNode::Owned(Expr::Var(10))
    ));
    assert!(matches!(visit(0, &[10], 0, true), Err(e) if e.contains("depth limit")));
    assert!(matches!(visit(0, &[10], 1, true), Err(e) if e.contains("expression occurrences")));
    assert_eq!(expansion.term_visits, 5);
    assert_eq!(MAX_THEOREM_BODY_MATERIALIZATIONS - expansion.term_nodes, 3);

    let mut ordinary_type = Expansion::theorem_type();
    assert!(matches!(
        replay
            .expression_node(0, &[], &mut vec![10], 1, &mut ordinary_type, true)
            .unwrap(),
        ExpansionNode::Owned(Expr::Var(10))
    ));
}

#[test]
fn theorem_binder_sharing_reuses_the_local_binder_and_charges_all_occurrences() {
    let mut replay = Replay::new(&[]);
    for expression in [
        Expression::Sort(0),
        Expression::Bound(0),
        Expression::Bound(1),
        Expression::Apply {
            function: 2,
            argument: 1,
        },
        Expression::Lambda(super::super::Binder {
            name: 0,
            ty: 0,
            body: 3,
            info: super::super::BinderInfo::Default,
        }),
        Expression::Apply {
            function: 4,
            argument: 4,
        },
    ] {
        replay.push_expression(expression);
    }
    let mut expansion = Expansion::theorem_body(11);
    let Expr::Apply(left, right) = replay
        .expression(5, &[], &mut vec![99], MAX_DEPTH, &mut expansion)
        .unwrap()
    else {
        panic!("expected application");
    };
    let lambda = |term: &Expr| match term {
        Expr::Lambda(binder, _, body) => {
            let Expr::Apply(outer, inner) = body.as_ref() else {
                panic!("expected application in lambda");
            };
            assert!(matches!(outer.as_ref(), Expr::Var(99)));
            assert!(matches!(inner.as_ref(), Expr::Var(id) if id == binder));
            (*binder, inner.clone())
        }
        _ => panic!("expected lambda"),
    };
    let (left_binder, left_body) = lambda(&left);
    let (right_binder, right_body) = lambda(&right);
    assert_eq!(left_binder, right_binder);
    assert!(Arc::ptr_eq(&left, &right));
    assert!(Arc::ptr_eq(&left_body, &right_body));
    assert_eq!(expansion.term_visits, 7);
    assert_eq!(MAX_THEOREM_BODY_MATERIALIZATIONS - expansion.term_nodes, 6);
    assert_eq!(expansion.unshared_nodes, 0);

    let mut bounds = Expansion::theorem_body(25);
    replay
        .expression(4, &[], &mut vec![99], MAX_DEPTH, &mut bounds)
        .unwrap();
    assert_eq!(
        replay
            .expression(4, &[], &mut vec![99], 2, &mut bounds)
            .unwrap_err(),
        "Lean replay expression depth limit exceeded"
    );
    assert_eq!(
        replay
            .expression(4, &[], &mut vec![], MAX_DEPTH, &mut bounds)
            .unwrap_err(),
        "out-of-scope de Bruijn variable"
    );
}

#[test]
fn deep_binder_imports_share_only_in_the_same_full_scope() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    replay.push_expression(Expression::Bound(128));
    replay.push_expression(Expression::Apply {
        function: 1,
        argument: 1,
    });
    replay.push_expression(Expression::Apply {
        function: 2,
        argument: 2,
    });
    let lambda = |body| {
        Expression::Lambda(super::super::Binder {
            name: 0,
            ty: 0,
            body,
            info: super::super::BinderInfo::Default,
        })
    };
    let mut prefix = 3;
    for _ in 0..128 {
        replay.push_expression(lambda(prefix));
        prefix += 1;
    }
    replay.push_expression(lambda(prefix));
    replay.push_expression(lambda(prefix));
    replay.push_expression(Expression::Apply {
        function: prefix + 1,
        argument: prefix + 2,
    });
    let Expr::Apply(first, second) = replay
        .expression(
            prefix + 3,
            &[],
            &mut vec![],
            MAX_THEOREM_BODY_DEPTH,
            &mut Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES),
        )
        .unwrap()
    else {
        panic!("expected the two scopes");
    };
    let imported = |mut term: &Expr| {
        let Expr::Lambda(outer, _, _) = term else {
            panic!("expected the outer binder");
        };
        for _ in 0..129 {
            let Expr::Lambda(_, _, body) = term else {
                panic!("expected a binder");
            };
            term = body;
        }
        let Expr::Apply(left, right) = term else {
            panic!("expected the shared term");
        };
        assert!(Arc::ptr_eq(left, right));
        let Expr::Apply(variable, _) = left.as_ref() else {
            panic!("expected the imported variable");
        };
        assert!(matches!(variable.as_ref(), Expr::Var(id) if id == outer));
        *outer
    };
    assert_ne!(imported(&first), imported(&second));
}

#[test]
fn owned_let_bodies_do_not_cache_their_boxed_suffixes() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    for body in 0..256 {
        replay.push_expression(Expression::Let {
            name: 0,
            ty: 0,
            value: 0,
            body,
            nondependent: true,
        });
    }
    let mut expansion = Expansion::theorem_body(769);
    replay
        .expression(
            256,
            &[],
            &mut vec![],
            MAX_THEOREM_BODY_DEPTH,
            &mut expansion,
        )
        .unwrap();
    assert_eq!(expansion.term_visits, 769);
    assert!(expansion.memo.as_ref().unwrap().is_empty());
}

#[test]
fn theorem_applications_reuse_expansion_only_with_sufficient_depth() {
    let mut replay = Replay::new(&[]);
    replay.levels.push(Some(ExportLevel::Succ(0)));
    for expression in [
        Expression::Sort(1),
        Expression::Sort(0),
        Expression::Apply {
            function: 0,
            argument: 1,
        },
        Expression::Apply {
            function: 2,
            argument: 1,
        },
    ] {
        replay.push_expression(expression);
    }
    let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
    let mut expand = |id, depth| replay.expression(id, &[], &mut Vec::new(), depth, &mut expansion);
    let (Expr::Apply(first, _), Expr::Apply(reused, _)) =
        (expand(2, 6).unwrap(), expand(2, 4).unwrap())
    else {
        panic!("expected two expansions of the same application");
    };
    assert!(Arc::ptr_eq(&first, &reused));
    assert!(expand(2, 3).unwrap_err().contains("depth limit"));
    expand(3, 5).unwrap();
    assert!(expand(3, 4).unwrap_err().contains("depth limit"));
}

#[test]
fn theorem_proof_universe_visits_have_a_separate_bound() {
    let mut replay = Replay::new(&[]);
    for previous in 0..15 {
        replay
            .levels
            .push(Some(ExportLevel::Max(previous, previous)));
    }
    let mut body = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
    assert_eq!(
        replay.level(14, &[], MAX_DEPTH, &mut body).unwrap(),
        Level::number(0)
    );
    assert_eq!(body.universe_nodes, 1);
    assert_eq!(body.universe_normalizations, 15);

    for (id, mut expansion) in [
        (15, Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES)),
        (14, Expansion::theorem_type()),
    ] {
        assert_eq!(
            replay
                .expression_level(id, &[], MAX_DEPTH, &mut expansion)
                .unwrap_err(),
            "Lean replay universe level expansion limit exceeded"
        );
    }
}

#[test]
fn theorem_proof_reuses_a_whole_normalized_level_in_its_own_budget() {
    let mut replay = Replay::new(&[]);
    for previous in 0..4 {
        replay
            .levels
            .push(Some(ExportLevel::Max(previous, previous)));
    }
    let mut body = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
    body.universe_memo_uses_remaining = Some(2);
    assert_eq!(
        replay
            .expression_level(4, &[], MAX_DEPTH, &mut body)
            .unwrap(),
        Level::number(0),
    );
    let remaining = body.universe_nodes;
    assert_eq!(remaining, MAX_THEOREM_BODY_UNIVERSE_NODES - 31);
    for _ in 0..2 {
        assert_eq!(
            replay
                .expression_level(4, &[], MAX_DEPTH, &mut body)
                .unwrap(),
            Level::number(0),
        );
    }
    assert_eq!(body.universe_nodes, remaining);
    assert_eq!(body.universe_normalizations, 5);
    assert_eq!(
        replay
            .expression_level(4, &[], MAX_DEPTH, &mut body)
            .unwrap_err(),
        UNIVERSE_LIMIT,
    );
}

#[test]
fn expanded_universe_memo_checks_depth_and_parameter_scope() {
    let mut replay = Replay::new(&[]);
    replay.levels.push(Some(ExportLevel::Param(2)));
    replay.levels.push(Some(ExportLevel::Succ(1)));
    replay.push_expression(Expression::Sort(2));
    let mut body = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
    let fields = [JsonEntry {
        key: "value".into(),
        value: JsonValue::Number("0".into()),
    }];
    replay
        .expand_term(&fields, "value", &[2], &mut body)
        .unwrap();
    assert_eq!(
        replay.expression_level(2, &[2], 1, &mut body).unwrap_err(),
        "Lean replay expression depth limit exceeded"
    );
    assert_eq!(
        replay
            .expand_term(&fields, "value", &[3], &mut body)
            .unwrap_err(),
        "undeclared universe parameter ID 2"
    );
    let wide_parameters = (2..514).rev().collect::<Vec<_>>();
    replay
        .expand_term(&fields, "value", &wide_parameters, &mut body)
        .unwrap();
    assert_eq!(body.universe_parameter_ids.as_ref().unwrap().len(), 512);
    let other_parameters = (3..515).collect::<Vec<_>>();
    assert_eq!(
        replay
            .expand_term(&fields, "value", &other_parameters, &mut body)
            .unwrap_err(),
        "undeclared universe parameter ID 2"
    );
    replay
        .expand_term(&fields, "value", &[2], &mut body)
        .unwrap();
    assert!(body.universe_parameter_ids.is_none());
}

#[test]
fn deep_compact_ordinary_budget_requires_depth_and_sharing() {
    let budget = |depth, nodes, occurrences| {
        theorem_body_checking_budget(
            depth,
            nodes,
            MAX_THEOREM_BODY_MATERIALIZATIONS,
            false,
            Some(occurrences),
        )
    };
    assert!(matches!(
        budget(957, 30_835, 233_994_803),
        Some(LeanTheoremBudget::DeepCompactOrdinary)
    ));
    for (depth, nodes, occurrences) in [
        (767, 30_835, 233_994_803),
        (957, 24_575, 233_994_803),
        (
            957,
            30_835,
            DEEP_SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES - 1,
        ),
    ] {
        assert!(budget(depth, nodes, occurrences).is_none());
    }
    assert!(matches!(
        budget(957, 32_768, 233_994_803),
        Some(LeanTheoremBudget::DeepSharedOrdinary)
    ));
}

#[test]
fn theorem_body_depth_budget_allows_longer_application_chains() {
    let deepest_spine = MAX_THEOREM_BODY_DEPTH as u32 - 2;
    for nest_argument in [false, true] {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        // The deepest sort and its universe use two visits after the chain.
        for previous in 0..=deepest_spine {
            let (function, argument) = if nest_argument {
                (0, previous)
            } else {
                (previous, 0)
            };
            replay.push_expression(Expression::Apply { function, argument });
        }
        let mut expand = |id: u32, mut expansion| {
            let fields = [JsonEntry {
                key: "value".into(),
                value: JsonValue::Number(id.to_string()),
            }];
            replay.expand_term(&fields, "value", &[], &mut expansion)
        };
        let body = || Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
        assert!(expand(deepest_spine, body()).is_ok());
        for error in [
            expand(deepest_spine + 1, body()).unwrap_err(),
            expand(deepest_spine, Expansion::theorem_type()).unwrap_err(),
        ] {
            assert_eq!(error, "Lean replay expression depth limit exceeded");
        }
    }
}

#[test]
fn theorem_sharing_has_a_separate_bound_on_all_occurrences() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Bound(0));
    let last_fitting = MAX_UNSHARED_THEOREM_NODES.ilog2() - 1;
    for previous in 0..=last_fitting {
        replay.push_expression(Expression::Apply {
            function: previous,
            argument: previous,
        });
    }

    let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
    replay
        .expression(last_fitting, &[], &mut vec![99], MAX_DEPTH, &mut expansion)
        .unwrap();
    assert_eq!(
        MAX_UNSHARED_THEOREM_NODES - expansion.unshared_nodes,
        (1usize << (last_fitting + 1)) - 1,
    );
    assert!(expansion.term_visits <= 3 * last_fitting as usize + 1);

    let error = replay
        .expression(
            last_fitting + 1,
            &[],
            &mut vec![99],
            MAX_DEPTH,
            &mut Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES),
        )
        .unwrap_err();
    assert_eq!(
        error,
        "Lean replay expansion limit exceeded (expression occurrences)"
    );
    let mut explicit = Expansion::theorem_body(1_048_576);
    replay
        .expression(18, &[], &mut vec![99], MAX_DEPTH, &mut explicit)
        .unwrap();
    assert_eq!(1_048_576 - explicit.unshared_nodes, 524_287);
    assert_eq!(
        replay
            .expression(
                20,
                &[],
                &mut vec![99],
                MAX_DEPTH,
                &mut Expansion::theorem_body(1_048_576),
            )
            .unwrap_err(),
        error
    );
}

#[test]
fn wide_free_binders_preserve_live_bindings_across_shift_and_scope() {
    let mut replay = Replay::new(&[]);
    for expression in [
        Expression::Bound(176),
        Expression::Bound(0),
        Expression::Lambda(super::super::Binder {
            name: 0,
            ty: 1,
            body: 0,
            info: super::super::BinderInfo::Default,
        }),
        Expression::Bound(256),
    ] {
        replay.push_expression(expression);
    }
    let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
    expansion.wide_binders = Some(WideFreeBinderMemo::default());
    let mut binders = (0..180).collect::<Vec<_>>();
    assert!(matches!(
        replay.expansion_key(2, &binders, &mut expansion).unwrap(),
        Some(ExpansionKey::Imports(2, bindings)) if bindings == [179, 4]
    ));
    binders[8] = 999;
    assert!(matches!(
        replay.expansion_key(2, &binders, &mut expansion).unwrap(),
        Some(ExpansionKey::Imports(2, bindings)) if bindings == [179, 4]
    ));
    binders[4] = 1000;
    assert!(matches!(
        replay.expansion_key(2, &binders, &mut expansion).unwrap(),
        Some(ExpansionKey::Imports(2, bindings)) if bindings == [179, 1000]
    ));
    expansion.binder_scope = Some(42);
    assert!(matches!(
        replay.expansion_key(3, &binders, &mut expansion).unwrap(),
        Some(ExpansionKey::Scope(3, 42))
    ));
}

#[test]
fn wide_import_shapes_encode_ordered_binding_positions_and_local_slots() {
    let mut replay = Replay::new(&[]);
    for position in [127, 128, 129, 0] {
        replay.push_expression(Expression::Bound(position));
    }
    replay.push_expression(Expression::Apply {
        function: 0,
        argument: 1,
    });
    replay.push_expression(Expression::Apply {
        function: 1,
        argument: 2,
    });
    replay.push_expression(Expression::Apply {
        function: 0,
        argument: 0,
    });
    replay.push_expression(Expression::Apply {
        function: 1,
        argument: 0,
    });
    let mut wide = WideFreeBinderMemo::default();
    let mut shapes = ImportShapes::default();
    let first = shapes.shape(&replay, 4, 16, Some(&mut wide)).unwrap();
    assert_eq!(shapes.shape(&replay, 5, 16, Some(&mut wide)), Some(first));
    assert_ne!(shapes.shape(&replay, 6, 16, Some(&mut wide)), Some(first));
    assert_ne!(shapes.shape(&replay, 7, 16, Some(&mut wide)), Some(first));

    let parent = [0, 1 << 63, 0, 0];
    let imports = [1, 0, 1, 0];
    assert_eq!(
        ImportShapes::exact_slots(parent, imports, true),
        Some((1 << 127) | 1)
    );
    let overfull = [u64::MAX, u64::MAX, 1, 0];
    assert_eq!(
        ImportShapes::exact_slots(overfull, [0, 0, 1, 0], false),
        None
    );

    let mut expansion = Expansion::theorem_body_with_import_shapes(1_024);
    expansion.import_shapes.as_mut().unwrap().wide_slots = true;
    expansion.wide_binders = Some(WideFreeBinderMemo::default());
    let first_scope: Vec<_> = (0..130).collect();
    let second_scope: Vec<_> = (200..330).collect();
    let first_key = replay
        .expansion_key(4, &first_scope, &mut expansion)
        .unwrap();
    let second_key = replay
        .expansion_key(4, &second_scope, &mut expansion)
        .unwrap();
    assert!(matches!(
        (first_key, second_key),
        (Some(ExpansionKey::Shape(left, a)), Some(ExpansionKey::Shape(right, b)))
            if left == right && a == [2, 1] && b == [202, 201]
    ));
}

#[test]
fn wide_free_binders_shift_exactly_and_stop_at_bounds() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    let bound_indices = [127u32, 128, 191, 192, 255, 256];
    for index in bound_indices {
        replay.push_expression(Expression::Bound(index));
    }
    for (position, _) in bound_indices.iter().enumerate() {
        replay.push_expression(Expression::Lambda(super::super::Binder {
            name: 0,
            ty: 0,
            body: position as u32 + 1,
            info: super::super::BinderInfo::Default,
        }));
    }
    let mut memo = WideFreeBinderMemo::default();
    for (position, index) in bound_indices[..5].iter().copied().enumerate() {
        let mut expected = [0; 4];
        expected[(index - 1) as usize / 64] = 1 << ((index - 1) % 64);
        assert_eq!(memo.exact(&replay, position as u32 + 7, 8), Some(expected));
    }
    assert_eq!(memo.exact(&replay, 12, 8), None);
    assert_eq!(WideFreeBinderMemo::default().exact(&replay, 7, 1), None);
    let mut at_capacity = WideFreeBinderMemo::with_limit(1);
    assert_eq!(at_capacity.exact(&replay, 7, 8), None);
    assert_eq!(at_capacity.masks.len(), 1);
    assert_eq!(at_capacity.exact(&replay, 0, 8), Some([0; 4]));
    let mut larger = WideFreeBinderMemo::with_limit(2);
    assert_eq!(larger.exact(&replay, 7, 8), Some([0, 1 << 62, 0, 0]));
}

#[test]
fn atom_sharing_charges_both_occurrences_at_the_same_depth() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    replay.push_expression(Expression::Apply {
        function: 0,
        argument: 0,
    });
    let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
    expansion.share_atoms = true;
    let term = replay
        .expression(1, &[], &mut vec![], MAX_THEOREM_BODY_DEPTH, &mut expansion)
        .unwrap();
    let Expr::Apply(function, argument) = term else {
        panic!("application");
    };
    assert!(Arc::ptr_eq(&function, &argument));
    assert_eq!(expansion.term_visits, 3);
    assert_eq!(MAX_THEOREM_BODY_MATERIALIZATIONS - expansion.term_nodes, 2);
    assert_eq!(MAX_UNSHARED_THEOREM_NODES - expansion.unshared_nodes, 3);
}

#[test]
fn theorem_materialization_budget_allows_cached_visits() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    for previous in 0..7 {
        replay.push_expression(Expression::Apply {
            function: previous,
            argument: previous,
        });
    }
    let budget = || Expansion {
        term_nodes: 8,
        ..Expansion::theorem_body(255)
    };
    let mut expansion = budget();
    replay
        .expression(6, &[], &mut vec![], MAX_DEPTH, &mut expansion)
        .unwrap();
    assert_eq!(expansion.term_nodes, 0);
    assert_eq!(expansion.term_visits, 13);
    assert_eq!(255 - expansion.unshared_nodes, 127);

    assert_eq!(
        replay
            .expression(7, &[], &mut vec![], MAX_DEPTH, &mut budget())
            .unwrap_err(),
        "Lean replay expansion limit exceeded (term materializations)"
    );
}

#[test]
fn declaration_type_expansion_shares_subterms_and_bounds_occurrences() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    for previous in 0..24 {
        replay.push_expression(Expression::Apply {
            function: previous,
            argument: previous,
        });
    }
    replay.push_expression(Expression::Apply {
        function: 24,
        argument: 0,
    });

    assert!(
        replay
            .expression(19, &[], &mut vec![], MAX_DEPTH, &mut Expansion::term())
            .is_err()
    );
    let mut expansion = Expansion::theorem_type();
    replay
        .expression(24, &[], &mut vec![], MAX_DEPTH, &mut expansion)
        .unwrap();
    assert_eq!(expansion.unshared_nodes, 1);
    assert!(MAX_EXPANDED_NODES - expansion.term_nodes < 100);

    let error = replay
        .expression(
            25,
            &[],
            &mut vec![],
            MAX_DEPTH,
            &mut Expansion::theorem_type(),
        )
        .unwrap_err();
    assert_eq!(
        error,
        "Lean replay expansion limit exceeded (expression occurrences)"
    );

    let mut definition = Expansion::definition_type();
    replay
        .expression(22, &[], &mut vec![], MAX_DEPTH, &mut definition)
        .unwrap();
    assert_eq!(definition.unshared_nodes, 1);
    assert!(MAX_DEFINITION_NODES - definition.term_nodes < 100);
    let error = replay
        .expression(
            23,
            &[],
            &mut vec![],
            MAX_DEPTH,
            &mut Expansion::definition_type(),
        )
        .unwrap_err();
    assert_eq!(
        error,
        "Lean replay expansion limit exceeded (expression occurrences)"
    );
}

#[test]
fn transparent_body_expansion_bounds_occurrences() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    for previous in 0..24 {
        replay.push_expression(Expression::Apply {
            function: previous,
            argument: previous,
        });
    }
    let mut expand =
        |id, limit: &mut Expansion| replay.expression(id, &[], &mut vec![], MAX_DEPTH, limit);
    let mut body = Expansion::definition_body();
    expand(23, &mut body).unwrap();
    assert_eq!(
        body.unshared_nodes,
        MAX_UNSHARED_DEFINITION_BODY_NODES - ((1 << 24) - 1)
    );
    assert_eq!(
        expand(24, &mut Expansion::definition_body()).unwrap_err(),
        "Lean replay expansion limit exceeded (expression occurrences)"
    );
}

#[test]
fn compact_definition_retries_each_part_with_its_own_occurrence_bound() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    for previous in 0..28 {
        replay.push_expression(Expression::Apply {
            function: previous,
            argument: previous,
        });
    }
    let fields = |key: &str, root: usize| {
        [JsonEntry {
            key: key.into(),
            value: JsonValue::Number(root.to_string()),
        }]
    };
    for (part, key, root) in [
        (LeanDefinitionExpansionPart::Type, "type", 26),
        (LeanDefinitionExpansionPart::Body, "value", 27),
    ] {
        let (_, count) = replay
            .expand_definition_part(&fields(key, root), &[], part)
            .unwrap();
        assert_eq!(count, (1 << (root + 1)) - 1);
        assert_eq!(
            replay
                .expand_definition_part(&fields(key, root + 1), &[], part)
                .unwrap_err(),
            EXPRESSION_OCCURRENCE_LIMIT,
        );
    }
}

#[test]
fn compact_definition_visit_retry_still_bounds_scoped_materializations() {
    let balanced = |replay: &mut Replay<'_>, mut roots: Vec<u32>| {
        while roots.len() > 1 {
            roots = roots
                .chunks(2)
                .map(|pair| {
                    let [left, right] = pair else {
                        return pair[0];
                    };
                    let id = replay.expressions.len() as u32;
                    replay.push_expression(Expression::Apply {
                        function: *left,
                        argument: *right,
                    });
                    id
                })
                .collect();
        }
        roots[0]
    };
    let fields = |root: u32| {
        [JsonEntry {
            key: "value".into(),
            value: JsonValue::Number(root.to_string()),
        }]
    };
    let part = LeanDefinitionExpansionPart::Body;
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    let root = balanced(&mut replay, vec![0; 16_384]);
    assert_eq!(
        replay
            .expand_term(
                &fields(root),
                "value",
                &[],
                &mut Expansion::definition_body()
            )
            .unwrap_err(),
        TERM_VISIT_LIMIT,
    );
    let (_, occurrences) = replay
        .expand_definition_part(&fields(root), &[], part)
        .unwrap();
    assert_eq!(occurrences, 32_767);

    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    replay.push_expression(Expression::Bound(0));
    replay.push_expression(Expression::Apply {
        function: 1,
        argument: 0,
    });
    let roots = (3..5_003).collect::<Vec<_>>();
    for _ in &roots {
        replay.push_expression(Expression::Lambda(super::super::Binder {
            name: 0,
            ty: 0,
            body: 2,
            info: super::super::BinderInfo::Default,
        }));
    }
    let root = balanced(&mut replay, roots);
    let size = replay
        .raw_expression_size_bounded(root, MAX_DEFINITION_NODES)
        .unwrap();
    assert!(size.distinct_nodes < MAX_DEFINITION_NODES);
    assert_eq!(
        replay
            .expand_definition_part(&fields(root), &[], part)
            .unwrap_err(),
        TERM_MATERIALIZATION_LIMIT,
    );
}

#[test]
fn canonical_builtin_paths_keep_name_components_distinct() {
    let mut replay = Replay::new(&[]);
    let names = [
        Name::String {
            prefix: 0,
            text: "Nat".into(),
        },
        Name::String {
            prefix: 1,
            text: "pred".into(),
        },
        Name::String {
            prefix: 0,
            text: "Nat.pred".into(),
        },
        Name::String {
            prefix: 1,
            text: "7".into(),
        },
        Name::Number {
            prefix: 1,
            digits: "7".into(),
        },
    ];
    for (index, name) in names.into_iter().enumerate() {
        replay
            .consume(Record::Name(index as u32 + 1, name))
            .unwrap();
    }
    assert_eq!(replay.canonical_name_id("Nat.pred"), Some(2));
    assert_eq!(replay.canonical_name_id("Nat.7"), Some(5));
    assert_eq!(replay.canonical_name_id(r#""Nat.pred""#), None);
    assert_eq!(replay.canonical_name_id("Nat..pred"), None);
    assert_eq!(replay.canonical_name_id("Nat.succ"), None);
}

#[test]
fn gap_scan_observes_the_implicit_nat_literal_dependency() {
    let mut replay = Replay::new(&[]);
    replay
        .consume(Record::Name(
            1,
            Name::String {
                prefix: 0,
                text: "Nat".into(),
            },
        ))
        .unwrap();
    let mut gaps = gaps::GapReplay::new(NonZeroUsize::MIN);
    gaps.origins.insert(1, gaps::GapOrigins::single(12));
    replay.gaps = Some(gaps);
    replay.push_expression(Expression::Natural("0".into()));
    let result = replay
        .expression(0, &[], &mut Vec::new(), MAX_DEPTH, &mut Expansion::term())
        .map(|_| ());
    let progress = replay
        .gaps
        .as_mut()
        .unwrap()
        .progress(13, "thm", &result, 0, Duration::ZERO);
    assert!(matches!(
        progress.outcome,
        LeanGapOutcome::Blocked { first_gap: 12, .. }
    ));
}

#[test]
fn inductive_type_import_visits_shared_application_graphs_once_per_scope() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    for previous in 0..16 {
        replay.push_expression(Expression::Apply {
            function: previous,
            argument: previous,
        });
    }
    for depth in [8u32, 12, 16] {
        let occurrences = (1 << (depth + 1)) - 1;
        let fields = [JsonEntry {
            key: "type".into(),
            value: JsonValue::Number(depth.to_string()),
        }];
        let mut expanded = Expansion {
            term_nodes: occurrences,
            universe_nodes: occurrences,
            unshared_nodes: occurrences,
            ..Expansion::term()
        };
        replay
            .expand_term(&fields, "type", &[], &mut expanded)
            .unwrap();
        let mut shared = Expansion::inductive_term(occurrences);
        replay
            .expand_term(&fields, "type", &[], &mut shared)
            .unwrap();
        assert_eq!(expanded.term_visits, occurrences);
        assert!(shared.term_visits <= 4 * (depth as usize + 1));
        assert_eq!(shared.unshared_nodes, 0);
    }
}

#[test]
fn compact_inductive_type_retries_only_above_its_ordinary_limit() {
    let mut replay = Replay::new(&[]);
    replay.push_expression(Expression::Sort(0));
    for previous in 0..17 {
        replay.push_expression(Expression::Apply {
            function: previous,
            argument: previous,
        });
    }
    replay.push_expression(Expression::Apply {
        function: 16,
        argument: 0,
    });
    replay.push_expression(Expression::Apply {
        function: 17,
        argument: 16,
    });
    replay.push_expression(Expression::Apply {
        function: 19,
        argument: 0,
    });
    let fields = |root: usize| {
        [JsonEntry {
            key: "type".into(),
            value: JsonValue::Number(root.to_string()),
        }]
    };
    let (_, count, limit) = replay
        .inductive_type(&fields(16), &[], MAX_UNSHARED_INDUCTIVE_NODES)
        .unwrap();
    assert_eq!((count, limit), (131_071, MAX_UNSHARED_INDUCTIVE_NODES));
    let (_, count, limit) = replay
        .inductive_type(&fields(18), &[], MAX_UNSHARED_INDUCTIVE_NODES)
        .unwrap();
    assert_eq!((count, limit), (131_073, MAX_COMPACT_INDUCTIVE_TYPE_NODES));
    let (_, count, limit) = replay
        .inductive_type(&fields(19), &[], MAX_UNSHARED_INDUCTIVE_NODES)
        .unwrap();
    assert_eq!((count, limit), (393_215, MAX_COMPACT_INDUCTIVE_TYPE_NODES));
    assert_eq!(
        replay
            .inductive_type(&fields(20), &[], MAX_UNSHARED_INDUCTIVE_NODES)
            .unwrap_err(),
        EXPRESSION_OCCURRENCE_LIMIT,
    );
}

#[test]
fn repeated_polymorphic_constants_share_each_universe_instance() {
    let mut replay = Replay::new(&[]);
    let level = Level::variable(universe(1));
    let ty = Expr::Sort(Sort::Lean(level));
    replay
        .declarations
        .insert(2, Declaration::new(vec![1], ty, None).unwrap());
    replay.levels.push(Some(ExportLevel::Succ(0)));
    for expression in [
        Expression::Constant {
            name: 2,
            levels: vec![0],
        },
        Expression::Constant {
            name: 2,
            levels: vec![1],
        },
    ] {
        replay.push_expression(expression);
    }
    let mut expansion = Expansion {
        term_nodes: 3,
        universe_nodes: 4,
        ..Expansion::term()
    };
    let mut instance = |id| {
        let Expr::Global(_, _, ty, _) = replay
            .expression(id, &[], &mut Vec::new(), MAX_DEPTH, &mut expansion)
            .unwrap()
        else {
            panic!("expected global reference")
        };
        ty
    };
    let zero = instance(0);
    assert!(Arc::ptr_eq(&zero, &instance(0)));
    assert!(!Arc::ptr_eq(&zero, &instance(1)));
    // The source terms and level records are still charged on every visit.
    assert_eq!(expansion.term_nodes, 0);
    assert_eq!(expansion.universe_nodes, 0);
}

#[test]
fn shared_declarations_reuse_live_instances_and_recheck_universe_scope() {
    let mut replay = Replay::new(&[]);
    let ty = Expr::Sort(Sort::Lean(Level::variable(universe(1))));
    replay
        .declarations
        .insert(2, Declaration::new(vec![1], ty, None).unwrap());
    replay.levels.push(Some(ExportLevel::Param(3)));
    replay.push_expression(Expression::Constant {
        name: 2,
        levels: vec![1],
    });
    let mut expand = |parameters: &[u32]| {
        replay.expression(
            0,
            parameters,
            &mut vec![],
            MAX_DEPTH,
            &mut Expansion::theorem_type(),
        )
    };
    let Expr::Global(_, _, first, _) = expand(&[3]).unwrap() else {
        panic!("expected global reference");
    };
    let Expr::Global(_, _, next, _) = expand(&[3]).unwrap() else {
        panic!("expected global reference");
    };
    assert!(Arc::ptr_eq(&first, &next));
    assert_eq!(
        expand(&[]).unwrap_err(),
        "undeclared universe parameter ID 3"
    );
    drop((first, next));
    assert!(replay.checked_instances.entries[&0].upgrade().is_none());
}

#[test]
fn temporary_recursor_headers_do_not_enter_the_shared_instance_cache() {
    let mut replay = Replay::new(&[]);
    let ty = Expr::Sort(Sort::Lean(Level::variable(universe(1))));
    replay
        .declarations
        .insert(2, Declaration::new(vec![1], ty.clone(), None).unwrap());
    replay.push_expression(Expression::Constant {
        name: 2,
        levels: vec![0],
    });
    let header = replay
        .expression(0, &[], &mut vec![], MAX_DEPTH, &mut Expansion::term())
        .unwrap();
    replay
        .declarations
        .insert(2, Declaration::new(vec![1], ty.clone(), Some(ty)).unwrap());
    let published = replay
        .expression(
            0,
            &[],
            &mut vec![],
            MAX_DEPTH,
            &mut Expansion::theorem_type(),
        )
        .unwrap();
    assert!(matches!(header, Expr::Global(_, _, _, None)));
    assert!(matches!(published, Expr::Global(_, _, _, Some(_))));
}

#[test]
fn stored_metadata_preserves_the_inner_expression_scope() {
    let mut replay = Replay::new(&[]);
    for expression in [
        Expression::Bound(0),
        Expression::Metadata {
            expression: 0,
            data: JsonValue::Object(Vec::new()),
        },
        Expression::Sort(0),
        Expression::Lambda(super::super::Binder {
            name: 0,
            ty: 2,
            body: 1,
            info: super::super::BinderInfo::Default,
        }),
    ] {
        replay.push_expression(expression);
    }
    assert_eq!(
        [0, 1, 2, 3].map(|id| replay.free_binders.get(id)),
        [1, 1, 0, 0],
    );
    let term = replay
        .expression(
            3,
            &[],
            &mut vec![],
            MAX_DEPTH,
            &mut Expansion::theorem_type(),
        )
        .unwrap();
    assert!(matches!(term, Expr::Lambda(id, _, body)
        if matches!(*body, Expr::Var(bound) if bound == id)));
}

#[test]
fn shared_shape_charges_occurrences_and_preserves_the_first_limit() {
    let shared = (0..3).fold(Arc::new(Expr::Var(0)), |term, _| {
        Arc::new(Expr::Apply(term.clone(), term))
    });
    let term = Expr::Apply(
        shared.clone(),
        Arc::new(Expr::Apply(shared, Arc::new(Expr::Var(0)))),
    );
    let mut remaining = 33;
    let mut checker = ShapeCharge::default();
    assert_eq!(checker.term(&term, 6, &mut remaining), Ok(6));
    assert_eq!(remaining, 0);
    assert_eq!(checker.checked.len(), 3);

    for (depth, budget, expected) in [
        (6, 32, "Lean replay expansion limit exceeded"),
        (5, 20, "Lean replay expression depth limit exceeded"),
        (5, 19, "Lean replay expansion limit exceeded"),
    ] {
        let mut remaining = budget;
        let result = ShapeCharge::default().term(&term, depth, &mut remaining);
        assert_eq!(result.unwrap_err(), expected);
        assert_eq!(remaining, 0);
    }
}

#[test]
fn packed_binder_masks_preserve_all_wide_bits() {
    let mut masks = BinderMasks::default();
    let values = [0, (1 << 63) - 1, 1 << 63, 13 | UNREPRESENTED_BINDER, 21];
    for mask in values {
        masks.push(mask);
    }
    assert_eq!(masks.wide.len(), 2);
    assert_eq!([0, 1, 2, 3, 4].map(|id| masks.get(id)), values);
}
