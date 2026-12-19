use super::super::tests::prop;
use super::super::*;
use super::*;

#[test]
fn lean_syntax_comparison_can_reuse_separately_allocated_application_trees() {
    let sort = Expr::Sort(Sort::Lean(Level::number(1)));
    let ty = Expr::Global("T".into(), vec![], Arc::new(sort), None);
    let domain = Arc::new(ty.clone());
    let function_ty = Expr::Pi(
        1,
        Arc::new(ty.clone()),
        Arc::new(Expr::Pi(2, Arc::new(ty.clone()), Arc::new(ty))),
    );
    let function = Arc::new(Expr::Global(
        "combine".into(),
        vec![],
        Arc::new(function_ty),
        None,
    ));
    let tree = |leaf: &str| {
        let mut shared = Arc::new(Expr::Global(leaf.into(), vec![], domain.clone(), None));
        for _ in 0..12 {
            let partial = Arc::new(Expr::Apply(function.clone(), shared.clone()));
            shared = Arc::new(Expr::Apply(partial, shared));
        }
        shared
    };
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.budget.remaining = 150;
    assert!(kernel.equal(&tree("x"), &tree("x")).unwrap());

    let mut syntax = SyntaxComparison::new(4096, Some(SyntaxMemo::default()));
    assert!(!syntax.equal(&tree("x"), &tree("y")));
}

#[test]
fn syntax_cache_reuses_only_unrenamed_outer_bindings_and_anchors_allocations() {
    let tree = || {
        let mut body = Arc::new(Expr::Var(1));
        for _ in 0..48 {
            body = Arc::new(Expr::Apply(body, Arc::new(Expr::Var(8))));
        }
        body
    };
    let left = tree();
    let right = tree();
    let key = (Arc::as_ptr(&left), Arc::as_ptr(&right));
    let lambda = |id, body| Expr::Lambda(id, Arc::new(prop()), Arc::new(body));
    let outer = |id, body| lambda(id, Expr::Apply(Arc::new(Expr::Var(9)), body));
    fn compare(cache: &mut SharedSyntaxMemo, left: &Expr, right: &Expr, remaining: usize) -> bool {
        let mut syntax = SyntaxComparison::new(remaining, Some(SyntaxMemo::default()));
        syntax.shared_memo = Some(cache);
        syntax.equal(left, right)
    }
    let mut cache = SharedSyntaxMemo {
        activity: Some(LeanSharedSyntaxStats::default()),
        ..SharedSyntaxMemo::default()
    };
    assert!(compare(
        &mut cache,
        &outer(20, left.clone()),
        &outer(20, right.clone()),
        256
    ));
    assert!(cache.nodes.contains_key(&key));
    let initial = cache.activity.unwrap();

    // Fill the memo with pairs whose first endpoint has been dropped.
    // The live endpoint and both live trees must survive the sweep.
    let live = Arc::new(Expr::Var(0));
    let mut dead_key = None;
    while cache.nodes.len() < SharedSyntaxMemo::CAPACITY {
        let stale = Arc::new(Expr::Var(0));
        let stale_key = (Arc::as_ptr(&stale), Arc::as_ptr(&live));
        cache.nodes.insert(
            stale_key,
            SharedSyntaxEntry {
                owners: [Arc::downgrade(&stale), Arc::downgrade(&live)],
                equal: true,
            },
        );
        dead_key = Some(stale_key);
    }
    let new = Arc::new(Expr::Var(0));
    let new_key = (Arc::as_ptr(&new), Arc::as_ptr(&live));
    cache.remember(new_key, &new, &live, true);
    assert!(!cache.nodes.contains_key(&dead_key.unwrap()));
    assert!(cache.nodes.contains_key(&new_key));
    assert!(cache.nodes.contains_key(&key));
    assert_eq!(cache.activity.unwrap().reclaim_sweeps, 1);

    // The cached free variables refer to the innermost of two matching
    // binders. The same result is valid even with only a few probe visits.
    let matching = |body| lambda(1, outer(1, body));
    assert!(compare(
        &mut cache,
        &matching(left.clone()),
        &matching(right.clone()),
        8
    ));

    let matched = cache.activity.unwrap();
    assert!(matched.lookups > initial.lookups);
    assert_eq!(matched.hits, initial.hits + 1);

    // A distinct right-hand binder makes the left variable captured and
    // the right variable free. The preceding cache entry cannot apply.
    assert!(!compare(
        &mut cache,
        &outer(1, left.clone()),
        &outer(2, right.clone()),
        256
    ));

    assert_eq!(cache.activity.unwrap().hits, matched.hits);
    drop(left);
    drop(right);
    let [left, right] = &cache.nodes[&key].owners;
    assert_eq!((left.as_ptr(), right.as_ptr()), key);
    assert!(left.upgrade().is_none());
    assert!(right.upgrade().is_none());
}

#[test]
fn syntax_mismatch_reuse_requires_fuel_and_preserves_alpha_renaming() {
    let head = Arc::new(Expr::Var(8));
    let tree = |id| {
        let mut term = Arc::new(Expr::Var(id));
        for _ in 0..64 {
            term = Arc::new(Expr::Apply(head.clone(), term));
        }
        term
    };
    let left = tree(1);
    let right = tree(2);
    let key = (Arc::as_ptr(&left), Arc::as_ptr(&right));
    let outer = |id, body| {
        Expr::Lambda(
            id,
            Arc::new(prop()),
            Arc::new(Expr::Apply(head.clone(), body)),
        )
    };
    let left = outer(1, left);
    let identical_binder = outer(1, right.clone());
    let renamed_binder = outer(2, right);
    let compare = |cache: &mut SharedSyntaxMemo, right: &Expr, budget| {
        let mut syntax = SyntaxComparison::new(budget, Some(SyntaxMemo::default()));
        syntax.shared_memo = Some(cache);
        let equal = syntax.equal(&left, right);
        (equal, budget - syntax.remaining)
    };
    let mut cache = SharedSyntaxMemo {
        activity: Some(LeanSharedSyntaxStats::default()),
        ..SharedSyntaxMemo::default()
    };
    assert_eq!(compare(&mut cache, &identical_binder, 32), (false, 32));
    assert!(!cache.nodes.contains_key(&key));

    let (equal, first_visits) = compare(&mut cache, &identical_binder, 256);
    assert!(!equal);
    assert!(first_visits >= 128);
    assert!(!cache.nodes[&key].equal);
    let (equal, repeat_visits) = compare(&mut cache, &identical_binder, 256);
    assert!(!equal);
    assert!(repeat_visits < 8);

    assert!(compare(&mut cache, &renamed_binder, 256).0);
    assert_eq!(cache.activity.unwrap().mismatch_hits, 1);
}

#[test]
fn lean_projection_wrappers_reuse_deep_syntax_without_widening_admission() {
    let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let record = Arc::new(Expr::Global("Record".into(), vec![], sort, None));
    let metadata = Arc::new(Projection {
        family: "Record".into(),
        constructor: "Record.mk".into(),
        universes: vec![],
        parameters: 0,
        fields: 1,
        proof_only: false,
        constructor_type: record.as_ref().clone(),
    });
    let wrap = |name: &str, body| {
        Expr::Global(
            name.into(),
            vec![],
            Arc::new(Expr::Pi(1, record.clone(), record.clone())),
            Some(Arc::new(Expr::Lambda(1, record.clone(), Arc::new(body)))),
        )
    };
    let projection = wrap(
        "project",
        Expr::LeanProject(Box::new(Expr::Var(1)), 0, metadata),
    );
    let identity = wrap("identity", Expr::Var(1));
    let argument = || {
        let mut term = Expr::Var(8);
        for _ in 0..144 {
            term = apply(term, Expr::Var(9));
        }
        term
    };

    let left = apply(projection.clone(), argument());
    let right = apply(projection.clone(), argument());
    let mut kernel = Kernel::for_lean(Arc::default());
    assert!(kernel.equal(&left, &right).unwrap());
    assert!(
        kernel
            .conversion
            .shared_syntax
            .as_ref()
            .is_some_and(|memo| !memo.nodes.is_empty())
    );
    let first = kernel.checking_steps_used();
    assert!(kernel.equal(&left, &right).unwrap());
    assert!(kernel.checking_steps_used() - first < first);

    let mut retry = Kernel::for_lean(Arc::default());
    retry.retry_composed_small_proof();
    assert!(retry.equal(&left, &right).unwrap());
    assert!(retry.conversion.shared_syntax.is_none());

    let mut wider_retry = Kernel::for_lean(Arc::default());
    wider_retry.retry_composed_medium_proof(Some(65_537));
    assert!(wider_retry.equal(&left, &right).unwrap());
    assert!(wider_retry.conversion.shared_syntax.is_some());

    let left = apply(identity.clone(), argument());
    let right = apply(identity, argument());
    let mut kernel = Kernel::for_lean(Arc::default());
    assert!(kernel.equal(&left, &right).unwrap());
    assert!(kernel.conversion.shared_syntax.is_none());
    assert!(!Kernel::share_projection_syntax(&projection, &projection));
}

#[test]
fn syntax_pairs_do_not_reuse_success_across_different_binders() {
    let tree = |id| {
        let mut shared = Arc::new(Expr::Var(id));
        for _ in 0..5 {
            shared = Arc::new(Expr::Apply(shared.clone(), shared));
        }
        shared
    };
    let left = tree(1);
    let right = tree(2);
    let lambda = |id, argument: Arc<Expr>| {
        Expr::Lambda(
            id,
            Arc::new(prop()),
            Arc::new(Expr::Apply(Arc::new(Expr::Var(4)), argument)),
        )
    };
    let left = apply(lambda(1, left.clone()), lambda(3, left));
    let right = apply(lambda(2, right.clone()), lambda(2, right));
    let mut syntax = SyntaxComparison::new(4096, Some(SyntaxMemo::default()));
    assert!(!syntax.equal(&left, &right));
}

#[test]
fn indexed_syntax_binders_restore_shadowed_positions() {
    let lambda = |id, body| Expr::Lambda(id, Arc::new(prop()), Arc::new(body));
    let deep = |outer, inner, variable| {
        let mut term = Expr::Var(variable);
        for _ in 0..12 {
            term = apply(term, Expr::Var(variable));
        }
        let mut body = lambda(inner, term);
        for id in (10..50).rev() {
            body = lambda(id, body);
        }
        lambda(outer, body)
    };
    let left = apply(deep(1, 3, 3), lambda(1, Expr::Var(1)));
    let right = apply(deep(2, 2, 2), lambda(2, Expr::Var(2)));
    let mut syntax = SyntaxComparison::new(1024, None);
    assert!(syntax.equal(&left, &right));
    let index = syntax.binding_index.as_ref().unwrap();
    assert!(index.positions.iter().all(HashMap::is_empty));
    assert!(index.shadowed.is_empty());
    assert!(!syntax.equal(&deep(1, 3, 1), &deep(2, 2, 2)));
    assert!(syntax.equal(&deep(1, 3, 1), &deep(2, 4, 2)));
}

#[test]
fn syntax_comparison_uses_the_nearest_binder_on_either_side() {
    let lambda = |id, body| Expr::Lambda(id, Arc::new(prop()), Arc::new(body));
    let left = lambda(1, lambda(3, Expr::Var(1)));
    let right = lambda(2, lambda(2, Expr::Var(2)));
    let mut syntax = SyntaxComparison::new(64, None);
    assert!(!syntax.equal(&left, &right));
    assert!(syntax.equal(&lambda(1, lambda(3, Expr::Var(3))), &right));
    assert!(!syntax.equal(&Expr::Var(1), &Expr::Var(2)));
    assert!(syntax.equal(&Expr::Var(1), &Expr::Var(1)));
}
