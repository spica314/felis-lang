use super::super::*;
use super::*;

#[test]
fn direct_universe_bound_agrees_with_canonical_maximum() {
    let x = Level::variable("x".into());
    let y = Level::variable("y".into());
    let seeds = [
        Level::number(0),
        Level::number(1),
        Level::number(2),
        x.clone(),
        y.clone(),
        Level::variable("z".into()),
        x.offset(1).unwrap(),
        y.offset(2).unwrap(),
    ];
    let mut cases = seeds.to_vec();
    for left in &seeds {
        for right in &seeds {
            cases.push(left.maximum(right));
            cases.push(left.imax(right));
            cases.push(left.imax(right).offset(2).unwrap());
        }
    }
    let mut noncanonical = seeds[6].clone();
    noncanonical.constant = 1;
    cases.push(noncanonical);
    for left in &cases {
        for right in &cases {
            assert_eq!(
                left.maximum_matches_bound(right),
                left.maximum(right) == *right
            );
        }
    }
}

#[test]
fn universe_max_offset_tracks_guarded_and_variable_terms() {
    let x = Level::variable("x".into());
    let guarded = x.imax(&Level::variable("guard".into()));
    let shifted = guarded.offset(5).unwrap();
    let larger = x.offset(8).unwrap().maximum(&shifted);
    let intermediate = Level::number(6).into_maximum(shifted.clone());
    assert_eq!(shifted.max_offset(), Some(5));
    assert_eq!(intermediate.constant, 6);
    assert_eq!(larger.max_offset(), Some(8));
    let combined = intermediate.into_maximum(larger);
    assert_eq!(combined.constant, 0);
    assert_eq!(combined.max_offset(), Some(8));
    assert_eq!(combined.successor().unwrap().max_offset(), Some(9));
    assert!(combined.is_positive());
    assert!(!guarded.is_positive());
    assert_eq!(Level::number(0).max_offset(), None);
    assert_eq!(
        guarded.offset(u64::MAX).unwrap().successor(),
        Err("universe offset overflow".into())
    );
    assert_eq!(
        Level::number(u64::MAX).successor(),
        Err("universe overflow".into())
    );
}

#[test]
fn owned_maximum_reuses_larger_term_table_on_either_side() {
    let large = || {
        let x = Level::variable("x".into()).successor().unwrap();
        let y = Level::variable("y".into());
        Level::number(2)
            .maximum(&x)
            .maximum(&y.imax(&Level::variable("guard".into())))
    };
    let small = || Level::variable("x".into()).offset(3).unwrap();
    for reverse in [false, true] {
        let (large, small) = (large(), small());
        let table = Arc::as_ptr(large.terms.as_ref().unwrap());
        let expected = large.maximum(&small);
        let combined = if reverse {
            small.into_maximum(large)
        } else {
            large.into_maximum(small)
        };
        assert_eq!(combined, expected);
        assert_eq!(Arc::as_ptr(combined.terms.as_ref().unwrap()), table);
    }
}

#[test]
fn shared_universe_hash_ignores_allocation_and_is_invalidated_on_mutation() {
    let hash = |level: &Level| {
        let mut state = DefaultHasher::new();
        level.hash(&mut state);
        state.finish()
    };
    let guarded = Level::variable("u".into()).imax(&Level::variable("v".into()));
    let original = hash(&guarded);
    assert!(
        guarded
            .terms
            .as_ref()
            .unwrap()
            .conditional_hash
            .get()
            .is_some()
    );
    let independent = Level::variable("u".into()).imax(&Level::variable("v".into()));
    assert_eq!(guarded, independent);
    assert_eq!(original, hash(&independent));

    let shifted = guarded.offset(2).unwrap();
    let shifted_fresh = Level::variable("u".into())
        .imax(&Level::variable("v".into()))
        .offset(2)
        .unwrap();
    assert_eq!(shifted, shifted_fresh);
    assert_eq!(hash(&shifted), hash(&shifted_fresh));
    assert_eq!(original, hash(&guarded));

    let extra = Level::variable("u".into()).imax(&Level::variable("w".into()));
    let combined = guarded.maximum(&extra);
    assert_eq!(combined, extra.maximum(&independent));
    assert_eq!(hash(&combined), hash(&extra.maximum(&independent)));
    assert_eq!(original, hash(&guarded));
}

#[test]
fn hashing_a_deep_shared_imax_reuses_descendant_hashes() {
    let mut level = Level::variable("root".into());
    for layer in 0..30 {
        let guard = Level::variable(format!("guard{layer}"));
        level = level.imax(&level.maximum(&guard));
    }
    let terms = level.terms.as_ref().unwrap();
    assert!(terms.conditional_hash.get().is_none());
    level.hash(&mut DefaultHasher::new());
    let ((left, right), _) = terms.conditional.first_key_value().unwrap();
    for level in [&level, left, right] {
        assert!(
            level
                .terms
                .as_ref()
                .unwrap()
                .conditional_hash
                .get()
                .is_some()
        );
    }
}

#[test]
fn universe_comparison_reuses_equal_pairs_across_distinct_shared_graphs() {
    let build = |root: &str| {
        let mut level = Level::variable(root.into());
        for layer in 0..30 {
            let guard = Level::variable(format!("guard{layer}"));
            level = level.imax(&level.maximum(&guard));
        }
        level
    };
    let left = build("left");
    let equivalent = build("left");
    let different = build("right");
    assert!(!Arc::ptr_eq(
        left.terms.as_ref().unwrap(),
        equivalent.terms.as_ref().unwrap()
    ));
    let mut pairs = None;
    assert_eq!(left.cmp_with(&equivalent, &mut pairs), Ordering::Equal);
    assert!((30..=60).contains(&pairs.unwrap().len()));
    assert_eq!(left, equivalent);
    assert_eq!(left.cmp(&different), Ordering::Less);
    assert_eq!(different.cmp(&left), Ordering::Greater);
    assert_ne!(left, different);
    assert_eq!(left.cmp(&equivalent.successor().unwrap()), Ordering::Less);
}

#[test]
fn universe_order_handles_shared_descendants_and_distinct_constants() {
    let mut level = Level::variable("root".into());
    for layer in 0..30 {
        let guard = Level::variable(format!("guard{layer}"));
        level = level.imax(&level.maximum(&guard));
    }
    let rebuilt = Level {
        constant: level.constant,
        terms: Some(Arc::new((**level.terms.as_ref().unwrap()).clone())),
    };
    assert!(!Arc::ptr_eq(
        level.terms.as_ref().unwrap(),
        rebuilt.terms.as_ref().unwrap()
    ));
    assert_eq!(level.cmp(&rebuilt), Ordering::Equal);
    assert_eq!(level.partial_cmp(&rebuilt), Some(Ordering::Equal));

    let raised = level.maximum(&Level::number(1));
    assert!(Arc::ptr_eq(
        level.terms.as_ref().unwrap(),
        raised.terms.as_ref().unwrap()
    ));
    assert_eq!(level.cmp(&raised), Ordering::Less);
    assert_eq!(raised.cmp(&level), Ordering::Greater);
    assert_eq!(Level::number(0).cmp(&level), Ordering::Less);
    assert_eq!(
        level.cmp(&level.maximum(&Level::variable("z".into()))),
        Ordering::Less
    );
}

#[test]
fn upper_bound_reuses_shared_imax_sublevels() {
    let depth = 20;
    let mut level = Level::variable("root".into());
    let mut bound = level.clone();
    for layer in 0..depth {
        let guard = Level::variable(format!("guard{layer}"));
        level = level.imax(&level.maximum(&guard));
        bound.accumulate_maximum(&guard);
    }
    let bound = bound.canonical();
    assert!(!level.maximum_matches_bound(&bound));
    let mut memo = None;
    assert_eq!(
        level.unconditional_upper_bound_in(&mut memo).unwrap(),
        bound
    );
    let entries = memo.unwrap().results.len();
    assert!((depth - 2..=2 * depth).contains(&entries), "{entries}");
    assert!(level.bounded_by(&bound).unwrap());
}
#[test]
fn composing_universe_assignments_reuses_shared_guards_and_the_unchanged_prefix() {
    let u = Level::variable("u".into());
    let v = Level::variable("v".into());
    let guarded = u.imax(&v);
    let raised = guarded.maximum(&Level::number(2));
    let template = Arc::new(Expr::Sort(Sort::Prop));
    let instance = UniverseInstance::new(
        template.clone(),
        Arc::new(BTreeMap::from([
            ("a".into(), Level::number(3)),
            ("b".into(), guarded.clone()),
            ("c".into(), raised.clone()),
            ("d".into(), guarded.clone()),
        ])),
    );
    assert!(instance.specialize(&BTreeMap::new()).unwrap().is_none());
    let levels = BTreeMap::from([("u".into(), Level::variable("x".into()))]);
    let changed = instance.specialize(&levels).unwrap().unwrap();
    assert!(Arc::ptr_eq(&template, &changed.template));
    assert_eq!(changed.levels["a"], Level::number(3));
    assert_eq!(changed.levels["b"], guarded.instantiate(&levels).unwrap());
    assert_eq!(changed.levels["c"], raised.instantiate(&levels).unwrap());
    assert!(Arc::ptr_eq(
        changed.levels["b"].terms.as_ref().unwrap(),
        changed.levels["d"].terms.as_ref().unwrap(),
    ));
}

#[test]
fn universe_instantiation_reuses_levels_across_distinct_sort_nodes() {
    let u = Level::variable("u".into());
    let v = Level::variable("v".into());
    let guarded = u.imax(&v);
    let raised = guarded.maximum(&Level::number(2));
    let term = Expr::Product(vec![
        Expr::Sort(Sort::Lean(guarded.clone())),
        Expr::Sort(Sort::Lean(raised.clone())),
        Expr::Sort(Sort::Lean(guarded.clone())),
    ]);
    let levels = BTreeMap::from([
        ("u".into(), Level::variable("x".into())),
        ("v".into(), Level::variable("y".into())),
    ]);
    let Expr::Product(fields) = term.instantiate(&levels).unwrap() else {
        panic!("expected a product of instantiated sorts");
    };
    let [
        Expr::Sort(Sort::Lean(first)),
        Expr::Sort(Sort::Lean(higher)),
        Expr::Sort(Sort::Lean(last)),
    ] = fields.as_slice()
    else {
        panic!("expected three instantiated Lean levels");
    };
    assert_eq!(*first, guarded.instantiate(&levels).unwrap());
    assert_eq!(*higher, raised.instantiate(&levels).unwrap());
    assert_ne!(first, higher);
    assert!(Arc::ptr_eq(
        first.terms.as_ref().unwrap(),
        last.terms.as_ref().unwrap()
    ));
}

#[test]
fn instantiating_shared_imax_guards_reuses_their_sublevels() {
    let depth = 20;
    let mut level = Level::variable("root".into());
    let mut assignments = BTreeMap::from([("root".into(), Level::number(1))]);
    for layer in 0..depth {
        let name = format!("guard{layer}");
        let right = level.maximum(&Level::variable(name.clone()));
        level = level.imax(&right);
        assignments.insert(name, Level::number(1));
    }
    let mut memo = None;
    assert_eq!(
        level.instantiate_in(&assignments, &mut memo).unwrap(),
        Level::number(1)
    );
    let entries = memo.unwrap().results.len();
    assert!((depth - 2..=2 * depth).contains(&entries), "{entries}");
}

#[test]
fn instantiating_shared_universe_terms_distinguishes_their_constants() {
    let guarded = Level::variable("u".into()).imax(&Level::variable("v".into()));
    let raised = guarded.maximum(&Level::number(2));
    assert!(Arc::ptr_eq(
        guarded.terms.as_ref().unwrap(),
        raised.terms.as_ref().unwrap()
    ));
    let assignments = BTreeMap::from([("v".into(), Level::number(0))]);
    let mut memo = None;
    assert_eq!(
        guarded.instantiate_in(&assignments, &mut memo).unwrap(),
        Level::number(0)
    );
    assert_eq!(
        raised.instantiate_in(&assignments, &mut memo).unwrap(),
        Level::number(2)
    );
    assert_eq!(memo.unwrap().results.len(), 2);
}

#[test]
fn instantiating_a_wide_maximum_canonicalizes_the_accumulated_terms() {
    let level = Level {
        constant: 2,
        terms: Some(Arc::new(LevelTerms::new(
            (0..128).map(|id| (format!("input{id}"), 0)).collect(),
            BTreeMap::new(),
        ))),
    };
    let substitutions = (0..128)
        .map(|id| {
            let value = Level::variable(format!("output{id}"))
                .offset(id % 4)
                .unwrap();
            (format!("input{id}"), value)
        })
        .collect();
    let instantiated = level.instantiate(&substitutions).unwrap();
    assert_eq!(instantiated.constant, 0);
    assert_eq!(
        instantiated.terms.unwrap().variables,
        (0..128).map(|id| (format!("output{id}"), id % 4)).collect(),
    );
}
