use super::*;

#[test]
fn universe_instantiation_keeps_unchanged_shared_terms() {
    let stable = Arc::new(apply(
        Expr::Sort(Sort::Lean(Level::number(1))),
        Expr::Var(7),
    ));
    let argument = Arc::new(Expr::Sort(Sort::Lean(Level::variable("u".into()))));
    let template = Expr::Apply(stable.clone(), argument.clone());
    let levels = Arc::new(BTreeMap::from([("u".into(), Level::number(3))]));
    let mut visited = Vec::new();
    let Expr::Apply(function, changed) = template
        .instantiate_lean_with(&levels, &mut |depth| {
            visited.push(depth);
            Ok(())
        })
        .unwrap()
    else {
        panic!("expected an application");
    };
    assert!(Arc::ptr_eq(&function, &stable));
    assert!(!Arc::ptr_eq(&changed, &argument));
    assert!(
        matches!(changed.as_ref(), Expr::Sort(Sort::Lean(level)) if *level == Level::number(3))
    );
    assert_eq!(visited, [0, 1, 2, 2, 1]);

    let repeated = Expr::Apply(argument.clone(), argument);
    visited.clear();
    let Expr::Apply(left, right) = repeated
        .instantiate_lean_with(&levels, &mut |depth| {
            visited.push(depth);
            Ok(())
        })
        .unwrap()
    else {
        panic!("expected a shared application");
    };
    assert!(Arc::ptr_eq(&left, &right));
    assert_eq!(visited, [0, 1]);
}

fn cached_lean_universe(kernel: &Kernel, instance: &Arc<UniverseInstance>) -> bool {
    kernel
        .lean
        .specialized_universes
        .lock()
        .unwrap()
        .entries
        .contains_key(&LeanUniverseKey::new(instance))
}

#[test]
fn replay_specializations_reuse_exact_template_and_universe_arguments() {
    let template = Arc::new(Expr::Sort(Sort::Lean(Level::variable("u".into()))));
    let instance = |value| {
        Arc::new(UniverseInstance::new(
            template.clone(),
            Arc::new(BTreeMap::from([("u".into(), Level::number(value))])),
        ))
    };
    let cache: Arc<Mutex<LeanUniverseCache>> = Arc::default();
    let mut first = Kernel::new();
    first.enable_cache_stats();
    first.set_lean_universe_cache(cache.clone());
    let original = first.specialize_lean_instance(&instance(3)).unwrap();
    assert_eq!(first.checking_steps_used(), 1);
    let first_stats = first.cache_stats().unwrap().universe_specialization;
    assert_eq!((first_stats.hits, first_stats.misses), (0, 1));
    assert_eq!(first_stats.instantiation_steps, 1);

    let mut second = Kernel::new();
    second.enable_cache_stats();
    second.set_lean_universe_cache(cache);
    let reused = second.specialize_lean_instance(&instance(3)).unwrap();
    assert!(Arc::ptr_eq(&original, &reused));
    assert_eq!(second.checking_steps_used(), 0);
    let different = second.specialize_lean_instance(&instance(4)).unwrap();
    assert!(matches!(
        different.as_ref(),
        Expr::Sort(Sort::Lean(level)) if *level == Level::number(4)
    ));
    assert_eq!(second.checking_steps_used(), 1);
    let second_stats = second.cache_stats().unwrap().universe_specialization;
    assert_eq!((second_stats.hits, second_stats.misses), (1, 1));
    assert_eq!(second_stats.instantiation_steps, 1);
    assert_eq!(second_stats.peak_entries, 2);
    assert_eq!(second_stats.peak_cached_steps, 2);
}

#[test]
fn symbolic_specializations_reuse_only_the_same_instance() {
    let template = Arc::new(Expr::Sort(Sort::Lean(Level::variable("u".into()))));
    let instance = || {
        Arc::new(UniverseInstance::new(
            template.clone(),
            Arc::new(BTreeMap::from([("u".into(), Level::variable("v".into()))])),
        ))
    };
    let first_instance = instance();
    let cache: Arc<Mutex<LeanUniverseCache>> = Arc::default();
    let mut first = Kernel::new();
    first.set_lean_universe_cache(cache.clone());
    let original = first.specialize_lean_instance(&first_instance).unwrap();

    let mut second = Kernel::new();
    second.set_lean_universe_cache(cache);
    let reused = second.specialize_lean_instance(&first_instance).unwrap();
    assert!(Arc::ptr_eq(&original, &reused));
    assert_eq!(second.checking_steps_used(), 0);

    let independent = second.specialize_lean_instance(&instance()).unwrap();
    assert!(!Arc::ptr_eq(&original, &independent));
    assert!(matches!(
        independent.as_ref(),
        Expr::Sort(Sort::Lean(level)) if *level == Level::variable("v".into())
    ));
    assert_eq!(second.checking_steps_used(), 1);
}

#[test]
fn specializes_a_deep_checked_lean_template() {
    std::thread::Builder::new()
        .stack_size(64 * 1024 * 1024)
        .spawn(|| {
            let variable = Expr::Sort(Sort::Lean(Level::variable("u".into())));
            let annotation = Arc::new(Expr::Sort(Sort::Lean(Level::number(0))));
            let body = (0..768).rev().fold(variable, |body, binder| {
                Expr::Lambda(binder, annotation.clone(), Arc::new(body))
            });
            let instance = Arc::new(UniverseInstance::new(
                Arc::new(body),
                Arc::new(BTreeMap::from([("u".into(), Level::number(2))])),
            ));
            let mut kernel = Kernel::for_lean(Arc::default());
            let reduced = kernel.specialize_lean_instance(&instance).unwrap();
            let mut head = reduced.as_ref();
            for expected in 0..768 {
                let Expr::Lambda(binder, _, body) = head else {
                    panic!("expected the next lambda");
                };
                assert_eq!(*binder, expected);
                head = body;
            }
            assert!(matches!(
                head,
                Expr::Sort(Sort::Lean(level)) if level == &Level::number(2)
            ));
        })
        .unwrap()
        .join()
        .unwrap();
}

#[test]
fn an_instantiated_global_keeps_its_nested_type_delayed_until_needed() {
    let u = Level::variable("u".into());
    let nested_type = Arc::new(Expr::Sort(Sort::Lean(u.clone())));
    let template = Arc::new(Expr::Global("nested".into(), vec![u], nested_type, None));
    let levels = Arc::new(BTreeMap::from([("u".into(), Level::number(3))]));
    let outer = Expr::defer_lean_instance(&template, &levels).unwrap();
    let mut kernel = Kernel::new();
    let term = kernel.whnf(&outer).unwrap();
    let Expr::Global(_, _, ty, _) = &term else {
        panic!("expected a global");
    };
    let Expr::LeanUniverseInstance(ty) = ty.as_ref() else {
        panic!("expected a delayed type");
    };
    assert!(!cached_lean_universe(&kernel, ty));
    let inferred = kernel.infer(&term, &mut KernelContext::new()).unwrap();
    assert!(
        matches!(kernel.whnf(&inferred).unwrap(), Expr::Sort(Sort::Lean(level)) if level == Level::number(3))
    );
    assert!(cached_lean_universe(&kernel, ty));
}

#[test]
fn imax_of_one_is_the_symbolic_right_level() {
    let u = Level::variable("u".into());
    assert_eq!(Level::number(1).imax(&u), u);
    assert_ne!(Level::number(2).imax(&u), u);
}

#[test]
fn imax_field_bound_preserves_offsets_and_all_possible_contributions() {
    let u = Level::variable("u".into());
    let v = Level::variable("v".into());
    let field = u.imax(&v).successor().unwrap();
    assert!(
        field
            .bounded_by(&u.maximum(&v).successor().unwrap())
            .unwrap()
    );
    assert!(!field.bounded_by(&u.successor().unwrap()).unwrap());
    assert!(!field.bounded_by(&u.maximum(&v)).unwrap());
}

#[test]
fn shared_universe_terms_keep_the_original_offsets() {
    let u = Level::variable("u".into());
    let v = Level::variable("v".into());
    let original = u.imax(&v);
    let raised = original.clone().successor().unwrap();
    let levels = BTreeMap::from([
        ("u".into(), Level::number(4)),
        ("v".into(), Level::number(0)),
    ]);
    assert_eq!(original.instantiate(&levels).unwrap(), Level::number(0));
    assert_eq!(raised.instantiate(&levels).unwrap(), Level::number(1));
    let levels = BTreeMap::from([
        ("u".into(), Level::number(4)),
        ("v".into(), Level::number(2)),
    ]);
    assert_eq!(original.instantiate(&levels).unwrap(), Level::number(4));
    assert_eq!(raised.instantiate(&levels).unwrap(), Level::number(5));
}

#[test]
fn deferred_lean_bodies_compose_universe_arguments_before_unfolding() {
    let u = Level::variable("u".into());
    let v = Level::variable("v".into());
    let template = Arc::new(Expr::Sort(Sort::Lean(u)));
    let levels = Arc::new(BTreeMap::from([("u".into(), v.successor().unwrap())]));
    let deferred = Expr::defer_lean_instance(&template, &levels).unwrap();
    let substitution = Arc::new(BTreeMap::from([("v".into(), Level::number(2))]));
    let concrete = Expr::defer_lean_instance(&deferred, &substitution).unwrap();
    let Expr::LeanUniverseInstance(body) = concrete.as_ref() else {
        panic!("expected a deferred body");
    };
    assert!(Arc::ptr_eq(&template, &body.template));
    let mut kernel = Kernel::new();
    assert!(!cached_lean_universe(&kernel, body));
    let result = kernel.whnf(&concrete).unwrap();
    assert!(matches!(result, Expr::Sort(Sort::Lean(level)) if level == Level::number(3)));
    assert!(cached_lean_universe(&kernel, body));
    let Expr::LeanUniverseInstance(symbolic) = deferred.as_ref() else {
        panic!("expected the original deferred body");
    };
    assert!(!cached_lean_universe(&kernel, symbolic));
}

#[test]
fn deferred_lean_bodies_specialize_deep_binders() {
    let u = Level::variable("u".into());
    let sort = Expr::Sort(Sort::Lean(u));
    let template = (0..160).fold(sort.clone(), |body, binder| {
        Expr::Pi(binder, Arc::new(sort.clone()), Arc::new(body))
    });
    let levels = Arc::new(BTreeMap::from([("u".into(), Level::number(3))]));
    let deferred = Expr::defer_lean_instance(&Arc::new(template), &levels).unwrap();
    let mut kernel = Kernel::new();
    let specialized = kernel.whnf(&deferred).unwrap();
    let mut body = &specialized;
    for _ in 0..160 {
        let Expr::Pi(_, domain, next) = body else {
            panic!("expected a dependent function type");
        };
        assert!(matches!(domain.as_ref(), Expr::Sort(Sort::Lean(l)) if l == &Level::number(3)));
        body = next;
    }
    assert!(matches!(body, Expr::Sort(Sort::Lean(l)) if l == &Level::number(3)));
}

#[test]
fn lean_sort_successor_and_dependent_pi_use_lean_levels() {
    let u = Level::variable("u".into());
    let sort = Expr::Sort(Sort::Lean(u.clone()));
    let mut kernel = Kernel::new();
    assert_eq!(
        kernel.sort(&sort, &mut KernelContext::new()).unwrap(),
        Sort::Lean(u.successor().unwrap())
    );
    for level in [0, 1] {
        let instantiated = sort
            .instantiate(&BTreeMap::from([("u".into(), Level::number(level))]))
            .unwrap();
        let Expr::Sort(instantiated) = instantiated else {
            panic!("expected a sort");
        };
        assert_eq!(instantiated, Sort::Lean(Level::number(level)));
        assert_eq!(instantiated.is_prop(), level == 0);
    }
    let pi = Expr::Pi(3, Arc::new(sort), shared_var(3));
    let mut context = KernelContext::new();
    assert_eq!(
        kernel.sort(&pi, &mut context).unwrap(),
        Sort::Lean(u.successor().unwrap().imax(&u))
    );
    for (level, expected) in [(0, 0), (1, 2)] {
        let concrete = pi
            .instantiate(&BTreeMap::from([("u".into(), Level::number(level))]))
            .unwrap();
        assert_eq!(
            kernel.sort(&concrete, &mut context).unwrap(),
            Sort::Lean(Level::number(expected))
        );
    }
}
#[test]
fn imax_resolves_guards_and_preserves_nested_offsets() {
    let u = Level::variable("u".into());
    let v = Level::variable("v".into());
    let imax = u.imax(&v);
    for right in [0, 2, 12] {
        let levels = BTreeMap::from([
            ("u".into(), Level::number(7)),
            ("v".into(), Level::number(right)),
        ]);
        let expected = if right == 0 { 0 } else { right.max(7) };
        assert_eq!(imax.instantiate(&levels).unwrap(), Level::number(expected));
        assert_eq!(
            u.imax(&imax)
                .successor()
                .unwrap()
                .instantiate(&levels)
                .unwrap(),
            Level::number(expected + 1)
        );
    }
    assert_eq!(
        u.successor()
            .unwrap()
            .imax(&v)
            .instantiate(&BTreeMap::from([
                ("u".into(), Level::number(u64::MAX)),
                ("v".into(), Level::number(0)),
            ]))
            .unwrap(),
        Level::number(0)
    );
}

#[test]
fn nested_imax_with_a_symbolic_guard_compares_definitionally() {
    let u = Level::variable("u".into());
    let v = Level::variable("v".into());
    let w = Level::variable("w".into());
    let nested = Expr::Sort(Sort::Lean(u.imax(&v.imax(&w))));
    let flat = Expr::Sort(Sort::Lean(u.maximum(&v).imax(&w)));
    assert!(Kernel::new().equal(&nested, &flat).unwrap());
    let wrong = Expr::Sort(Sort::Lean(u.maximum(&w).imax(&v)));
    assert!(!Kernel::new().equal(&nested, &wrong).unwrap());
    for (guard, expected) in [(0, 0), (2, 7), (9, 9)] {
        let levels = BTreeMap::from([
            ("u".into(), Level::number(7)),
            ("v".into(), Level::number(5)),
            ("w".into(), Level::number(guard)),
        ]);
        let expected = Expr::Sort(Sort::Lean(Level::number(expected)));
        assert!(
            Kernel::new()
                .equal(&nested.instantiate(&levels).unwrap(), &expected)
                .unwrap()
        );
    }
}
#[test]
fn universes_normalize_max_and_check_every_instantiation() {
    let u = Level::variable("u".into());
    let v = Level::variable("v".into());
    assert_eq!(u.maximum(&v), v.maximum(&u));
    assert_eq!(u.maximum(&u.successor().unwrap()), u.successor().unwrap());
    assert_eq!(
        u.successor().unwrap().maximum(&v.successor().unwrap()),
        u.maximum(&v).successor().unwrap()
    );
    for n in 0..16 {
        let map = BTreeMap::from([
            ("u".into(), Level::number(n)),
            ("v".into(), Level::number(9)),
        ]);
        assert_eq!(
            u.maximum(&v)
                .successor()
                .unwrap()
                .instantiate(&map)
                .unwrap(),
            Level::number(n.max(9) + 1)
        );
    }
    assert!(
        u.successor()
            .unwrap()
            .instantiate(&BTreeMap::from([("u".into(), Level::number(u64::MAX))]))
            .is_err()
    );
    let top = Expr::Sort(Sort::Type(Level::number(u64::MAX)));
    assert!(
        Kernel::new()
            .infer(&top, &mut KernelContext::new())
            .is_err()
    );
    assert!(
        !Kernel::new()
            .equal(
                &Expr::Sort(Sort::Type(Level::number(0))),
                &Expr::Sort(Sort::Type(Level::number(1)))
            )
            .unwrap()
    );
}
