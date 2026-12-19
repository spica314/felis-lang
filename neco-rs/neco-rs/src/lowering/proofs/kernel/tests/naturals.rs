use super::*;

#[test]
fn projected_natural_operation_requires_the_confirmed_receiver_and_field() {
    let sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let nat = Expr::Global("Nat".into(), vec![], sort.clone(), None);
    let nat_type = Arc::new(nat.clone());
    let naturals = Arc::new(NaturalNumbers {
        family: nat,
        zero: Expr::Global("Nat.zero".into(), vec![], nat_type.clone(), None),
        successor: Expr::Global(
            "Nat.succ".into(),
            vec![],
            Arc::new(Expr::Pi(1, nat_type.clone(), nat_type.clone())),
            None,
        ),
    });
    let ty = Arc::new(Expr::Pi(
        1,
        nat_type.clone(),
        Arc::new(Expr::Pi(2, nat_type.clone(), nat_type.clone())),
    ));
    let opaque = Expr::Global("opaqueMul".into(), vec![], ty.clone(), None);
    let operation = Arc::new(NaturalOperation {
        function: NaturalFunction::Multiply,
        naturals: naturals.clone(),
        ty,
        body: Arc::new(opaque),
        closed_results: OnceLock::new(),
        booleans: None,
    });
    let mut kernel = Kernel::for_lean(Arc::default());
    let left = 30;
    let right = 31;
    assert!(
        kernel
            .derive_projected_natural_operation(operation.clone(), left, right)
            .is_none()
    );

    let projection = Arc::new(Projection {
        family: "PProd".into(),
        constructor: "PProd.mk".into(),
        universes: vec![],
        parameters: 0,
        fields: 2,
        proof_only: false,
        constructor_type: sort.as_ref().clone(),
    });
    let fix = Expr::Fix(9, nat_type.clone(), Arc::new(Expr::Var(9)));
    let numeral = |digits: &str| Expr::LeanNat(digits.into(), naturals.clone());
    let captured_argument = |projection, digits| {
        Expr::LeanProject(
            Box::new(Expr::Global(
                "captured".into(),
                vec![],
                nat_type.clone(),
                Some(Arc::new(numeral(digits))),
            )),
            0,
            projection,
        )
    };
    let prefix = Arc::new(apply(
        fix.clone(),
        captured_argument(projection.clone(), "2"),
    ));
    let projected = |prefix: Arc<Expr>, field, major, outer| {
        apply(
            Expr::LeanProject(
                Box::new(Expr::Apply(prefix, Arc::new(major))),
                field,
                projection.clone(),
            ),
            outer,
        )
    };
    let wrongly_captured = projected(
        Arc::new(apply(fix.clone(), Expr::Var(left))),
        0,
        Expr::Var(right),
        Expr::Var(left),
    );
    assert!(
        ProjectedNaturalOperation::from_checked_reduction(
            operation.clone(),
            wrongly_captured,
            left,
            right,
        )
        .is_none()
    );
    let template = projected(prefix.clone(), 0, Expr::Var(right), Expr::Var(left));
    let pattern =
        ProjectedNaturalOperation::from_checked_reduction(operation, template, left, right)
            .expect("the operands occur only in the major and outer argument");
    kernel.set_projected_natural_operations(&Arc::new(vec![pattern]));
    let mut context = KernelContext::new();
    let good = projected(prefix.clone(), 0, numeral("64201"), numeral("2"));
    let correct = kernel
        .compute_projected_natural_value(&good, &mut context)
        .unwrap();
    assert!(matches!(correct, Some(Expr::LeanNat(digits, _)) if &*digits == "128402"));
    let rebuilt_fix = Expr::Fix(
        9,
        Arc::new(nat_type.as_ref().clone()),
        Arc::new(Expr::Var(9)),
    );
    let rebuilt_prefix = Arc::new(apply(
        rebuilt_fix,
        captured_argument(projection.clone(), "2"),
    ));
    let rebuilt = projected(rebuilt_prefix, 0, numeral("64201"), numeral("2"));
    let rebuilt_result = kernel
        .compute_projected_natural_value(&rebuilt, &mut context)
        .unwrap();
    assert!(matches!(rebuilt_result, Some(Expr::LeanNat(digits, _)) if &*digits == "128402"));

    let other_field = projected(prefix.clone(), 1, numeral("64201"), numeral("2"));
    let other_prefix = projected(
        Arc::new(apply(
            fix.clone(),
            captured_argument(projection.clone(), "3"),
        )),
        0,
        numeral("64201"),
        numeral("2"),
    );
    let different_projection = Arc::new(Projection {
        family: projection.family.clone(),
        constructor: "differentConstructor".into(),
        universes: vec![],
        parameters: 0,
        fields: 2,
        proof_only: false,
        constructor_type: projection.constructor_type.clone(),
    });
    let other_projection = projected(
        Arc::new(apply(
            fix.clone(),
            captured_argument(different_projection, "2"),
        )),
        0,
        numeral("64201"),
        numeral("2"),
    );
    let Expr::Fix(binder, fix_type, _) = fix else {
        unreachable!("the fixture prefix starts at a fixpoint");
    };
    let other_reducer = projected(
        Arc::new(apply(
            Expr::Fix(binder, fix_type, Arc::new(Expr::Var(10))),
            captured_argument(projection.clone(), "2"),
        )),
        0,
        numeral("64201"),
        numeral("2"),
    );
    let foreign_family = Arc::new(NaturalNumbers {
        family: Expr::Global(
            "ForeignNat".into(),
            vec![],
            Arc::new(Expr::Sort(Sort::Lean(Level::number(1)))),
            None,
        ),
        zero: naturals.zero.clone(),
        successor: naturals.successor.clone(),
    });
    let other_natural = projected(
        prefix,
        0,
        Expr::LeanNat("64201".into(), foreign_family),
        numeral("2"),
    );
    for term in [
        other_field,
        other_prefix,
        other_projection,
        other_reducer,
        other_natural,
    ] {
        assert!(
            kernel
                .compute_projected_natural_value(&term, &mut context)
                .unwrap()
                .is_none()
        );
    }
}

#[test]
fn checked_natural_programs_reuse_results_by_body_and_unfold_partial_calls() {
    let nat = Expr::Global("nat".into(), vec![], Arc::new(prop()), None);
    let zero = Expr::Global("zero".into(), vec![], Arc::new(nat.clone()), None);
    let successor_type = Expr::Pi(3, Arc::new(nat.clone()), Arc::new(nat.clone()));
    let successor = Expr::Global("succ".into(), vec![], Arc::new(successor_type), None);
    let naturals = Arc::new(NaturalNumbers {
        family: nat.clone(),
        zero,
        successor,
    });
    let ty = Expr::Pi(
        1,
        Arc::new(nat.clone()),
        Arc::new(Expr::Pi(2, Arc::new(nat.clone()), Arc::new(nat.clone()))),
    );
    let program = |variable| {
        let body = Arc::new(Expr::Lambda(
            1,
            Arc::new(nat.clone()),
            Arc::new(Expr::Lambda(
                2,
                Arc::new(nat.clone()),
                Arc::new(Expr::Var(variable)),
            )),
        ));
        Arc::new(NaturalOperation {
            function: NaturalFunction::ReduceBody,
            naturals: naturals.clone(),
            ty: Arc::new(ty.clone()),
            body,
            closed_results: OnceLock::new(),
            booleans: None,
        })
    };
    let first = program(1);
    let second = program(2);
    let left = Expr::LeanNat("18480".into(), naturals.clone());
    let right = Expr::LeanNat("3".into(), naturals);
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut context = KernelContext::new();
    kernel.configure_lean_declaration(None, true);
    let evaluate = |kernel: &mut Kernel, context: &mut KernelContext, program| {
        kernel
            .evaluate_natural_program(&left, &right, program, context)
            .unwrap()
    };
    assert!(
        matches!(evaluate(&mut kernel, &mut context, &first), Expr::LeanNat(digits, _) if &*digits == "18480")
    );
    let transitions = kernel.normalization.natural_programs.transitions;
    assert!(transitions > 0);
    assert!(
        matches!(evaluate(&mut kernel, &mut context, &first), Expr::LeanNat(digits, _) if &*digits == "18480")
    );
    assert_eq!(kernel.normalization.natural_programs.hits, 1);
    assert_eq!(
        kernel.normalization.natural_programs.transitions,
        transitions
    );
    assert!(
        matches!(evaluate(&mut kernel, &mut context, &second), Expr::LeanNat(digits, _) if &*digits == "3")
    );

    let mut next = Kernel::for_lean(Arc::default());
    let mut next_context = KernelContext::new();
    next.configure_lean_declaration(None, true);
    assert!(matches!(
        evaluate(&mut next, &mut next_context, &first),
        Expr::LeanNat(digits, _) if &*digits == "18480"
    ));
    assert_eq!(next.normalization.natural_programs.hits, 1);
    assert_eq!(next.normalization.natural_programs.transitions, 0);

    let partial = apply(Expr::LeanNatOperation(first.clone()), left.clone());
    let plain = apply(first.body.as_ref().clone(), left);
    assert!(kernel.equal(&partial, &plain).unwrap());
}

#[test]
fn wider_natural_probe_still_requires_both_operands_to_be_numerals() {
    let ty = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let nat = Expr::Global("Nat".into(), vec![], ty.clone(), None);
    let nat_type = Arc::new(nat.clone());
    let naturals = Arc::new(NaturalNumbers {
        family: nat.clone(),
        zero: Expr::Global("Nat.zero".into(), vec![], nat_type.clone(), None),
        successor: Expr::Global(
            "Nat.succ".into(),
            vec![],
            Arc::new(Expr::Pi(1, Arc::new(nat.clone()), Arc::new(nat))),
            None,
        ),
    });
    let boolean = Arc::new(Expr::Global("Bool".into(), vec![], ty, None));
    let no = Expr::Global("Bool.false".into(), vec![], boolean.clone(), None);
    let yes = Expr::Global("Bool.true".into(), vec![], boolean.clone(), None);
    let eq_type = Arc::new(Expr::Pi(
        1,
        Arc::new(nat_type.as_ref().clone()),
        Arc::new(Expr::Pi(
            2,
            Arc::new(nat_type.as_ref().clone()),
            Arc::new(boolean.as_ref().clone()),
        )),
    ));
    let operation = NaturalOperation {
        function: NaturalFunction::Equal,
        naturals: naturals.clone(),
        ty: eq_type.clone(),
        body: Arc::new(Expr::Global("fallbackBeq".into(), vec![], eq_type, None)),
        closed_results: OnceLock::new(),
        booleans: Some((no, yes)),
    };
    let numeral = |value: &str| Expr::LeanNat(value.into(), naturals.clone());
    let long_closed = (0..11_000).fold(numeral("2"), |body, i| {
        Expr::Global(
            format!("alias{i}"),
            vec![],
            nat_type.clone(),
            Some(Arc::new(body)),
        )
    });
    let opaque = Expr::Global("opaqueNat".into(), vec![], nat_type, None);
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut context = KernelContext::new();

    let result = kernel
        .compute_natural_values(&long_closed, &long_closed, &operation, &mut context)
        .unwrap()
        .expect("closed reflexive comparison can normalize the shared operand");
    assert!(matches!(result, Expr::Global(name, ..) if name == "Bool.true"));
    assert!(kernel.checking_steps_used() > 8_192);

    let result = kernel
        .compute_natural_values(&numeral("2"), &numeral("3"), &operation, &mut context)
        .unwrap()
        .expect("ordinary comparison can normalize both different numerals");
    assert!(matches!(result, Expr::Global(name, ..) if name == "Bool.false"));

    assert!(
        kernel
            .compute_natural_values(&opaque, &opaque, &operation, &mut context)
            .unwrap()
            .is_none()
    );

    let (no, yes) = operation.booleans.as_ref().unwrap().clone();
    let operation = Expr::LeanNatOperation(Arc::new(operation));
    let guard = |left, right| {
        Expr::Eliminate(Box::new(Elimination {
            family: Box::new(boolean.as_ref().clone()),
            parameters: 0,
            equality: false,
            lean_k: None,
            lean_large_elimination: true,
            constructors: vec![
                ("Bool.false".into(), boolean.as_ref().clone()),
                ("Bool.true".into(), boolean.as_ref().clone()),
            ],
            motive: Box::new(Expr::Lambda(3, boolean.clone(), boolean.clone())),
            scrutinee: Box::new(apply(apply(operation.clone(), left), right)),
            branches: vec![no.clone(), yes.clone()],
        }))
    };
    let equal = guard(numeral("2"), numeral("2"));
    assert!(
        kernel
            .step_exposed_recursor(&equal, vec![], &mut context, 24, false)
            .unwrap()
            .is_none()
    );
    assert!(matches!(
        kernel.step_exposed_recursor(&equal, vec![], &mut context, 24, true).unwrap(),
        Some(Expr::Global(name, ..)) if name == "Bool.true"
    ));
    let unequal = guard(numeral("2"), numeral("3"));
    assert!(matches!(
        kernel.step_exposed_recursor(&unequal, vec![], &mut context, 24, true).unwrap(),
        Some(Expr::Global(name, ..)) if name == "Bool.false"
    ));
    let unresolved = guard(opaque.clone(), opaque);
    assert!(
        kernel
            .step_exposed_recursor(&unresolved, vec![], &mut context, 24, true)
            .unwrap()
            .is_none()
    );
}

#[test]
fn natural_literal_conversion_uses_checked_constructor_heads() {
    let global = |name: &str, ty| Expr::Global(name.into(), vec![], Arc::new(ty), None);
    let family = global("Nat", Expr::Sort(Sort::Lean(Level::number(1))));
    let info = Arc::new(NaturalNumbers {
        family: family.clone(),
        zero: global("Nat.zero", family.clone()),
        successor: global(
            "Nat.succ",
            Expr::Pi(1, Arc::new(family.clone()), Arc::new(family)),
        ),
    });
    let literal = |digits: &str| Expr::LeanNat(digits.into(), info.clone());
    let mut kernel = Kernel::new();
    assert!(kernel.equal(&literal("0"), &info.zero).unwrap());
    let successor = |digits| apply(info.successor.clone(), literal(digits));
    assert!(kernel.equal(&literal("1000"), &successor("999")).unwrap());
    assert!(!kernel.equal(&successor("998"), &literal("1000")).unwrap());

    // A long chain can compare at the same recursion depth as a short one.
    let mut chain = literal("1100");
    for _ in 0..1024 {
        chain = apply(info.successor.clone(), chain);
    }
    kernel.normalization.conversion_depth = 4;
    assert!(kernel.equal(&literal("2124"), &chain).unwrap());
    assert!(kernel.equal(&chain, &literal("2124")).unwrap());
    assert!(!kernel.equal(&literal("2123"), &chain).unwrap());
}

#[test]
fn closed_boolean_replay_uses_only_a_completed_constructor_and_charges_the_work() {
    let boolean = Arc::new(Expr::Global(
        "Bool".into(),
        vec![],
        Arc::new(Expr::Sort(Sort::Lean(Level::number(1)))),
        None,
    ));
    let proposition_sort = Arc::new(Expr::Sort(Sort::Lean(Level::number(1))));
    let decide = Arc::new(Expr::Global(
        "decide".into(),
        vec![],
        Arc::new(Expr::Pi(
            1,
            proposition_sort.clone(),
            Arc::new(Expr::Pi(2, boolean.clone(), boolean.clone())),
        )),
        Some(Arc::new(Expr::Lambda(
            1,
            proposition_sort,
            Arc::new(Expr::Lambda(2, boolean.clone(), Arc::new(Expr::Var(2)))),
        ))),
    ));
    let constructor = Expr::Global("no".into(), vec![], boolean, None);
    let prefix = Expr::Apply(decide, Arc::new(Expr::Sort(Sort::Lean(Level::number(0)))));
    let decided = apply(prefix.clone(), constructor);
    let undecided = apply(prefix, Expr::Var(99));

    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.retry_closed_boolean_program(ClosedBooleanProgram::new(
        "decide".into(),
        ["no".into(), "yes".into()],
    ));
    let result = kernel.evaluate_closed_boolean_program(&decided).unwrap();
    assert!(matches!(result, Expr::Global(name, _, _, None) if name == "no"));
    let completed = kernel.closed_boolean_steps();
    assert!(completed > 0);
    assert!(kernel.evaluate_closed_boolean_program(&undecided).is_none());
    assert!(kernel.closed_boolean_steps() > completed);
    assert!(kernel.replay_checking_steps_used() > kernel.closed_boolean_steps());
}
