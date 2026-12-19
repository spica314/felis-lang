use super::*;

#[test]
fn lean_projection_compares_a_selected_field_before_unfolding_it() {
    let ty = Expr::Sort(Sort::Lean(Level::number(1)));
    let family = Expr::Global("Record".into(), vec![], Arc::new(ty.clone()), None);
    let field_type = Expr::Global("A".into(), vec![], Arc::new(ty), None);
    let constructor_type = Expr::Pi(1, Arc::new(field_type.clone()), Arc::new(family));
    let constructor = Expr::Global(
        "Record.mk".into(),
        vec![],
        Arc::new(constructor_type.clone()),
        None,
    );
    let value = Expr::Global("value".into(), vec![], Arc::new(field_type.clone()), None);
    let mut field = value;
    for alias in 0..192 {
        field = Expr::Global(
            format!("field{alias}"),
            vec![],
            Arc::new(field_type.clone()),
            Some(Arc::new(field)),
        );
    }
    let info = Arc::new(Projection {
        family: "Record".into(),
        constructor: "Record.mk".into(),
        universes: vec![],
        parameters: 0,
        fields: 1,
        proof_only: false,
        constructor_type,
    });
    let projected = Expr::LeanProject(Box::new(apply(constructor, field.clone())), 0, info);
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.budget.remaining = 128;
    assert!(kernel.equal(&projected, &field).unwrap());
    let different = Expr::Global("different".into(), vec![], Arc::new(field_type), None);
    assert!(
        !Kernel::for_lean(Arc::default())
            .equal(&projected, &different)
            .unwrap()
    );
}

#[test]
fn projection_field_template_skips_unused_arguments_and_avoids_capture() {
    let sort = Arc::new(prop());
    let domain = Expr::Product(vec![Expr::Var(10), Expr::Var(20)]);
    let telescope = Expr::Pi(
        10,
        sort.clone(),
        Arc::new(Expr::Pi(
            20,
            sort.clone(),
            Arc::new(Expr::Pi(
                30,
                sort.clone(),
                Arc::new(Expr::Pi(40, Arc::new(domain), sort)),
            )),
        )),
    );
    let info = Arc::new(Projection {
        family: "Example".into(),
        constructor: "Example.mk".into(),
        universes: vec![],
        parameters: 3,
        fields: 1,
        proof_only: false,
        constructor_type: telescope.clone(),
    });

    let template = ProjectionFieldTemplate::new(&telescope, 3).unwrap();
    assert_eq!(template.arguments, [1, 0]);
    assert_eq!(template.omitted_substitutions, 1);
    // Replacing the first parameter introduces a free occurrence of
    // the next binder's name. Only the original occurrence is replaced.
    let result = template.instantiate(
        &[&Expr::Var(20), &Expr::Var(99), &Expr::Var(110)],
        &Expr::Var(120),
        &info,
    );
    assert!(matches!(result, Expr::Product(terms)
            if matches!(terms.as_slice(), [Expr::Var(20), Expr::Var(99)])));
}

#[test]
fn lean_projection_specialization_reuses_the_same_descriptor_and_levels() {
    let projection = |level| {
        Arc::new(Projection {
            family: "Record".into(),
            constructor: "Record.mk".into(),
            universes: vec!["u".into()],
            parameters: 0,
            fields: 1,
            proof_only: false,
            constructor_type: Expr::Sort(Sort::Lean(level)),
        })
    };
    let generic = projection(Level::variable("u".into()));
    let other = projection(Level::number(0));
    let mut kernel = Kernel::for_lean(Arc::default());
    kernel.enable_cache_stats();
    for (info, level, expected) in [
        (&generic, 1, 1),
        (&generic, 1, 1),
        (&generic, 2, 2),
        (&other, 1, 0),
    ] {
        let result = kernel
            .specialize_projection_telescope(info, &[Level::number(level)], None)
            .unwrap();
        assert!(matches!(
            result,
            PreparedProjection::Telescope(Expr::Sort(Sort::Lean(found))) if found == Level::number(expected)
        ));
    }
    let stats = kernel.cache_stats().unwrap();
    assert_eq!(stats.projection_telescope_hits, 1);
    assert_eq!(stats.projection_telescope_instantiations, 3);
}

#[test]
fn lean_projection_peels_a_wide_telescope_for_a_closed_domain() {
    let sort = Expr::Sort(Sort::Lean(Level::number(1)));
    let closed = Expr::Global("A".into(), vec![], Arc::new(sort.clone()), None);
    let parameter = Expr::Global("B".into(), vec![], Arc::new(sort.clone()), None);
    let pi = |binder, domain, result| Expr::Pi(binder, Arc::new(domain), Arc::new(result));
    let family = Expr::Global(
        "Wide".into(),
        vec![],
        Arc::new(pi(200, sort.clone(), sort.clone())),
        None,
    );
    let result = apply(family.clone(), Expr::Var(1));
    let fields = pi(130, closed.clone(), pi(131, Expr::Var(1), result));
    let fields = (2..130)
        .rev()
        .fold(fields, |tail, binder| pi(binder, Expr::Var(1), tail));
    let projection = Arc::new(Projection {
        family: "Wide".into(),
        constructor: "Wide.mk".into(),
        universes: vec![],
        parameters: 1,
        fields: 130,
        proof_only: false,
        constructor_type: pi(1, sort, fields),
    });
    let receiver = Expr::Global(
        "value".into(),
        vec![],
        Arc::new(apply(family, parameter.clone())),
        None,
    );
    let mut kernel = Kernel::for_lean(Arc::default());
    let mut context = KernelContext::new();
    assert!(matches!(
        kernel.infer_lean_projection(&receiver, 128, &projection, &mut context).unwrap(),
        Expr::Global(name, ..) if name == "A"
    ));
    assert!(matches!(
        kernel.infer_lean_projection(&receiver, 129, &projection, &mut context).unwrap(),
        Expr::Global(name, ..) if name == "B"
    ));
}

#[test]
fn propositional_first_projection_requires_a_proof_and_stays_opaque() {
    let proposition = |name: &str| {
        Expr::Global(
            name.into(),
            Vec::new(),
            Arc::new(Expr::Sort(Sort::Lean(Level::number(0)))),
            None,
        )
    };
    let family = proposition("P");
    let field = proposition("Q");
    let projection = |field_type| {
        Arc::new(Projection {
            family: "P".into(),
            constructor: "intro".into(),
            universes: Vec::new(),
            parameters: 0,
            fields: 1,
            proof_only: true,
            constructor_type: Expr::Pi(2, Arc::new(field_type), Arc::new(family.clone())),
        })
    };
    let mut context = KernelContext::from([(1, family.clone())]);
    let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
    let proof_projection = Expr::LeanProject(Box::new(Expr::Var(1)), 0, projection(field.clone()));
    assert!(
        matches!(kernel.infer(&proof_projection, &mut context), Ok(Expr::Global(name, ..))
            if name == "Q")
    );

    let data = projection(Expr::Sort(Sort::Lean(Level::number(0))));
    let data_projection = Expr::LeanProject(Box::new(Expr::Var(1)), 0, data.clone());
    assert_eq!(
        kernel.infer(&data_projection, &mut context).unwrap_err(),
        "Lean propositional projection field is not a proof",
    );
    let constructor = Expr::Global(
        "intro".into(),
        Vec::new(),
        Arc::new(data.constructor_type.clone()),
        None,
    );
    let unchecked = Expr::LeanProject(Box::new(apply(constructor, Expr::Var(3))), 0, data);
    assert!(matches!(
        kernel.whnf_in(&unchecked, &mut context).unwrap(),
        Expr::LeanProject(..)
    ));
    assert!(
        kernel
            .lean_projection_step(&unchecked, 16)
            .unwrap()
            .is_none()
    );
}

#[test]
fn propositional_projection_checks_the_dependent_proof_prefix() {
    let prop = Expr::Sort(Sort::Lean(Level::number(0)));
    let family = Expr::Global("P".into(), vec![], Arc::new(prop.clone()), None);
    let predicate = Expr::Global(
        "Q".into(),
        vec![],
        Arc::new(Expr::Pi(
            5,
            Arc::new(family.clone()),
            Arc::new(prop.clone()),
        )),
        None,
    );
    let projection = |first, second| {
        Arc::new(Projection {
            family: "P".into(),
            constructor: "intro".into(),
            universes: vec![],
            parameters: 0,
            fields: 2,
            proof_only: true,
            constructor_type: Expr::Pi(
                2,
                Arc::new(first),
                Arc::new(Expr::Pi(3, Arc::new(second), Arc::new(family.clone()))),
            ),
        })
    };
    let mut context = KernelContext::from([(1, family.clone())]);
    let mut kernel = Kernel::for_lean(Arc::new(BTreeMap::new()));
    let major = Box::new(Expr::Var(1));
    let proof = projection(family.clone(), apply(predicate, Expr::Var(2)));
    let later = Expr::LeanProject(major.clone(), 1, proof);
    let Expr::Apply(_, earlier) = kernel.infer(&later, &mut context).unwrap() else {
        panic!("expected the dependent field type");
    };
    assert!(matches!(earlier.as_ref(), Expr::LeanProject(_, 0, _)));

    let data = projection(prop, family.clone());
    let invalid = Expr::LeanProject(major, 1, data);
    assert_eq!(
        kernel.infer(&invalid, &mut context).unwrap_err(),
        "Lean propositional projection requires a proof-valued prefix",
    );
}
