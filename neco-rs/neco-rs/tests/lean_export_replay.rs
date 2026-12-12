use neco_rs::proofs::lean_export::{DeclarationKind, check_export};

const REPLAY: &str = include_str!("fixtures/lean-export/replay.ndjson");
const GRH_ZERO: &str = include_str!("fixtures/lean-export/grh-zero.ndjson");

#[test]
fn checks_reflexivity_between_neutral_values_of_fieldless_structures() {
    let export = include_bytes!("fixtures/lean-export/fieldless-structures.ndjson");
    let checked = check_export(export.as_slice()).unwrap();
    for theorem in ["replayPUnitIndependent", "replayOneIndependent"] {
        assert!(checked.iter().any(|declaration| {
            declaration.name == theorem && declaration.kind == DeclarationKind::Theorem
        }));
    }
}

#[test]
fn checks_reflexivity_for_transparent_aliases_of_fieldless_structures() {
    let export = include_bytes!("fixtures/lean-export/fieldless-aliases.ndjson");
    let checked = check_export(export.as_slice()).unwrap();
    for theorem in ["replayAliasIndependent", "replayAliasChain"] {
        assert!(checked.iter().any(|declaration| {
            declaration.name == theorem && declaration.kind == DeclarationKind::Theorem
        }));
    }
}

fn prefix_through<'a>(source: &'a str, declaration: &str) -> &'a str {
    let end = source
        .split_inclusive('\n')
        .scan(0, |end, line| {
            *end += line.len();
            Some((*end, line))
        })
        .find(|(_, line)| line.starts_with(declaration))
        .unwrap()
        .0;
    &source[..end]
}

#[test]
fn replay_tracks_declaration_cost_and_honors_an_explicit_checking_limit() {
    use neco_rs::proofs::lean_export::{
        LeanCheckFailure, LeanReplayCacheStats, LeanReplayOptions, LeanTheoremCheckMode,
        check_export_with_diagnostics, check_export_with_options,
    };
    use std::{io::Cursor, num::NonZeroUsize, rc::Rc};

    let input = prefix_through(REPLAY, r#"{"thm":{"all":[1]"#);
    let caller = std::thread::current().id();
    let mut events = Vec::new();
    let mut progress = |event: neco_rs::proofs::lean_export::LeanReplayProgress<'_>| {
        assert_eq!(std::thread::current().id(), caller);
        events.push((
            event.line,
            event.checking_steps,
            event.accepted,
            event.declarations.len(),
        ));
    };
    let error = check_export_with_options(
        Cursor::new(Rc::<[u8]>::from(input.as_bytes())),
        &[],
        LeanReplayOptions {
            checking_steps: NonZeroUsize::new(1),
            ..LeanReplayOptions::default()
        },
        &mut progress,
    )
    .unwrap_err();
    assert!(error.message.contains("resource limit"), "{error}");
    assert_eq!(events, [(error.line, 1, false, 0)]);

    let mut events = Vec::new();
    let checked = check_export_with_options(
        input.as_bytes(),
        &[],
        LeanReplayOptions {
            checking_steps: NonZeroUsize::new(100_000_000),
            ..LeanReplayOptions::default()
        },
        |event| {
            events.push((
                event.line,
                event.checking_steps,
                event.accepted,
                event.declarations.len(),
            ))
        },
    )
    .unwrap();
    assert_eq!(checked, check_export(input.as_bytes()).unwrap());
    assert_eq!(events.len(), 1);
    let (line, steps, accepted, names) = events[0];
    assert_eq!((line, accepted, names), (error.line, true, 1));
    assert!(steps > 1 && steps < 100_000_000);

    for (limit, expected_steps, expected_acceptance) in [(1, 1, false), (100_000_000, steps, true)]
    {
        let mut profiled = Vec::new();
        let result = check_export_with_diagnostics(
            input.as_bytes(),
            &[],
            LeanReplayOptions {
                checking_steps: NonZeroUsize::new(limit),
                ..LeanReplayOptions::default()
            },
            |event, diagnostics| {
                profiled.push((
                    event.line,
                    event.checking_steps,
                    event.accepted,
                    diagnostics,
                ));
            },
        );
        assert_eq!(result.is_ok(), expected_acceptance);
        assert_eq!(profiled.len(), 1);
        let &(actual_line, actual_steps, accepted, diagnostics) = &profiled[0];
        assert_eq!(
            (actual_line, actual_steps, accepted),
            (line, expected_steps, expected_acceptance)
        );
        let theorem = diagnostics.theorem.unwrap();
        assert!(theorem.body_expanded);
        assert_eq!(theorem.body_term_visits, 5);
        assert_eq!(theorem.body_occurrences, 5);
        assert!(theorem.checking_elapsed.is_some());
        let [Some(attempt), None, None, None, None] = theorem.checking_attempts else {
            panic!("an explicit budget allows one checking attempt");
        };
        assert_eq!(attempt.mode, LeanTheoremCheckMode::Initial);
        assert_eq!(attempt.checking_step_limit, limit);
        assert_eq!(attempt.checking_steps, expected_steps);
        assert_eq!(attempt.failure, (!expected_acceptance).then_some(LeanCheckFailure::CheckingSteps));
        if expected_acceptance {
            assert_eq!(result.unwrap(), checked);
            assert_ne!(diagnostics.cache, LeanReplayCacheStats::default());
        } else {
            assert_eq!(result.unwrap_err(), error);
        }
    }

    let error = check_export_with_diagnostics(
        input.as_bytes(),
        &[],
        LeanReplayOptions {
            theorem_occurrences: NonZeroUsize::new(3),
            ..LeanReplayOptions::default()
        },
        |event, diagnostics| {
            assert!(!event.accepted);
            assert_eq!(event.checking_steps, 0);
            let theorem = diagnostics.theorem.unwrap();
            assert!(theorem.type_expanded);
            assert!(theorem.type_term_visits > 0);
            assert!(theorem.type_occurrences <= theorem.type_occurrence_limit);
            assert!(!theorem.body_expanded);
            assert_eq!(theorem.body_occurrence_limit, 3);
            assert_eq!(theorem.body_occurrences, 3);
            assert!(theorem.checking_elapsed.is_none());
            assert!(theorem.checking_attempts.iter().all(Option::is_none));
        },
    )
    .unwrap_err();
    assert!(error.message.contains("expression occurrences"), "{error}");

    let mut theorem_records = Vec::new();
    check_export_with_diagnostics(
        prefix_through(REPLAY, r#"{"thm":{"all":[7]"#).as_bytes(),
        &[],
        LeanReplayOptions::default(),
        |_, diagnostics| theorem_records.push(diagnostics.theorem.is_some()),
    )
    .unwrap();
    assert_eq!(theorem_records, [true, false, true]);
}

#[test]
fn checks_closed_theorem_and_rejects_bad_proofs() {
    let closed = prefix_through(REPLAY, r#"{"thm":{"all":[1]"#);
    let checked = check_export(closed.as_bytes()).unwrap();
    assert_eq!(checked.len(), 1);
    assert_eq!(checked[0].name, "localIdentity");
    assert_eq!(checked[0].kind, DeclarationKind::Theorem);

    let bad_scope = closed.replace(r#"{"bvar":1,"ie":2}"#, r#"{"bvar":2,"ie":2}"#);
    assert_ne!(bad_scope, closed);
    let error = check_export(bad_scope.as_bytes()).unwrap_err();
    assert!(error.message.contains("out-of-scope de Bruijn"), "{error}");

    let wrong_proof = closed.replace(r#""type":4,"value":6"#, r#""type":4,"value":0"#);
    assert_ne!(wrong_proof, closed);
    assert!(
        check_export(wrong_proof.as_bytes())
            .unwrap_err()
            .message
            .contains("type mismatch")
    );
}

#[test]
fn checks_polymorphic_definition_before_using_it() {
    let definitions = prefix_through(REPLAY, r#"{"thm":{"all":[7]"#);
    let checked = check_export(definitions.as_bytes()).unwrap();
    assert_eq!(checked.len(), 3);
    assert_eq!(checked[1].name, "replayId");
    assert_eq!(checked[1].kind, DeclarationKind::Definition);
    assert_eq!(checked[2].name, "useReplayId");

    let no_definition: String = definitions
        .split_inclusive('\n')
        .filter(|line| !line.starts_with(r#"{"def":"#))
        .collect();
    let error = check_export(no_definition.as_bytes()).unwrap_err();
    assert!(error.message.contains("unchecked constant"), "{error}");

    let wrong_universes = definitions.replace(r#""name":4,"us":[2]"#, r#""name":4,"us":[]"#);
    assert_ne!(wrong_universes, definitions);
    assert!(
        check_export(wrong_universes.as_bytes())
            .unwrap_err()
            .message
            .contains("wrong universe argument count")
    );

    let wrong_definition = definitions.replace(r#""type":8,"value":9"#, r#""type":8,"value":0"#);
    assert_ne!(wrong_definition, definitions);
    let error = check_export(wrong_definition.as_bytes()).unwrap_err();
    assert!(error.message.contains("type mismatch"), "{error}");
}

#[test]
fn derives_actual_grh_zero_recursor_and_checks_its_computation() {
    let checked = check_export(GRH_ZERO.as_bytes()).unwrap();
    assert_eq!(
        checked
            .iter()
            .map(|declaration| declaration.name.as_str())
            .collect::<Vec<_>>(),
        ["Zero", "Zero.mk", "Zero.rec"]
    );
    assert_eq!(checked[2].kind, DeclarationKind::Recursor);

    let changed_rule = GRH_ZERO.replace(
        r#"{"app":{"arg":2,"fn":4},"ie":23}"#,
        r#"{"app":{"arg":4,"fn":4},"ie":23}"#,
    );
    assert_ne!(changed_rule, GRH_ZERO);
    let error = check_export(changed_rule.as_bytes()).unwrap_err();
    assert!(error.message.contains("recursor rule"), "{error}");

    let changed_type = GRH_ZERO.replace(r#"{"ie":9,"sort":3}"#, r#"{"ie":9,"sort":2}"#);
    assert_ne!(changed_type, GRH_ZERO);
    let error = check_export(changed_type.as_bytes()).unwrap_err();
    assert!(error.message.contains("recursor type disagrees"), "{error}");

    let checked = check_export(REPLAY.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "zeroRecReduces");
}

#[test]
fn checks_dependent_projection_and_rejects_out_of_range_fields() {
    let export = include_str!("fixtures/lean-export/projection.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    assert!(checked.iter().any(|d| d.name == "dependentValue"));
    assert_eq!(checked.last().unwrap().name, "projectReduces");
    let bad = export.replace(r#""idx":1,"struct":2"#, r#""idx":2,"struct":2"#);
    assert_ne!(bad, export);
    let error = check_export(bad.as_bytes()).unwrap_err();
    assert!(
        error.message.contains("projection field out of range"),
        "{error}"
    );
}

#[test]
fn derives_multiple_constructor_rules_in_order() {
    let export = include_str!("fixtures/lean-export/bool.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "boolTrue");
    assert!(checked.iter().any(|d| d.name == "boolFalse"));
    let swapped = export.replace(
        r#""rhs":18},{"ctor":3,"nfields":0,"rhs":21"#,
        r#""rhs":21},{"ctor":3,"nfields":0,"rhs":18"#,
    );
    assert_ne!(swapped, export);
    let error = check_export(swapped.as_bytes()).unwrap_err();
    assert!(error.message.contains("recursor rule"), "{error}");
}

#[test]
fn computes_direct_recursion_and_checks_positivity() {
    let export = include_str!("fixtures/lean-export/nat.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "natRecReduces");
    let mixed = include_str!("fixtures/lean-export/mixed-rec.ndjson");
    let checked = check_export(mixed.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "chainRecReduces");
    let negative = prefix_through(export, r#"{"inductive":"#)
        .replace(
            r#"{"inductive":"#,
            concat!(
                r#"{"forallE":{"binderInfo":"default","body":1,"name":4,"type":2},"ie":36}"#,
                "\n",
                r#"{"inductive":"#,
            ),
        )
        .replace(
            r#""numFields":1,"numParams":0,"type":2"#,
            r#""numFields":1,"numParams":0,"type":36"#,
        );
    let error = check_export(negative.as_bytes()).unwrap_err();
    assert!(error.message.contains("strict positivity"), "{error}");
}

#[test]
fn grh_prefix_replays_zero_add_and_eq() {
    let input = include_str!("fixtures/lean-export/grh-first-gap.ndjson");
    let checked = check_export(input.as_bytes()).unwrap();
    assert_eq!(
        checked
            .iter()
            .map(|declaration| declaration.name.as_str())
            .collect::<Vec<_>>(),
        [
            "Zero", "Zero.mk", "Zero.rec", "Add", "Add.mk", "Add.rec", "Eq", "Eq.refl", "Eq.rec"
        ]
    );
}

const EQUALITY: &str = include_str!("fixtures/lean-export/equality.ndjson");

#[test]
fn derives_eq_rec_and_computes_an_explicit_reflexivity_proof() {
    let explicit = prefix_through(EQUALITY, r#"{"thm":{"all":[15]"#);
    let checked = check_export(explicit.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "explicitEq");

    let wrong_index = explicit.replace(r#""numIndices":1"#, r#""numIndices":0"#);
    assert_ne!(explicit, wrong_index);
    let error = check_export(wrong_index.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("inconsistent Eq declaration metadata"),
        "{error}"
    );

    let wrong_motive = explicit.replace(r#"{"ie":17,"sort":2}"#, r#"{"ie":17,"sort":1}"#);
    assert_ne!(explicit, wrong_motive);
    let error = check_export(wrong_motive.as_bytes()).unwrap_err();
    assert!(error.message.contains("Eq.rec type disagrees"), "{error}");
}

#[test]
fn eq_rec_k_reduces_neutral_proofs_only_for_convertible_endpoints() {
    let checked = check_export(EQUALITY.as_bytes()).unwrap();
    for name in ["neutralEq", "proofEndpoints", "distinctEndpoints"] {
        assert!(checked.iter().any(|declaration| declaration.name == name));
    }

    // Return the earlier p : P in place of the final argument r.
    // The recursor in the result type must stay stuck for separate P and Q.
    let distinct = EQUALITY.replace(
        r#"{"ie":132,"lam":{"binderInfo":"default","body":1,"name":36,"type":117}}"#,
        r#"{"ie":132,"lam":{"binderInfo":"default","body":2,"name":36,"type":117}}"#,
    );
    assert_ne!(distinct, EQUALITY);
    let error = check_export(distinct.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("distinctEndpoints: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn natural_literals_compute_without_expanding_a_successor_chain() {
    let export = include_str!("fixtures/lean-export/nat.ndjson");
    let zero = export.replace(
        r#"{"app":{"arg":6,"fn":11},"ie":44}"#,
        r#"{"ie":44,"natVal":"0"}"#,
    );
    assert_ne!(zero, export);
    assert!(check_export(zero.as_bytes()).is_ok());

    let large = export
        .replace(
            r#"{"app":{"arg":6,"fn":11},"ie":44}"#,
            r#"{"ie":44,"natVal":"100000000000000000000000000000000000000000000000000000000000000000000"}"#,
        )
        // The successor branch returns P without forcing its induction hypothesis.
        .replace(r#""body":5,"name":23,"type":36"#, r#""body":10,"name":23,"type":36"#);
    assert_ne!(large, export);
    assert_eq!(
        check_export(large.as_bytes()).unwrap().last().unwrap().name,
        "natRecReduces"
    );
}

#[test]
fn checked_elaborated_numeral_types_require_matching_indices() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_diagnostics};

    let input = include_str!("fixtures/lean-export/nat-arithmetic.ndjson");
    let mut hits = 0;
    check_export_with_diagnostics(
        input.as_bytes(),
        &[],
        LeanReplayOptions::default(),
        |_, diagnostics| hits += diagnostics.cache.certified_numeral_type_hits,
    )
    .unwrap();
    assert!(hits > 0);

    let wrong_index = input.replace(
        r#"{"app":{"arg":438,"fn":264},"ie":440}"#,
        r#"{"app":{"arg":399,"fn":264},"ie":440}"#,
    );
    assert_ne!(input, wrong_index);
    let error = check_export(wrong_index.as_bytes()).unwrap_err();
    assert!(error.message.contains("powBig: logical term type mismatch"), "{error}");
}

#[test]
fn derives_indexed_propositional_recursors_and_checks_large_elimination() {
    let input = include_str!("fixtures/lean-export/indexed.ndjson");
    let checked = check_export(input.as_bytes()).unwrap();
    for name in [
        "Nat.le.rec",
        "natLeRec",
        "consumeOr",
        "andRecReturns",
        "falseRecReturns",
    ] {
        assert!(checked.iter().any(|d| d.name == name), "{name}");
    }

    let forged = input.replace(
        r#""all":[46],"isUnsafe":false,"k":false,"levelParams":[]"#,
        r#""all":[46],"isUnsafe":false,"k":false,"levelParams":[2]"#,
    );
    assert_ne!(input, forged);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("Or: propositional recursor requires a propositional motive"),
        "{error}"
    );
}

#[test]
fn derives_recursors_for_aliased_family_telescopes() {
    let dependent = include_str!("fixtures/lean-export/aliased-family.ndjson");
    let repeated = include_str!("fixtures/lean-export/repeated-family-alias.ndjson");
    for (export, family) in [(dependent, "Closure"), (repeated, "Repeated")] {
        let checked = check_export(export.as_bytes()).unwrap();
        assert!(checked.iter().any(|d| d.name == format!("{family}.rec")));
        assert_eq!(
            checked.last().unwrap().name,
            format!("{family}.fromOriginal")
        );
    }

    for (indices, message) in [
        (1, "inductive family must end in a Lean sort"),
        (3, "short inductive telescope"),
    ] {
        let forged = dependent.replace(r#""numIndices":2"#, &format!(r#""numIndices":{indices}"#));
        assert_ne!(forged, dependent);
        let error = check_export(forged.as_bytes()).unwrap_err();
        assert!(error.message.contains(message), "{error}");
    }
}

#[test]
fn occurrence_limit_reports_exact_raw_type_or_body_size() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_diagnostics};
    use std::num::NonZeroUsize;

    let body = include_str!("fixtures/lean-export/wide-occurrence-diagnostics.ndjson");
    let ty = body.replace(r#""type":11,"value":175"#, r#""type":175,"value":175"#);
    assert_ne!(ty, body);
    for (export, oversized_type) in [(body, false), (ty.as_str(), true)] {
        let mut rejected = None;
        let error = check_export_with_diagnostics(
            export.as_bytes(),
            &[],
            LeanReplayOptions {
                theorem_occurrences: NonZeroUsize::new(3_000_000_000),
                ..LeanReplayOptions::default()
            },
            |progress, diagnostics| {
                if !progress.accepted {
                    assert_eq!(progress.checking_steps, 0);
                    rejected = diagnostics.theorem;
                }
            },
        )
        .unwrap_err();
        assert!(error.message.contains("expression occurrences"), "{error}");
        let stats = rejected.unwrap();
        let (raw_size, other) = if oversized_type {
            assert!(!stats.type_expanded);
            (stats.type_raw_size_after_limit, stats.body_raw_size_after_limit)
        } else {
            assert!(stats.type_expanded);
            assert!(!stats.body_expanded);
            (stats.body_raw_size_after_limit, stats.type_raw_size_after_limit)
        };
        assert!(other.is_none());
        let size = raw_size.unwrap();
        assert_eq!(size.distinct_nodes, 167);
        assert_eq!(size.logical_occurrences_le, [u64::MAX, 393_215, 0, 0, 0]);
    }
}

#[test]
fn definition_occurrence_limit_reports_the_expansion_part_and_raw_size() {
    use neco_rs::proofs::lean_export::{
        LeanDefinitionExpansionPart, LeanReplayOptions, check_export_with_diagnostics,
    };

    let fixture = include_str!("fixtures/lean-export/wide-occurrence-diagnostics.ndjson");
    let (prefix, _) = fixture.trim_end().rsplit_once('\n').unwrap();
    for (ty, part) in [
        (175, LeanDefinitionExpansionPart::Type),
        (11, LeanDefinitionExpansionPart::Body),
    ] {
        let mut export = prefix.to_owned();
        export.push('\n');
        export.push_str(&format!(
            r#"{{"def":{{"all":[2],"levelParams":[],"name":2,"type":{ty},"value":175,"safety":"safe","hints":{{"regular":1}}}}}}"#,
        ));
        let mut failure = None;
        let error = check_export_with_diagnostics(
            export.as_bytes(), &[], LeanReplayOptions::default(),
            |progress, diagnostics| {
                if !progress.accepted {
                    assert_eq!(progress.checking_steps, 0);
                    assert!(diagnostics.theorem.is_none());
                    failure = diagnostics.definition_expansion_limit;
                }
            },
        ).unwrap_err();
        assert!(error.message.contains("expression occurrences"), "{error}");
        let failure = failure.unwrap();
        assert_eq!(failure.part, part);
        assert!(failure.occurrences <= failure.occurrence_limit);
        assert!(failure.term_visits > 0);
        let size = failure.raw_size.unwrap();
        assert_eq!(size.distinct_nodes, 167);
        assert_eq!(size.logical_occurrences_le, [u64::MAX, 393_215, 0, 0, 0]);
    }
}

#[test]
fn wide_shared_theorem_type_retry_still_checks_the_proof_and_budget() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_diagnostics};
    use std::num::NonZeroUsize;

    let export = include_str!("fixtures/lean-export/wide-theorem-type.ndjson");
    let mut stats = None;
    let checked = check_export_with_diagnostics(
        export.as_bytes(),
        &[],
        LeanReplayOptions::default(),
        |progress, diagnostics| {
            if progress.declarations.iter().any(|declaration| declaration.name == "largeTypeProof") {
                stats = diagnostics.theorem;
            }
        },
    )
    .unwrap();
    assert_eq!(checked.last().unwrap().name, "largeTypeProof");
    let stats = stats.unwrap();
    assert!(stats.type_expanded);
    assert_eq!(stats.type_occurrences, 134_217_725);
    assert_eq!(stats.type_raw_size_after_limit.unwrap().distinct_nodes, 52);
    let initial = stats.type_before_retry.unwrap();
    assert!(initial.term_visits > 0);
    assert!(stats.type_term_visits > initial.term_visits);
    assert!(stats.type_term_visits <= 16_384);
    assert!(stats.body_wide_occurrence_limit.is_none());

    let forged = export.replace(r#""type":69,"value":10"#, r#""type":69,"value":19"#);
    assert_ne!(export, forged);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(error.message.contains("type mismatch"), "{error}");

    let mut failure = None;
    let error = check_export_with_diagnostics(
        export.as_bytes(),
        &[],
        LeanReplayOptions {
            checking_steps: NonZeroUsize::new(200),
            theorem_occurrences: NonZeroUsize::new(1),
        },
        |progress, diagnostics| {
            if !progress.accepted {
                failure = Some((progress.checking_steps, diagnostics.theorem.unwrap()));
            }
        },
    )
    .unwrap_err();
    assert!(error.message.contains("checking resource limit"), "{error}");
    let (steps, stats) = failure.unwrap();
    assert_eq!(steps, 200);
    assert!(stats.type_expanded);
    assert!(stats.type_before_retry.is_some());
    assert_eq!(stats.body_occurrence_limit, 1);
}

fn wide_theorem_type_with_distinct_propositions(
    propositions: usize,
    wide_first: bool,
    repetitions: usize,
) -> String {
    use std::fmt::Write;

    let fixture = include_str!("fixtures/lean-export/wide-theorem-type.ndjson");
    let (prefix, _) = fixture.rsplit_once(r#"{"thm""#).unwrap();
    let mut export = prefix.to_owned();
    let mut next = 70;
    let mut leaves = Vec::new();
    // Distinct raw IDs keep the ordinary visit charge, even when import
    // normalization can share the typed nodes.
    for _ in 0..propositions {
        writeln!(export, r#"{{"ie":{next},"const":{{"name":10,"us":[]}}}}"#).unwrap();
        leaves.push(next);
        next += 1;
    }
    let mut keep_prop = |first: usize, second: usize| {
        let partial = next;
        let applied = next + 1;
        next += 2;
        writeln!(export, r#"{{"ie":{partial},"app":{{"fn":19,"arg":{first}}}}}"#).unwrap();
        writeln!(export, r#"{{"ie":{applied},"app":{{"fn":{partial},"arg":{second}}}}}"#).unwrap();
        applied
    };
    while leaves.len() > 1 {
        leaves = leaves
            .chunks(2)
            .map(|pair| match pair {
                [first, second] => keep_prop(*first, *second),
                [leaf] => *leaf,
                _ => unreachable!(),
            })
            .collect();
    }
    let mut wide = 69;
    for _ in 0..repetitions {
        wide = keep_prop(wide, wide);
    }
    let ty = if wide_first {
        keep_prop(wide, leaves[0])
    } else {
        keep_prop(leaves[0], wide)
    };
    writeln!(
        export,
        r#"{{"thm":{{"all":[17],"levelParams":[],"name":17,"type":{ty},"value":10}}}}"#
    )
    .unwrap();
    export
}

#[test]
fn wide_shared_theorem_type_retry_shares_the_physical_visit_limit() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_diagnostics};

    let export = wide_theorem_type_with_distinct_propositions(4055, true, 0);
    let mut failure = None;
    let error = check_export_with_diagnostics(
        export.as_bytes(),
        &[],
        LeanReplayOptions::default(),
        |progress, diagnostics| {
            if !progress.accepted {
                failure = Some((progress.checking_steps, diagnostics.theorem.unwrap()));
            }
        },
    )
    .unwrap_err();
    assert!(error.message.contains("term visits"), "{error}");
    let (steps, stats) = failure.unwrap();
    assert_eq!(steps, 0);
    assert!(!stats.type_expanded);
    assert_eq!(stats.type_term_visits, 16_384);
    assert!(stats.type_before_retry.unwrap().term_visits > 0);
    assert_eq!(stats.type_raw_size_after_limit.unwrap().logical_occurrences_le[0], 134_233_945);
}

#[test]
fn a_compact_theorem_type_retries_after_exhausting_visits() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_diagnostics};

    let repetitions = if usize::BITS >= 64 { 4 } else { 0 };
    let export = wide_theorem_type_with_distinct_propositions(4300, false, repetitions);
    let mut type_stats = None;
    let checked = check_export_with_diagnostics(
        export.as_bytes(),
        &[],
        LeanReplayOptions::default(),
        |progress, diagnostics| {
            if progress.declarations.iter().any(|declaration| declaration.name == "largeTypeProof") {
                type_stats = diagnostics.theorem;
            }
        },
    )
    .unwrap();
    assert_eq!(checked.last().unwrap().name, "largeTypeProof");
    let stats = type_stats.unwrap();
    assert!(stats.type_expanded);
    if repetitions > 0 {
        assert!(stats.type_occurrences > 1_073_741_824);
        assert!(stats.type_occurrences <= stats.type_occurrence_limit);
    }
    assert_eq!(stats.type_before_retry.unwrap().term_visits, 16_384);
    let materializations = stats.type_term_materializations.unwrap();
    assert!(materializations <= 16_384);
    assert!(stats.type_term_visits > materializations);

    let (prefix, suffix) = export.rsplit_once(r#""value":10"#).unwrap();
    let forged = format!(r#"{prefix}"value":19{suffix}"#);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(error.message.contains("type mismatch"), "{error}");
}

#[test]
fn wide_shared_proof_retry_still_typechecks_and_honors_explicit_steps() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_diagnostics};
    use std::num::NonZeroUsize;

    let export = include_str!("fixtures/lean-export/wide-occurrence-diagnostics.ndjson");
    let mut body = None;
    let checked = check_export_with_diagnostics(
        export.as_bytes(),
        &[],
        LeanReplayOptions::default(),
        |progress, diagnostics| {
            if progress.declarations.iter().any(|declaration| declaration.name == "proof") {
                body = diagnostics.theorem;
            }
        },
    )
    .unwrap();
    assert_eq!(checked.last().unwrap().name, "proof");
    let body = body.unwrap();
    assert!(body.body_wide_occurrence_limit.is_some());
    assert_eq!(body.body_occurrences, usize::MAX);
    assert_eq!(
        body.body_raw_size_after_limit.unwrap().logical_occurrences_le,
        [u64::MAX, 393_215, 0, 0, 0]
    );

    let forged = export.replace(r#""ie":14,"app":{"fn":13,"arg":1}"#, r#""ie":14,"app":{"fn":13,"arg":0}"#);
    assert_ne!(export, forged);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(error.message.contains("type mismatch"), "{error}");

    let mut failure = None;
    let error = check_export_with_diagnostics(
        export.as_bytes(),
        &[],
        LeanReplayOptions {
            checking_steps: NonZeroUsize::new(100),
            ..LeanReplayOptions::default()
        },
        |progress, diagnostics| {
            if !progress.accepted {
                failure = Some((progress.checking_steps, diagnostics.theorem.unwrap()));
            }
        },
    )
    .unwrap_err();
    assert!(error.message.contains("checking resource limit"), "{error}");
    let (steps, body) = failure.unwrap();
    assert_eq!(steps, 100);
    assert!(body.body_expanded);
    assert!(body.body_wide_occurrence_limit.is_some());
}

#[test]
fn wide_body_census_preserves_the_active_expansion_and_checks_the_witness() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_diagnostics};
    use std::fmt::Write;
    use std::num::NonZeroUsize;

    let fixture = include_str!("fixtures/lean-export/wide-occurrence-diagnostics.ndjson");
    let (prefix, _) = fixture.split_once(r#"{"ie":14,"app""#).unwrap();
    let mut export = prefix.to_owned();
    let mut next = 14;
    let mut leaves = Vec::new();
    // The left branch forces physical materialization before the repeated
    // right branches push the logical occurrence count over its limit.
    for _ in 0..9000 {
        writeln!(export, r#"{{"ie":{next},"bvar":0}}"#).unwrap();
        leaves.push(next);
        next += 1;
    }
    let mut choose = |first: usize, second: usize| {
        let partial = next;
        let applied = next + 1;
        next += 2;
        writeln!(export, r#"{{"ie":{partial},"app":{{"fn":13,"arg":{first}}}}}"#).unwrap();
        writeln!(export, r#"{{"ie":{applied},"app":{{"fn":{partial},"arg":{second}}}}}"#).unwrap();
        applied
    };
    while leaves.len() > 1 {
        leaves = leaves
            .chunks(2)
            .map(|pair| match pair {
                [first, second] => choose(*first, *second),
                [leaf] => *leaf,
                _ => unreachable!(),
            })
            .collect();
    }
    let mut repeated = |levels| (0..levels).fold(1, |proof, _| choose(proof, proof));
    let moderate = repeated(24);
    let huge = repeated(38);
    let left = choose(leaves[0], moderate);
    let right = choose(huge, 1);
    let body = choose(left, right);
    let inner = next;
    let outer = next + 1;
    writeln!(export, r#"{{"ie":{inner},"lam":{{"binderInfo":"default","body":{body},"name":0,"type":1}}}}"#)
        .unwrap();
    writeln!(export, r#"{{"ie":{outer},"lam":{{"binderInfo":"default","body":{inner},"name":0,"type":0}}}}"#)
        .unwrap();
    writeln!(export, r#"{{"thm":{{"all":[2],"levelParams":[],"name":2,"type":11,"value":{outer}}}}}"#)
        .unwrap();

    let mut stats = None;
    let checked = check_export_with_diagnostics(
        export.as_bytes(),
        &[],
        LeanReplayOptions::default(),
        |progress, diagnostics| {
            if progress.declarations.iter().any(|declaration| declaration.name == "proof") {
                stats = diagnostics.theorem;
            }
        },
    )
    .unwrap();
    assert_eq!(checked.last().unwrap().name, "proof");
    let stats = stats.unwrap();
    assert!(stats.body_expanded);
    assert!(stats.body_before_retry.is_none());
    assert!(stats.body_wide_occurrence_limit.is_some());
    assert_eq!(
        stats.body_raw_size_after_limit.unwrap().logical_occurrences_le,
        [1_649_368_158_965, 0, 0, 0, 0],
    );

    let partial = right - 1;
    let correct = format!(r#"{{"ie":{right},"app":{{"fn":{partial},"arg":1}}}}"#);
    let invalid = format!(r#"{{"ie":{right},"app":{{"fn":{partial},"arg":2}}}}"#);
    let forged = export.replace(&correct, &invalid);
    assert_ne!(export, forged);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(error.message.contains("type mismatch"), "{error}");

    let error = check_export_with_diagnostics(
        export.as_bytes(),
        &[],
        LeanReplayOptions {
            theorem_occurrences: NonZeroUsize::new(100),
            ..LeanReplayOptions::default()
        },
        |progress, _| {
            if !progress.accepted {
                assert_eq!(progress.checking_steps, 0);
            }
        },
    )
    .unwrap_err();
    assert!(error.message.contains("expression occurrences"), "{error}");

    let mut failure = None;
    let error = check_export_with_diagnostics(
        export.as_bytes(),
        &[],
        LeanReplayOptions {
            checking_steps: NonZeroUsize::new(100),
            ..LeanReplayOptions::default()
        },
        |progress, diagnostics| {
            if !progress.accepted {
                failure = Some((progress.checking_steps, diagnostics.theorem.unwrap()));
            }
        },
    )
    .unwrap_err();
    assert!(error.message.contains("checking resource limit"), "{error}");
    let (steps, stats) = failure.unwrap();
    assert_eq!(steps, 100);
    assert!(stats.body_expanded);
    assert!(stats.body_before_retry.is_none());
    assert!(stats.body_wide_occurrence_limit.is_some());
}

#[test]
fn wide_shared_proof_retry_keeps_the_raw_occurrence_cap() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_diagnostics};
    use std::fmt::Write;

    let fixture = include_str!("fixtures/lean-export/wide-occurrence-diagnostics.ndjson");
    let (prefix, _) = fixture.split_once(r#"{"ie":174,"lam""#).unwrap();
    let mut export = prefix.to_owned();
    let mut proof = 173;
    for _ in 0..200 {
        let function = proof + 1;
        writeln!(export, r#"{{"ie":{function},"app":{{"fn":13,"arg":{proof}}}}}"#).unwrap();
        writeln!(
            export,
            r#"{{"ie":{},"app":{{"fn":{function},"arg":{proof}}}}}"#,
            proof + 2
        )
        .unwrap();
        proof += 2;
    }
    for (binder_type, body) in [(1, proof), (0, proof + 1)] {
        writeln!(
            export,
            r#"{{"ie":{},"lam":{{"binderInfo":"default","body":{body},"name":0,"type":{binder_type}}}}}"#,
            body + 1
        )
        .unwrap();
    }
    writeln!(
        export,
        r#"{{"thm":{{"all":[2],"levelParams":[],"name":2,"type":11,"value":{}}}}}"#,
        proof + 2
    )
    .unwrap();
    let mut failure = None;
    let error = check_export_with_diagnostics(
        export.as_bytes(),
        &[],
        LeanReplayOptions::default(),
        |progress, diagnostics| {
            if !progress.accepted {
                failure = Some((progress.checking_steps, diagnostics.theorem.unwrap()));
            }
        },
    )
    .unwrap_err();
    assert!(error.message.contains("expression occurrences"), "{error}");
    let (steps, body) = failure.unwrap();
    assert_eq!(steps, 0);
    assert!(body.body_raw_size_after_limit.is_some());
    assert!(body.body_wide_occurrence_limit.is_none());
}

#[test]
fn repeated_monomorphic_dependencies_share_checked_global_payloads() {
    use std::fmt::Write;
    let mut export = format!("{}\n", EQUALITY.lines().next().unwrap());
    export.push_str(concat!(
        "{\"in\":1,\"str\":{\"pre\":0,\"str\":\"d0\"}}\n",
        "{\"ie\":0,\"sort\":0}\n",
        "{\"ie\":1,\"bvar\":0}\n",
        "{\"ie\":2,\"bvar\":1}\n",
        "{\"ie\":3,\"forallE\":{\"name\":0,\"type\":1,\"body\":2,\"binderInfo\":\"default\"}}\n",
        "{\"ie\":4,\"forallE\":{\"name\":0,\"type\":0,\"body\":3,\"binderInfo\":\"default\"}}\n",
        "{\"def\":{\"all\":[1],\"hints\":\"abbrev\",\"levelParams\":[],\"name\":1,\"safety\":\"safe\",\"type\":0,\"value\":4}}\n",
    ));
    for index in 1..=64 {
        let name = index + 1;
        let reference = 5 + 2 * (index - 1);
        let value = reference + 1;
        writeln!(
            export,
            "{{\"in\":{name},\"str\":{{\"pre\":0,\"str\":\"d{index}\"}}}}"
        )
        .unwrap();
        writeln!(
            export,
            "{{\"ie\":{reference},\"const\":{{\"name\":{index},\"us\":[]}}}}"
        )
        .unwrap();
        writeln!(export, "{{\"ie\":{value},\"letE\":{{\"name\":0,\"type\":0,\"value\":{reference},\"body\":{reference},\"nondep\":true}}}}").unwrap();
        writeln!(export, "{{\"def\":{{\"all\":[{name}],\"hints\":\"abbrev\",\"levelParams\":[],\"name\":{name},\"safety\":\"safe\",\"type\":0,\"value\":{value}}}}}").unwrap();
    }
    assert_eq!(check_export(export.as_bytes()).unwrap().len(), 65);
}

#[test]
fn checks_deep_definition_bodies_and_bounds_their_depth() {
    use std::fmt::Write;

    fn export(nesting: usize, index: usize) -> String {
        let metadata = REPLAY.lines().next().unwrap();
        let mut source = format!("{metadata}\n");
        source.push_str(concat!(
            "{\"in\":1,\"str\":{\"pre\":0,\"str\":\"deepDefinition\"}}\n",
            "{\"il\":1,\"succ\":0}\n",
            "{\"ie\":0,\"sort\":0}\n",
            "{\"ie\":1,\"sort\":1}\n",
        ));
        writeln!(source, "{{\"ie\":2,\"bvar\":{index}}}").unwrap();
        for id in 3..=nesting + 2 {
            writeln!(
                source,
                "{{\"ie\":{id},\"letE\":{{\"name\":0,\"type\":1,\"value\":0,\"body\":{},\"nondep\":false}}}}",
                id - 1,
            )
            .unwrap();
        }
        writeln!(
            source,
            "{{\"def\":{{\"all\":[1],\"hints\":\"abbrev\",\"levelParams\":[],\"name\":1,\"safety\":\"safe\",\"type\":1,\"value\":{}}}}}",
            nesting + 2,
        )
        .unwrap();
        source
    }

    let checked = check_export(export(311, 310).as_bytes()).unwrap();
    assert_eq!(checked[0].name, "deepDefinition");
    let error = check_export(export(311, 311).as_bytes()).unwrap_err();
    assert!(error.message.contains("out-of-scope de Bruijn"), "{error}");
    let checked = check_export(export(768, 767).as_bytes()).unwrap();
    assert_eq!(checked[0].name, "deepDefinition");
    let error = check_export(export(768, 768).as_bytes()).unwrap_err();
    assert!(error.message.contains("out-of-scope de Bruijn"), "{error}");
    let error = check_export(export(2_049, 2_048).as_bytes()).unwrap_err();
    assert!(error.message.contains("expression depth limit"), "{error}");
}

#[test]
fn singleton_k_checks_all_indices_and_rejects_data_fields() {
    let input = include_str!("fixtures/lean-export/k-singleton.ndjson");
    let checked = check_export(input.as_bytes()).unwrap();
    for name in ["heqNeutral", "trueNeutral", "heteroStuck"] {
        assert!(checked.iter().any(|d| d.name == name), "{name}");
    }
    let bad = input.replace(
        r#"{"ie":145,"lam":{"binderInfo":"default","body":1,"name":42,"type":120}}"#,
        r#"{"ie":145,"lam":{"binderInfo":"default","body":8,"name":42,"type":120}}"#,
    );
    assert_ne!(bad, input);
    let error = check_export(bad.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("heteroStuck: logical term type mismatch"),
        "{error}"
    );

    let and = include_str!("fixtures/lean-export/indexed.ndjson");
    let forged = and.replace(
        r#""all":[63],"isUnsafe":false,"k":false"#,
        r#""all":[63],"isUnsafe":false,"k":true"#,
    );
    assert_ne!(forged, and);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error.message.contains(
            "And: Lean K elimination requires a singleton proposition with no constructor fields"
        ),
        "{error}"
    );
}

#[test]
fn nested_recursor_traverses_array_and_list_constructor_fields() {
    let input = include_str!("fixtures/lean-export/nested.ndjson");
    let checked = check_export(input.as_bytes()).unwrap();
    for name in ["Rose.rec", "Rose.rec_1", "Rose.rec_2", "nestedRecReduces"] {
        assert!(checked.iter().any(|d| d.name == name), "{name}");
    }
    let forged = input.replace(
        r#""ctor":22,"nfields":1,"rhs":157"#,
        r#""ctor":22,"nfields":1,"rhs":135"#,
    );
    assert_ne!(forged, input);
    assert!(
        check_export(forged.as_bytes())
            .unwrap_err()
            .message
            .contains("nested recursor rule")
    );
}

#[test]
fn natural_subtraction_requires_the_checked_predecessor_equations() {
    let input = include_str!("fixtures/lean-export/nat-sub.ndjson");
    let checked = check_export(input.as_bytes()).unwrap();
    assert_eq!(checked[checked.len() - 2].name, "largeNatSub");
    assert_eq!(checked.last().unwrap().name, "truncatedNatSub");

    let small = input
        .replace(r#""natVal":"40000""#, r#""natVal":"40""#)
        .replace(r#""natVal":"12345""#, r#""natVal":"13""#)
        .replace(r#""natVal":"27655""#, r#""natVal":"27""#);
    assert!(check_export(small.as_bytes()).is_ok());
    let forged = small.replace(
        r#"{"ie":345,"lam":{"binderInfo":"default","body":344,"name":129,"type":46}}"#,
        r#"{"ie":345,"lam":{"binderInfo":"default","body":1,"name":129,"type":46}}"#,
    );
    assert_ne!(forged, small);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error.message.contains("largeNatSub: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn natural_comparison_uses_only_validated_equations() {
    let input = include_str!("fixtures/lean-export/nat-ble.ndjson");
    assert_eq!(
        check_export(input.as_bytes()).unwrap().last().unwrap().name,
        "bleBig"
    );

    let forged = input.replace(
        r#"{"ie":314,"lam":{"binderInfo":"default","body":313,"name":86,"type":60}}"#,
        r#"{"ie":314,"lam":{"binderInfo":"default","body":45,"name":86,"type":60}}"#,
    );
    assert_ne!(forged, input);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error.message.contains("bleBig: logical term type mismatch"),
        "{error}"
    );

    let false_inequality = input.replace(r#""natVal":"4294967296""#, r#""natVal":"1114112""#);
    assert_ne!(false_inequality, input);
    let error = check_export(false_inequality.as_bytes()).unwrap_err();
    assert!(
        error.message.contains("bleBig: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn natural_equality_uses_only_validated_equations() {
    let input = include_str!("fixtures/lean-export/nat-beq.ndjson");
    let checked = check_export(input.as_bytes()).unwrap();
    assert!(
        checked
            .iter()
            .any(|declaration| declaration.name == "beqBigTrue")
    );
    assert_eq!(checked.last().unwrap().name, "beqBigFalse");

    let forged = input.replace(
        r#"{"ie":335,"lam":{"binderInfo":"default","body":334,"name":91,"type":60}}"#,
        r#"{"ie":335,"lam":{"binderInfo":"default","body":45,"name":91,"type":60}}"#,
    );
    assert_ne!(forged, input);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("beqBigTrue: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn natural_power_computes_with_validated_addition_and_multiplication() {
    let input = include_str!("fixtures/lean-export/nat-arithmetic.ndjson");
    let checked = check_export(input.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "powBig");
    let forged = input.replace(r#""natVal":"4294967296""#, r#""natVal":"4294967295""#);
    assert_ne!(input, forged);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error.message.contains("powBig: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn validated_natural_powers_exceed_the_machine_word_range() {
    let prefix = include_str!("fixtures/lean-export/nat-arithmetic.ndjson");
    // Use the fixture's validated Nat.pow and its instances of Eq and Eq.refl at Nat.
    let proof = r#"
{"ie":457,"const":{"name":58,"us":[]}}
{"ie":458,"natVal":"2"}
{"ie":459,"natVal":"128"}
{"ie":460,"app":{"fn":457,"arg":458}}
{"ie":461,"app":{"fn":460,"arg":459}}
{"ie":462,"natVal":"340282366920938463463374607431768211456"}
{"ie":463,"app":{"fn":436,"arg":461}}
{"ie":464,"app":{"fn":463,"arg":462}}
{"ie":465,"app":{"fn":455,"arg":462}}
{"in":138,"str":{"pre":0,"str":"beyondMachineWord"}}
{"thm":{"all":[138],"levelParams":[],"name":138,"type":464,"value":465}}
"#;
    let input = format!("{prefix}{}", proof.trim_start());
    let declarations = check_export(input.as_bytes()).unwrap();
    assert_eq!(declarations.last().unwrap().name, "beyondMachineWord");
    let forged = input.replace(
        "340282366920938463463374607431768211456",
        "340282366920938463463374607431768211457",
    );
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error.message.contains("beyondMachineWord: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn natural_division_and_remainder_use_validated_fuel_equations() {
    let export = include_str!("fixtures/lean-export/nat-divmod.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    for name in [
        "largeDiv",
        "largeMod",
        "smallDividendDiv",
        "smallDividendMod",
        "zeroDivisorDiv",
        "zeroDivisorMod",
        "oneDivisorDiv",
        "oneDivisorMod",
    ] {
        assert!(
            checked.iter().any(|declaration| declaration.name == name),
            "{name}"
        );
    }

    // Give the checked declaration named Nat.div the body of spoofDivBody.
    const DIV_BODY: &str = r#""type":36,"value":4416"#;
    const SPOOF_BODY: &str = r#""type":36,"value":38"#;
    const HONEST_DIV: &str =
        r#"{"thm":{"all":[959],"levelParams":[],"name":959,"type":4433,"value":4434}}"#;
    const SPOOF_RESULT: &str = r#"{"thm":{"all":[960]"#;
    let forged = prefix_through(export, HONEST_DIV).replacen(DIV_BODY, SPOOF_BODY, 1);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error.message.contains("honestDiv: logical term type mismatch"),
        "{error}"
    );

    let forged_remainder = prefix_through(export, r#"{"thm":{"all":[1009]"#)
        .replacen(r#""type":36,"value":4582"#, SPOOF_BODY, 1);
    let error = check_export(forged_remainder.as_bytes()).unwrap_err();
    assert!(
        error.message.contains("largeMod: logical term type mismatch"),
        "{error}"
    );

    let ordinary = prefix_through(export, SPOOF_RESULT)
        .replacen(DIV_BODY, SPOOF_BODY, 1)
        .replace(&format!("{HONEST_DIV}\n"), "")
        .replace(
            r#"{"const":{"name":12,"us":[]},"ie":4435}"#,
            r#"{"const":{"name":585,"us":[]},"ie":4435}"#,
        );
    let checked = check_export(ordinary.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "spoofDivResult");
}

#[test]
fn evaluated_natural_program_uses_its_checked_definition() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_diagnostics};

    let prefix = include_str!("fixtures/lean-export/nat-arithmetic.ndjson");
    // Reuse Nat, Nat -> Nat -> Nat, Eq Nat, and Eq.refl Nat from the fixture.
    // This definition returns its first argument, including when the second is 3.
    let program = r#"
{"in":138,"str":{"pre":15,"str":"modCore"}}
{"ie":457,"lam":{"binderInfo":"default","body":2,"name":8,"type":43}}
{"ie":458,"lam":{"binderInfo":"default","body":457,"name":4,"type":43}}
{"def":{"all":[138],"hints":{"regular":1},"levelParams":[],"name":138,"safety":"safe","type":355,"value":458}}
{"ie":459,"const":{"name":138,"us":[]}}
{"ie":460,"natVal":"18480"}
{"ie":461,"natVal":"3"}
{"ie":462,"app":{"fn":459,"arg":460}}
{"ie":463,"app":{"fn":462,"arg":461}}
{"ie":464,"app":{"fn":436,"arg":463}}
{"ie":465,"app":{"fn":464,"arg":460}}
{"ie":466,"app":{"fn":455,"arg":460}}
{"in":139,"str":{"pre":0,"str":"programResult"}}
{"thm":{"all":[139],"levelParams":[],"name":139,"type":465,"value":466}}
{"in":140,"str":{"pre":0,"str":"programResultAgain"}}
{"thm":{"all":[140],"levelParams":[],"name":140,"type":465,"value":466}}
"#;
    let input = format!("{prefix}{}", program.trim_start());
    let mut program_steps = 0;
    let mut cached_calls = 0;
    let declarations = check_export_with_diagnostics(
        input.as_bytes(),
        &[],
        LeanReplayOptions::default(),
        |progress, diagnostics| {
            if progress
                .declarations
                .iter()
                .any(|d| d.name == "programResult")
            {
                program_steps = diagnostics.cache.natural_program_steps;
                assert!(progress.checking_steps >= program_steps);
            }
            if progress
                .declarations
                .iter()
                .any(|d| d.name == "programResultAgain")
            {
                cached_calls = diagnostics.cache.natural_program_hits;
                assert_eq!(diagnostics.cache.natural_program_steps, 0);
            }
        },
    )
    .unwrap();
    assert_eq!(declarations.last().unwrap().name, "programResultAgain");
    assert!(program_steps > 0);
    assert!(cached_calls > 0);

    // A modulus of zero for this input would be the numerical remainder,
    // yet the checked implementation deliberately returns 18,480.
    let forged = input
        .replace(
            r#""ie":465,"app":{"fn":464,"arg":460}"#,
            r#""ie":465,"app":{"fn":464,"arg":262}"#,
        )
        .replace(
            r#""ie":466,"app":{"fn":455,"arg":460}"#,
            r#""ie":466,"app":{"fn":455,"arg":262}"#,
        );
    assert_ne!(forged, input);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("programResult: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn nested_natural_additions_share_one_probe_budget() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_options};
    use std::{fmt::Write, num::NonZeroUsize};

    fn push(input: &mut String, next: &mut usize, fields: std::fmt::Arguments<'_>) -> usize {
        let id = *next;
        *next += 1;
        writeln!(input, r#"{{"ie":{id},{fields}}}"#).unwrap();
        id
    }

    fn apply(input: &mut String, next: &mut usize, function: usize, argument: usize) -> usize {
        push(
            input,
            next,
            format_args!(r#""app":{{"fn":{function},"arg":{argument}}}"#),
        )
    }

    let mut input = include_str!("fixtures/lean-export/nat-arithmetic.ndjson").to_owned();
    let mut next = 457;
    let zero = push(&mut input, &mut next, format_args!(r#""natVal":"0""#));
    let one = push(&mut input, &mut next, format_args!(r#""natVal":"1""#));
    let expected = push(&mut input, &mut next, format_args!(r#""natVal":"80""#));
    // The fixture already exports Nat.add, Eq Nat, and Eq.refl Nat.
    let add_one = apply(&mut input, &mut next, 372, one);
    let mut sum = zero;
    for _ in 0..80 {
        sum = apply(&mut input, &mut next, add_one, sum);
    }
    let equality = apply(&mut input, &mut next, 436, sum);
    let expected_type = apply(&mut input, &mut next, equality, expected);
    let value = apply(&mut input, &mut next, 455, expected);
    input.push_str(r#"{"in":138,"str":{"pre":0,"str":"nestedAdd"}}"#);
    input.push('\n');
    writeln!(
        input,
        r#"{{"thm":{{"all":[138],"levelParams":[],"name":138,"type":{expected_type},"value":{value}}}}}"#,
    )
    .unwrap();
    let mut steps = 0;
    let declarations = check_export_with_options(
        input.as_bytes(),
        &[],
        LeanReplayOptions {
            checking_steps: NonZeroUsize::new(16_384),
            theorem_occurrences: None,
        },
        |progress| steps = progress.checking_steps,
    )
    .unwrap();
    assert_eq!(declarations.last().unwrap().name, "nestedAdd");
    assert!(steps < 1_500, "{steps} checking steps for nested natural addition");
}

#[test]
fn opaque_hint_on_a_definition_preserves_delta_reduction() {
    let input = prefix_through(REPLAY, r#"{"thm":{"all":[7]"#)
        .replace(r#""hints":{"regular":1}"#, r#""hints":"opaque""#);
    assert!(input.contains(r#""hints":"opaque""#));
    assert_eq!(
        check_export(input.as_bytes()).unwrap().last().unwrap().name,
        "useReplayId"
    );
}

#[test]
fn string_literal_requires_checked_dependencies() {
    let input = include_str!("fixtures/lean-export/nat.ndjson").replace(
        r#"{"app":{"arg":6,"fn":11},"ie":44}"#,
        r#"{"ie":44,"strVal":"日本語\n𝒜"}"#,
    );
    let error = check_export(input.as_bytes()).unwrap_err();
    assert!(
        error.message.contains("missing checked declaration String"),
        "{error}"
    );
}

#[test]
fn propext_requires_explicit_permission_and_its_canonical_type() {
    use neco_rs::proofs::lean_export::{LeanAxiom, check_export_with_axioms};

    let export = include_str!("fixtures/lean-export/propext.ndjson");
    let permission = &[LeanAxiom::Propext];
    let error = check_export(export.as_bytes()).unwrap_err();
    assert!(
        error.message.contains("requires explicit permission"),
        "{error}"
    );
    let checked = check_export_with_axioms(export.as_bytes(), permission).unwrap();
    let axiom = checked.iter().find(|item| item.name == "propext").unwrap();
    assert_eq!(axiom.kind, DeclarationKind::Axiom);
    assert_eq!(checked.last().unwrap().name, "replayPropext");

    let wrong_type = export.replace(r#""name":22,"type":89"#, r#""name":22,"type":0"#);
    assert_ne!(wrong_type, export);
    let error = check_export_with_axioms(wrong_type.as_bytes(), permission).unwrap_err();
    assert!(error.message.starts_with("propext:"), "{error}");
    assert!(error.message.contains("canonical signature"), "{error}");

    let unsafe_axiom = export.replace(
        r#""isUnsafe":false,"levelParams":[],"name":22"#,
        r#""isUnsafe":true,"levelParams":[],"name":22"#,
    );
    assert_ne!(unsafe_axiom, export);
    let error = check_export_with_axioms(unsafe_axiom.as_bytes(), permission).unwrap_err();
    assert!(error.message.contains("only safe Lean axioms"), "{error}");
}

#[test]
fn recursive_function_fields_support_iota_and_must_be_strictly_positive() {
    let export = include_str!("fixtures/lean-export/function-fields.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    assert!(
        checked
            .iter()
            .any(|entry| entry.name == "replayFunctionFieldIota")
    );
    assert_eq!(checked.last().unwrap().name, "Acc.rec");

    // Change the domain of ReplayTree.fork's field from Bool to ReplayTree,
    // retaining the result type. The family now occurs negatively.
    let wrong_domain = export.replace(
        r#""body":89,"name":8,"type":73"#,
        r#""body":89,"name":8,"type":89"#,
    );
    assert_ne!(wrong_domain, export);
    let error = check_export(wrong_domain.as_bytes()).unwrap_err();
    assert!(error.message.contains("strict positivity"), "{error}");
}

#[test]
fn lean_quotient_signatures_and_computation_are_checked() {
    let export = include_str!("fixtures/lean-export/quotient.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    let primitives = checked
        .iter()
        .filter(|entry| entry.kind == DeclarationKind::Quotient)
        .map(|entry| entry.name.as_str())
        .collect::<Vec<_>>();
    assert_eq!(primitives, ["Quot", "Quot.mk", "Quot.lift", "Quot.ind"]);
    assert!(checked.iter().any(|entry| entry.name == "replayLiftIota"));
    assert_eq!(checked.last().unwrap().name, "replayInd");

    let wrong_type = export.replace(r#""name":26,"type":100"#, r#""name":26,"type":80"#);
    assert_ne!(wrong_type, export);
    let error = check_export(wrong_type.as_bytes()).unwrap_err();
    assert!(error.message.starts_with("Quot.lift:"), "{error}");
    assert!(error.message.contains("canonical signature"), "{error}");
}

#[test]
fn quot_sound_has_a_separate_explicit_permission() {
    use neco_rs::proofs::lean_export::{LeanAxiom, check_export_with_axioms};

    let export = include_str!("fixtures/lean-export/quot-sound.ndjson");
    let error = check_export_with_axioms(export.as_bytes(), &[LeanAxiom::Propext]).unwrap_err();
    assert!(error.message.starts_with("Quot.sound:"), "{error}");
    assert!(
        error.message.contains("requires explicit permission"),
        "{error}"
    );

    let permission = &[LeanAxiom::QuotSound];
    let checked = check_export_with_axioms(export.as_bytes(), permission).unwrap();
    let axiom = checked
        .iter()
        .find(|item| item.name == "Quot.sound")
        .unwrap();
    assert_eq!(axiom.kind, DeclarationKind::Axiom);
    assert_eq!(checked.last().unwrap().name, "replaySound");

    let wrong_type = export.replace(r#""name":60,"type":190"#, r#""name":60,"type":3"#);
    assert_ne!(wrong_type, export);
    let error = check_export_with_axioms(wrong_type.as_bytes(), permission).unwrap_err();
    assert!(error.message.starts_with("Quot.sound:"), "{error}");
    assert!(error.message.contains("canonical signature"), "{error}");
}

#[test]
fn classical_choice_requires_its_own_permission_and_a_checked_nonempty() {
    use neco_rs::proofs::lean_export::{LeanAxiom, check_export_with_axioms};

    let export = include_str!("fixtures/lean-export/choice.ndjson");
    let error = check_export_with_axioms(
        export.as_bytes(),
        &[LeanAxiom::Propext, LeanAxiom::QuotSound],
    )
    .unwrap_err();
    assert!(error.message.starts_with("Classical.choice:"), "{error}");
    assert!(
        error.message.contains("requires explicit permission"),
        "{error}"
    );

    let permission = &[LeanAxiom::ClassicalChoice];
    let checked = check_export_with_axioms(export.as_bytes(), permission).unwrap();
    let axiom = checked
        .iter()
        .find(|item| item.name == "Classical.choice")
        .unwrap();
    assert_eq!(axiom.kind, DeclarationKind::Axiom);
    assert_eq!(checked.last().unwrap().name, "replayChoose");

    let wrong_type = export.replace(r#""name":11,"type":29"#, r#""name":11,"type":1"#);
    assert_ne!(wrong_type, export);
    let error = check_export_with_axioms(wrong_type.as_bytes(), permission).unwrap_err();
    assert!(error.message.contains("canonical signature"), "{error}");
}

#[test]
fn polymorphic_constructor_field_may_have_an_imax_bounded_by_a_max() {
    let export = include_str!("fixtures/lean-export/trans.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "Trans.rec");
}

#[test]
fn structure_eta_compares_every_field_with_its_projection() {
    let export = include_str!("fixtures/lean-export/structure-eta.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "replayStructureEta");

    // Duplicate the first field in place of the second, and use the first
    // field's reflexivity proof so the altered constructor still typechecks.
    let wrong_fields = export
        .replace(r#""arg":119,"fn":116"#, r#""arg":115,"fn":116"#)
        .replace(r#""arg":119,"fn":122"#, r#""arg":115,"fn":122"#);
    assert_ne!(wrong_fields, export);
    let error = check_export(wrong_fields.as_bytes()).unwrap_err();
    assert!(error.message.starts_with("replayStructureEta:"), "{error}");
    assert!(
        error.message.contains("logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn neutral_lean_structure_elimination_reduces_with_projections() {
    let export = include_str!("fixtures/lean-export/structure-eta-iota.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "product_cases_eta");

    let second_field = export.replace(
        r#""ie":139,"lam":{"binderInfo":"default","body":5"#,
        r#""ie":139,"lam":{"binderInfo":"default","body":16"#,
    );
    assert_ne!(second_field, export);
    let error = check_export(second_field.as_bytes()).unwrap_err();
    assert!(error.message.starts_with("product_cases_eta:"), "{error}");
    assert!(
        error.message.contains("logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn a_wide_lean_recursor_checks_its_type_body_and_rule() {
    let export = include_str!("fixtures/lean-export/wide-recursor.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    let recursor = checked.last().unwrap();
    assert_eq!(recursor.name, "WideTelescope.rec");
    assert_eq!(recursor.kind, DeclarationKind::Recursor);

    let forged = export.replace(r#""nfields":48,"rhs":377"#, r#""nfields":48,"rhs":0"#);
    assert_ne!(forged, export);
    let error = check_export(forged.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("WideTelescope: recursor rule has the wrong type"),
        "{error}"
    );
}

#[test]
fn checks_a_lean_constructor_and_recursor_with_a_shared_field_type() {
    let export = include_bytes!("fixtures/lean-export/shared-wide-inductive.ndjson");
    let checked = check_export(export.as_slice()).unwrap();
    for (name, kind) in [
        ("ReplayWide", DeclarationKind::Inductive),
        ("ReplayWide.mk", DeclarationKind::Constructor),
        ("ReplayWide.rec", DeclarationKind::Recursor),
    ] {
        assert!(
            checked.iter().any(|declaration| declaration.name == name && declaration.kind == kind)
        );
    }
}

#[test]
fn recursive_lean_elimination_preserves_congruence_on_opaque_proofs() {
    // lean4export Init.WF -- WellFounded.fixF_eq
    let export = include_str!("fixtures/lean-export/well-founded-fixf.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    let theorem = checked.last().unwrap();
    assert_eq!(theorem.name, "WellFounded.fixF_eq");
    assert_eq!(theorem.kind, DeclarationKind::Theorem);
}

#[test]
fn a_fieldless_lean_structure_has_eta_at_a_symbolic_universe() {
    let export = include_str!("fixtures/lean-export/punit-eta.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    for name in [
        "punitNeutralEta",
        "prodPunitNeutralEta",
        "punitCasesNeutral",
    ] {
        assert!(
            checked.iter().any(|declaration| declaration.name == name),
            "{name}"
        );
    }

    let zero_result = export.replace(
        r#"{"app":{"arg":184,"fn":186},"ie":187}"#,
        r#"{"app":{"arg":111,"fn":186},"ie":187}"#,
    );
    assert_ne!(zero_result, export);
    let error = check_export(zero_result.as_bytes()).unwrap_err();
    assert!(
        error
            .message
            .contains("punitCasesNeutral: logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn a_function_from_a_small_type_preserves_the_symbolic_target_sort() {
    let export = include_str!("fixtures/lean-export/imax-one.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "replayImaxOne");
}

#[test]
fn safe_opaque_definitions_check_the_body_and_prevent_delta_reduction() {
    let export = include_str!("fixtures/lean-export/opaque.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    assert_eq!(checked[0].name, "replayOpaque");
    assert_eq!(checked[0].kind, DeclarationKind::Opaque);
    assert_eq!(checked.last().unwrap().name, "replayTransparentReduces");

    let wrong_body = export.replace(
        r#""name":1,"type":4,"value":6"#,
        r#""name":1,"type":4,"value":0"#,
    );
    assert_ne!(wrong_body, export);
    let error = check_export(wrong_body.as_bytes()).unwrap_err();
    assert!(error.message.starts_with("replayOpaque:"), "{error}");
    assert!(
        error.message.contains("logical term type mismatch"),
        "{error}"
    );

    let hidden_body = export.replace(
        r#"{"def":{"all":[18],"hints":{"regular":1},"levelParams":[2],"name":18,"safety":"safe","type":4,"value":6}}"#,
        r#"{"opaque":{"all":[18],"isUnsafe":false,"levelParams":[2],"name":18,"type":4,"value":6}}"#,
    );
    assert_ne!(hidden_body, export);
    let error = check_export(hidden_body.as_bytes()).unwrap_err();
    assert!(
        error.message.starts_with("replayTransparentReduces:"),
        "{error}"
    );
    assert!(
        error.message.contains("logical term type mismatch"),
        "{error}"
    );
}

#[test]
fn a_shared_large_definition_can_be_checked_retained_and_reduced() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_options};
    use std::{fmt::Write as _, num::NonZeroUsize};

    let export = include_str!("fixtures/lean-export/large-definition.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    assert_eq!(checked.last().unwrap().name, "sharedLargeNatReduces");

    // Double the expanded body fourteen more times while keeping depth and
    // visits below their limits.
    let definition = export
        .lines()
        .find(|line| line.starts_with(r#"{"def":{"all":[26]"#))
        .unwrap();
    let mut oversized = export.split_once(definition).unwrap().0.to_owned();
    let mut value = 102;
    for left in (103..131).step_by(2) {
        let result = left + 1;
        writeln!(
            oversized,
            r#"{{"app":{{"arg":{value},"fn":76}},"ie":{left}}}"#
        )
        .unwrap();
        writeln!(
            oversized,
            r#"{{"app":{{"arg":{value},"fn":{left}}},"ie":{result}}}"#
        )
        .unwrap();
        value = result;
    }
    writeln!(
        oversized,
        "{}",
        definition.replace(r#""value":102"#, &format!(r#""value":{value}"#))
    )
    .unwrap();
    let error = check_export_with_options(
        oversized.as_bytes(),
        &[],
        LeanReplayOptions {
            theorem_occurrences: NonZeroUsize::new(1_048_576),
            ..LeanReplayOptions::default()
        },
        |_| {},
    )
    .unwrap_err();
    assert!(
        error.message.contains(
            "sharedLargeNat: Lean replay expansion limit exceeded (expression occurrences)"
        ),
        "{error}"
    );
}

#[test]
fn a_bounded_large_theorem_body_can_be_checked_and_discarded() {
    let export = include_str!("fixtures/lean-export/large-proof.ndjson");
    let checked = check_export(export.as_bytes()).unwrap();
    assert_eq!(checked[0].kind, DeclarationKind::Theorem);

    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_options};
    use std::num::NonZeroUsize;

    let error = check_export_with_options(
        export.as_bytes(),
        &[],
        LeanReplayOptions {
            theorem_occurrences: NonZeroUsize::new(1),
            ..LeanReplayOptions::default()
        },
        |_| {},
    )
    .unwrap_err();
    assert!(
        error.message.contains("(expression occurrences)"),
        "{error}"
    );
}

#[test]
fn gap_scan_checks_after_bad_proofs_and_distinguishes_unavailable_definitions() {
    use neco_rs::proofs::lean_export::{LeanGapOutcome, scan_export_gaps_with_diagnostics};
    use std::num::NonZeroUsize;

    let input = prefix_through(REPLAY, r#"{"thm":{"all":[1]"#)
        .replace(r#""type":4,"value":6"#, r#""type":4,"value":0"#);
    let input = input
        + concat!(
            "{\"in\":4,\"str\":{\"pre\":0,\"str\":\"conditional\"}}\n",
            "{\"ie\":7,\"const\":{\"name\":1,\"us\":[]}}\n",
            "{\"thm\":{\"all\":[4],\"levelParams\":[],\"name\":4,\"type\":4,\"value\":7}}\n",
            "{\"in\":5,\"str\":{\"pre\":0,\"str\":\"unavailable\"}}\n",
            "{\"def\":{\"all\":[5],\"hints\":\"abbrev\",\"levelParams\":[],\"name\":5,\"safety\":\"safe\",\"type\":4,\"value\":0}}\n",
            "{\"in\":6,\"str\":{\"pre\":0,\"str\":\"blocked\"}}\n",
            "{\"ie\":8,\"const\":{\"name\":5,\"us\":[]}}\n",
            "{\"thm\":{\"all\":[6],\"levelParams\":[],\"name\":6,\"type\":4,\"value\":8}}\n",
            "{\"in\":7,\"str\":{\"pre\":0,\"str\":\"independent\"}}\n",
            "{\"thm\":{\"all\":[7],\"levelParams\":[],\"name\":7,\"type\":4,\"value\":6}}\n",
            "{\"in\":8,\"str\":{\"pre\":0,\"str\":\"notAProposition\"}}\n",
            "{\"thm\":{\"all\":[8],\"levelParams\":[],\"name\":8,\"type\":0,\"value\":999999}}\n",
            "{\"in\":9,\"str\":{\"pre\":0,\"str\":\"dependsOnNonProposition\"}}\n",
            "{\"ie\":9,\"const\":{\"name\":8,\"us\":[]}}\n",
            "{\"thm\":{\"all\":[9],\"levelParams\":[],\"name\":9,\"type\":4,\"value\":9}}\n",
        );

    let mut events = Vec::new();
    scan_export_gaps_with_diagnostics(
        input.as_bytes(),
        &[],
        NonZeroUsize::new(3).unwrap(),
        |line| matches!(line, 12 | 22),
        |event, diagnostics| {
            assert_eq!(diagnostics.is_some(), matches!(event.line, 12 | 22));
            if let Some(diagnostics) = diagnostics {
                assert_eq!(diagnostics.theorem, event.theorem);
                assert_eq!(diagnostics.elapsed, event.elapsed);
            }
            if event.names[0] == "localIdentity" {
                let ty = event.theorem.unwrap();
                assert!(ty.type_expanded && ty.body_expanded);
                let attempt = event.checking_attempts[0].unwrap();
                assert_eq!(attempt.checking_step_limit, 9_000_000);
                assert_eq!(attempt.checking_steps, event.checking_steps);
                assert!(attempt.type_checking_steps.is_some());
                assert!(attempt.failure.is_some());
                assert!(event.provisional_type_check.is_none());
            }
            if event.names[0] == "notAProposition" {
                assert!(event.checking_attempts.iter().all(Option::is_none));
                let attempt = event.provisional_type_check.unwrap();
                assert_eq!(attempt.checking_step_limit, 48_000_000);
                assert_eq!(attempt.type_checking_steps, Some(attempt.checking_steps));
                assert!(attempt.failure.is_some());
            }
            let (result, origin, provisional) = match event.outcome {
                LeanGapOutcome::Checked => ("checked", None, false),
                LeanGapOutcome::Conditional { first_gap } => {
                    ("conditional", Some(first_gap), false)
                }
                LeanGapOutcome::Failed {
                    conditional_on,
                    provisional_theorem,
                    ..
                } => ("failed", conditional_on, provisional_theorem),
                LeanGapOutcome::Blocked {
                    first_gap,
                    provisional_theorem,
                    ..
                } => ("blocked", Some(first_gap), provisional_theorem),
            };
            events.push((
                event.line,
                event.names[0].clone(),
                result,
                origin,
                provisional,
            ));
            Ok(())
        },
    )
    .unwrap();
    assert_eq!(
        events,
        [
            (12, "localIdentity".into(), "failed", None, true),
            (15, "conditional".into(), "conditional", Some(12), false),
            (17, "unavailable".into(), "failed", None, false),
            (20, "blocked".into(), "blocked", Some(17), true),
            (22, "independent".into(), "checked", None, false),
            (24, "notAProposition".into(), "failed", None, false),
            (27, "dependsOnNonProposition".into(), "blocked", Some(24), true),
        ]
    );
    assert_eq!(check_export(input.as_bytes()).unwrap_err().line, 12);
}

#[test]
fn gap_scan_tracks_multiple_observed_origins_through_provisional_dependencies() {
    use neco_rs::proofs::lean_export::{
        LeanGapOutcome, LeanGapProgress, LeanParallelGapOptions, scan_export_gaps,
        scan_export_gaps_parallel_with_diagnostics,
    };
    use std::num::NonZeroUsize;

    let input = prefix_through(REPLAY, r#"{"thm":{"all":[1]"#)
        .replace(r#""type":4,"value":6"#, r#""type":4,"value":0"#);
    let input = input + concat!(
        r#"{"in":4,"str":{"pre":0,"str":"anotherGap"}}"#, "\n",
        r#"{"thm":{"all":[4],"levelParams":[],"name":4,"type":4,"value":0}}"#, "\n",
        r#"{"in":5,"str":{"pre":0,"str":"usesBoth"}}"#, "\n",
        r#"{"ie":7,"const":{"name":1,"us":[]}}"#, "\n",
        r#"{"ie":8,"const":{"name":4,"us":[]}}"#, "\n",
        r#"{"ie":9,"lam":{"binderInfo":"default","body":7,"name":3,"type":4}}"#, "\n",
        r#"{"app":{"arg":8,"fn":9},"ie":10}"#, "\n",
        r#"{"thm":{"all":[5],"levelParams":[],"name":5,"type":4,"value":10}}"#, "\n",
        r#"{"in":6,"str":{"pre":0,"str":"transitive"}}"#, "\n",
        r#"{"ie":11,"const":{"name":5,"us":[]}}"#, "\n",
        r#"{"thm":{"all":[6],"levelParams":[],"name":6,"type":4,"value":11}}"#, "\n",
        r#"{"in":7,"str":{"pre":0,"str":"unavailable"}}"#, "\n",
        r#"{"def":{"all":[7],"hints":"abbrev","levelParams":[],"name":7,"safety":"safe","type":4,"value":0}}"#, "\n",
        r#"{"in":8,"str":{"pre":0,"str":"usesAvailableAndUnavailable"}}"#, "\n",
        r#"{"ie":12,"const":{"name":7,"us":[]}}"#, "\n",
        r#"{"app":{"arg":12,"fn":9},"ie":13}"#, "\n",
        r#"{"thm":{"all":[8],"levelParams":[],"name":8,"type":4,"value":13}}"#, "\n",
    );
    let run = |workers, stage_theorem_types| {
        let mut origins = Vec::new();
        let mut report = |event: LeanGapProgress<'_>| {
            assert!(!event.observed_gaps_truncated);
            if event.line == 20 && stage_theorem_types {
                let preparation = event.theorem_type_preparation.unwrap();
                assert!(preparation.staged && preparation.checking_steps > 0);
                assert!(event.checking_attempts[0].unwrap().type_checking_steps.is_none());
            }
            let first = match event.outcome {
                LeanGapOutcome::Conditional { first_gap }
                | LeanGapOutcome::Blocked { first_gap, .. } => Some(first_gap),
                _ => None,
            };
            origins.push((
                event.line,
                first,
                event.observed_conditional_gaps.to_vec(),
                event.observed_blocking_gaps.to_vec(),
            ));
            Ok(())
        };
        if workers == NonZeroUsize::MIN {
            scan_export_gaps(input.as_bytes(), &[], NonZeroUsize::MIN, report)
        } else {
            scan_export_gaps_parallel_with_diagnostics(
                input.as_bytes(), &[], NonZeroUsize::MIN,
                LeanParallelGapOptions { workers, pipeline_input: false, stage_theorem_types },
                |_| false, |event, _| report(event),
            )
        }.unwrap();
        origins
    };
    let origins = run(NonZeroUsize::MIN, false);
    assert_eq!(run(NonZeroUsize::new(4).unwrap(), false), origins);
    assert_eq!(run(NonZeroUsize::new(4).unwrap(), true), origins);
    assert_eq!(origins, [
        (12, None, vec![], vec![]),
        (14, None, vec![], vec![]),
        (20, Some(12), vec![12, 14], vec![]),
        (23, Some(12), vec![12, 14], vec![]),
        (25, None, vec![], vec![]),
        (29, Some(25), vec![12], vec![25]),
    ]);
}

#[test]
fn gap_scan_rolls_back_a_failed_inductive_and_stops_on_invalid_stream_records() {
    use neco_rs::proofs::lean_export::{LeanGapOutcome, scan_export_gaps};
    use std::num::NonZeroUsize;

    let input = REPLAY.replace(r#""nfields":1,"rhs":45"#, r#""nfields":1,"rhs":0"#);
    let mut gap = None;
    let mut dependent = false;
    scan_export_gaps(input.as_bytes(), &[], NonZeroUsize::MIN, |event| {
        if event.kind == "inductive" {
            assert!(matches!(event.outcome, LeanGapOutcome::Failed { .. }));
            assert_eq!(event.names, ["Zero", "Zero.mk", "Zero.rec"]);
            gap = Some(event.line);
        } else if gap.is_some() {
            assert!(matches!(event.outcome,
                LeanGapOutcome::Blocked { first_gap, .. } if Some(first_gap) == gap));
            dependent = true;
        }
        Ok(())
    })
    .unwrap();
    assert!(dependent);

    let mut input = input;
    input.push_str("{broken json}\n");
    let error = scan_export_gaps(input.as_bytes(), &[], NonZeroUsize::MIN, |_| Ok(())).unwrap_err();
    assert_eq!(error.line, input.lines().count());
}

#[test]
fn gap_scan_stops_with_the_source_line_on_output_failure() {
    use neco_rs::proofs::lean_export::scan_export_gaps;
    use std::{io, num::NonZeroUsize};

    let mut reports = 0;
    let error = scan_export_gaps(REPLAY.as_bytes(), &[], NonZeroUsize::MIN, |_| {
        reports += 1;
        Err(io::Error::new(io::ErrorKind::BrokenPipe, "closed report"))
    })
    .unwrap_err();
    assert_eq!(reports, 1);
    assert_eq!(error.line, 12);
    assert!(error.message.contains("closed report"));

}

#[test]
fn pipelined_gap_scan_preserves_report_order_and_errors() {
    use neco_rs::proofs::lean_export::{
        LeanGapProgress, LeanParallelGapOptions, LeanReplayDiagnostics,
        scan_export_gaps_parallel_with_diagnostics, scan_export_gaps_with_diagnostics,
        scan_export_gaps_with_pipelined_input,
    };
    use std::{fmt::Write, io, num::NonZeroUsize, thread};

    let mut input = prefix_through(REPLAY, r#"{"thm":{"all":[1]"#)
        .replace(r#""type":4,"value":6"#, r#""type":4,"value":0"#);
    for name in 4..=4096 {
        writeln!(input, r#"{{"in":{name},"str":{{"pre":0,"str":"name{name}"}}}}"#).unwrap();
    }
    input.push_str(concat!(
        "{\"ie\":7,\"const\":{\"name\":1,\"us\":[]}}\n",
        "{\"thm\":{\"all\":[4096],\"levelParams\":[],\"name\":4096,\"type\":4,\"value\":7}}\n",
        "{broken json}\n",
    ));
    let caller = thread::current().id();
    let run = |workers, pipelined| {
        let mut events = Vec::new();
        let select = |line| line == input.lines().count() - 1;
        let report = |event: LeanGapProgress<'_>, diagnostics: Option<LeanReplayDiagnostics>| {
            if workers == NonZeroUsize::MIN {
                assert_eq!(thread::current().id(), caller);
            }
            assert_eq!(diagnostics.is_some(), select(event.line));
            events.push((
                event.line,
                event.names.to_vec(),
                event.checking_steps,
                format!("{:?}", event.outcome),
                event.observed_conditional_gaps.to_vec(),
                diagnostics.is_some(),
            ));
            Ok(())
        };
        let error = if workers > NonZeroUsize::MIN {
            scan_export_gaps_parallel_with_diagnostics(
                input.as_bytes(), &[], NonZeroUsize::MIN,
                LeanParallelGapOptions { workers, pipeline_input: pipelined, stage_theorem_types: false }, select, report,
            )
        } else if pipelined {
            scan_export_gaps_with_pipelined_input(input.as_bytes(), &[], NonZeroUsize::MIN, select, report)
        } else {
            scan_export_gaps_with_diagnostics(input.as_bytes(), &[], NonZeroUsize::MIN, select, report)
        }.unwrap_err();
        assert_eq!(error.line, input.lines().count());
        assert_eq!(events.len(), 2);
        (events, error.message)
    };
    let serial = run(NonZeroUsize::MIN, false);
    assert_eq!(run(NonZeroUsize::MIN, true), serial);
    assert_eq!(run(NonZeroUsize::new(4).unwrap(), true), serial);

    let error = scan_export_gaps_with_pipelined_input(
        input.as_bytes(), &[], NonZeroUsize::MIN, |_| false, |_, _| {
            Err(io::Error::new(io::ErrorKind::BrokenPipe, "closed report"))
        },
    ).unwrap_err();
    assert_eq!(error.line, 12);
    assert!(error.message.contains("closed report"));

    let error = scan_export_gaps_parallel_with_diagnostics(
        input.as_bytes(), &[], NonZeroUsize::MIN,
        LeanParallelGapOptions { workers: NonZeroUsize::new(4).unwrap(), pipeline_input: true, stage_theorem_types: false },
        |_| false,
        |_, _| Err(io::Error::new(io::ErrorKind::BrokenPipe, "closed report")),
    ).unwrap_err();
    assert_eq!(error.line, 12);
    assert!(error.message.contains("closed report"));
}

#[test]
fn parallel_replay_preserves_the_order_of_independent_and_dependent_theorems() {
    use neco_rs::proofs::lean_export::{
        check_export_parallel, check_export_parallel_with_staged_theorem_types,
    };
    use std::num::NonZeroUsize;

    let input = prefix_through(REPLAY, r#"{"thm":{"all":[1]"#).to_owned()
        + concat!(
            "{\"in\":4,\"str\":{\"pre\":0,\"str\":\"independent\"}}\n",
            "{\"thm\":{\"all\":[4],\"levelParams\":[],\"name\":4,\"type\":4,\"value\":6}}\n",
            "{\"in\":5,\"str\":{\"pre\":0,\"str\":\"dependent\"}}\n",
            "{\"ie\":7,\"const\":{\"name\":4,\"us\":[]}}\n",
            "{\"thm\":{\"all\":[5],\"levelParams\":[],\"name\":5,\"type\":4,\"value\":7}}\n",
        );
    let workers = NonZeroUsize::new(4).unwrap();
    let serial = check_export(input.as_bytes()).unwrap();
    assert_eq!(serial.len(), 3);
    assert_eq!(check_export_parallel(input.as_bytes(), &[], workers).unwrap(), serial);
    assert_eq!(
        check_export_parallel_with_staged_theorem_types(input.as_bytes(), &[], workers).unwrap(),
        serial,
    );

    let mut bad = input.replacen(r#""type":4,"value":6"#, r#""type":4,"value":0"#, 1);
    bad.push_str("{broken json}\n");
    let serial = check_export(bad.as_bytes()).unwrap_err();
    let parallel = check_export_parallel(bad.as_bytes(), &[], workers).unwrap_err();
    assert_eq!(serial.line, 12);
    assert_eq!((parallel.line, &parallel.message), (serial.line, &serial.message));
    let staged = check_export_parallel_with_staged_theorem_types(bad.as_bytes(), &[], workers)
        .unwrap_err();
    assert_eq!((staged.line, staged.message), (serial.line, serial.message));

    let history = REPLAY.split_once(r#"{"thm":{"all":[1]"#).unwrap().0;
    let forward = history.to_owned() + concat!(
        "{\"in\":4,\"str\":{\"pre\":0,\"str\":\"future\"}}\n",
        "{\"ie\":7,\"const\":{\"name\":4,\"us\":[]}}\n",
        "{\"thm\":{\"all\":[1],\"levelParams\":[],\"name\":1,\"type\":4,\"value\":7}}\n",
        "{\"thm\":{\"all\":[4],\"levelParams\":[],\"name\":4,\"type\":4,\"value\":6}}\n",
    );
    let serial = check_export(forward.as_bytes()).unwrap_err();
    let staged = check_export_parallel_with_staged_theorem_types(forward.as_bytes(), &[], workers)
        .unwrap_err();
    assert_eq!((staged.line, staged.message), (serial.line, serial.message));
}

#[test]
fn parallel_gap_scan_replays_failed_theorems_in_source_order() {
    use neco_rs::proofs::lean_export::{LeanGapProgress, scan_export_gaps, scan_export_gaps_parallel};
    use std::num::NonZeroUsize;

    let input = prefix_through(REPLAY, r#"{"thm":{"all":[1]"#).to_owned()
        + concat!(
            "{\"in\":4,\"str\":{\"pre\":0,\"str\":\"bad\"}}\n",
            "{\"thm\":{\"all\":[4],\"levelParams\":[],\"name\":4,\"type\":4,\"value\":0}}\n",
            "{\"in\":5,\"str\":{\"pre\":0,\"str\":\"conditional\"}}\n",
            "{\"ie\":7,\"const\":{\"name\":4,\"us\":[]}}\n",
            "{\"thm\":{\"all\":[5],\"levelParams\":[],\"name\":5,\"type\":4,\"value\":7}}\n",
            "{\"in\":6,\"str\":{\"pre\":0,\"str\":\"independent\"}}\n",
            "{\"thm\":{\"all\":[6],\"levelParams\":[],\"name\":6,\"type\":4,\"value\":6}}\n",
            "{broken json}\n",
        );
    let run = |parallel| {
        let mut events = Vec::new();
        let mut retries = Vec::new();
        let report = |event: LeanGapProgress<'_>| {
            if let Some(worker) = event.worker_check_before_retry {
                retries.push((event.line, worker.checking_steps));
            }
            assert!(event.theorem.is_some());
            events.push((
                event.line,
                event.names.to_vec(),
                event.checking_steps,
                format!("{:?}", event.outcome),
                event.observed_conditional_gaps.to_vec(),
            ));
            Ok(())
        };
        let error = if parallel {
            scan_export_gaps_parallel(
                input.as_bytes(), &[], NonZeroUsize::MIN, NonZeroUsize::new(4).unwrap(), report,
            )
        } else {
            scan_export_gaps(input.as_bytes(), &[], NonZeroUsize::MIN, report)
        }.unwrap_err();
        assert_eq!(error.line, input.lines().count());
        assert_eq!(events.len(), 4);
        assert_eq!(events[2].4, vec![14]);
        if parallel {
            assert_eq!(retries.len(), 1);
            assert_eq!(retries[0].0, 14);
            assert!(retries[0].1 > 0);
        } else {
            assert!(retries.is_empty());
        }
        (events, error.message)
    };
    assert_eq!(run(false), run(true));
}
