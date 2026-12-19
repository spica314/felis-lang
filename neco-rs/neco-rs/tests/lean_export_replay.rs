#[path = "lean_export_replay/gap_scan.rs"]
mod gap_scan;
#[path = "lean_export_replay/limits.rs"]
mod limits;
#[path = "lean_export_replay/naturals.rs"]
mod naturals;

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
        assert_eq!(
            attempt.failure,
            (!expected_acceptance).then_some(LeanCheckFailure::CheckingSteps)
        );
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
    assert!(
        error.message.contains("powBig: logical term type mismatch"),
        "{error}"
    );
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
            checked
                .iter()
                .any(|declaration| declaration.name == name && declaration.kind == kind)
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
