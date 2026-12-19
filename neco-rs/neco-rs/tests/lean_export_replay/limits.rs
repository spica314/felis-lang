use super::*;

#[test]
fn occurrence_limit_reports_exact_raw_type_or_body_size() {
    use neco_rs::proofs::lean_export::{LeanReplayOptions, check_export_with_diagnostics};
    use std::num::NonZeroUsize;

    let body = include_str!("../fixtures/lean-export/wide-occurrence-diagnostics.ndjson");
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
            (
                stats.type_raw_size_after_limit,
                stats.body_raw_size_after_limit,
            )
        } else {
            assert!(stats.type_expanded);
            assert!(!stats.body_expanded);
            (
                stats.body_raw_size_after_limit,
                stats.type_raw_size_after_limit,
            )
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

    let fixture = include_str!("../fixtures/lean-export/wide-occurrence-diagnostics.ndjson");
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
            export.as_bytes(),
            &[],
            LeanReplayOptions::default(),
            |progress, diagnostics| {
                if !progress.accepted {
                    assert_eq!(progress.checking_steps, 0);
                    assert!(diagnostics.theorem.is_none());
                    failure = diagnostics.definition_expansion_limit;
                }
            },
        )
        .unwrap_err();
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

    let export = include_str!("../fixtures/lean-export/wide-theorem-type.ndjson");
    let mut stats = None;
    let checked = check_export_with_diagnostics(
        export.as_bytes(),
        &[],
        LeanReplayOptions::default(),
        |progress, diagnostics| {
            if progress
                .declarations
                .iter()
                .any(|declaration| declaration.name == "largeTypeProof")
            {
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

    let fixture = include_str!("../fixtures/lean-export/wide-theorem-type.ndjson");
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
        writeln!(
            export,
            r#"{{"ie":{partial},"app":{{"fn":19,"arg":{first}}}}}"#
        )
        .unwrap();
        writeln!(
            export,
            r#"{{"ie":{applied},"app":{{"fn":{partial},"arg":{second}}}}}"#
        )
        .unwrap();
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
    assert_eq!(
        stats
            .type_raw_size_after_limit
            .unwrap()
            .logical_occurrences_le[0],
        134_233_945
    );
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
            if progress
                .declarations
                .iter()
                .any(|declaration| declaration.name == "largeTypeProof")
            {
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

    let export = include_str!("../fixtures/lean-export/wide-occurrence-diagnostics.ndjson");
    let mut body = None;
    let checked = check_export_with_diagnostics(
        export.as_bytes(),
        &[],
        LeanReplayOptions::default(),
        |progress, diagnostics| {
            if progress
                .declarations
                .iter()
                .any(|declaration| declaration.name == "proof")
            {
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
        body.body_raw_size_after_limit
            .unwrap()
            .logical_occurrences_le,
        [u64::MAX, 393_215, 0, 0, 0]
    );

    let forged = export.replace(
        r#""ie":14,"app":{"fn":13,"arg":1}"#,
        r#""ie":14,"app":{"fn":13,"arg":0}"#,
    );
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

    let fixture = include_str!("../fixtures/lean-export/wide-occurrence-diagnostics.ndjson");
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
        writeln!(
            export,
            r#"{{"ie":{partial},"app":{{"fn":13,"arg":{first}}}}}"#
        )
        .unwrap();
        writeln!(
            export,
            r#"{{"ie":{applied},"app":{{"fn":{partial},"arg":{second}}}}}"#
        )
        .unwrap();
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
    writeln!(
        export,
        r#"{{"ie":{inner},"lam":{{"binderInfo":"default","body":{body},"name":0,"type":1}}}}"#
    )
    .unwrap();
    writeln!(
        export,
        r#"{{"ie":{outer},"lam":{{"binderInfo":"default","body":{inner},"name":0,"type":0}}}}"#
    )
    .unwrap();
    writeln!(
        export,
        r#"{{"thm":{{"all":[2],"levelParams":[],"name":2,"type":11,"value":{outer}}}}}"#
    )
    .unwrap();

    let mut stats = None;
    let checked = check_export_with_diagnostics(
        export.as_bytes(),
        &[],
        LeanReplayOptions::default(),
        |progress, diagnostics| {
            if progress
                .declarations
                .iter()
                .any(|declaration| declaration.name == "proof")
            {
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
        stats
            .body_raw_size_after_limit
            .unwrap()
            .logical_occurrences_le,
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

    let fixture = include_str!("../fixtures/lean-export/wide-occurrence-diagnostics.ndjson");
    let (prefix, _) = fixture.split_once(r#"{"ie":174,"lam""#).unwrap();
    let mut export = prefix.to_owned();
    let mut proof = 173;
    for _ in 0..200 {
        let function = proof + 1;
        writeln!(
            export,
            r#"{{"ie":{function},"app":{{"fn":13,"arg":{proof}}}}}"#
        )
        .unwrap();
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
