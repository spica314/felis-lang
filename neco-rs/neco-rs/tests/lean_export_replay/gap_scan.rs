use super::*;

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
            (
                27,
                "dependsOnNonProposition".into(),
                "blocked",
                Some(24),
                true
            ),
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
    let input = input
        + concat!(
            r#"{"in":4,"str":{"pre":0,"str":"anotherGap"}}"#,
            "\n",
            r#"{"thm":{"all":[4],"levelParams":[],"name":4,"type":4,"value":0}}"#,
            "\n",
            r#"{"in":5,"str":{"pre":0,"str":"usesBoth"}}"#,
            "\n",
            r#"{"ie":7,"const":{"name":1,"us":[]}}"#,
            "\n",
            r#"{"ie":8,"const":{"name":4,"us":[]}}"#,
            "\n",
            r#"{"ie":9,"lam":{"binderInfo":"default","body":7,"name":3,"type":4}}"#,
            "\n",
            r#"{"app":{"arg":8,"fn":9},"ie":10}"#,
            "\n",
            r#"{"thm":{"all":[5],"levelParams":[],"name":5,"type":4,"value":10}}"#,
            "\n",
            r#"{"in":6,"str":{"pre":0,"str":"transitive"}}"#,
            "\n",
            r#"{"ie":11,"const":{"name":5,"us":[]}}"#,
            "\n",
            r#"{"thm":{"all":[6],"levelParams":[],"name":6,"type":4,"value":11}}"#,
            "\n",
            r#"{"in":7,"str":{"pre":0,"str":"unavailable"}}"#,
            "\n",
            r#"{"def":{"all":[7],"hints":"abbrev","levelParams":[],"name":7,"safety":"safe","type":4,"value":0}}"#,
            "\n",
            r#"{"in":8,"str":{"pre":0,"str":"usesAvailableAndUnavailable"}}"#,
            "\n",
            r#"{"ie":12,"const":{"name":7,"us":[]}}"#,
            "\n",
            r#"{"app":{"arg":12,"fn":9},"ie":13}"#,
            "\n",
            r#"{"thm":{"all":[8],"levelParams":[],"name":8,"type":4,"value":13}}"#,
            "\n",
        );
    let run = |workers, stage_theorem_types| {
        let mut origins = Vec::new();
        let mut report = |event: LeanGapProgress<'_>| {
            assert!(!event.observed_gaps_truncated);
            if event.line == 20 && stage_theorem_types {
                let preparation = event.theorem_type_preparation.unwrap();
                assert!(preparation.staged && preparation.checking_steps > 0);
                assert!(
                    event.checking_attempts[0]
                        .unwrap()
                        .type_checking_steps
                        .is_none()
                );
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
                input.as_bytes(),
                &[],
                NonZeroUsize::MIN,
                LeanParallelGapOptions {
                    workers,
                    pipeline_input: false,
                    stage_theorem_types,
                },
                |_| false,
                |event, _| report(event),
            )
        }
        .unwrap();
        origins
    };
    let origins = run(NonZeroUsize::MIN, false);
    assert_eq!(run(NonZeroUsize::new(4).unwrap(), false), origins);
    assert_eq!(run(NonZeroUsize::new(4).unwrap(), true), origins);
    assert_eq!(
        origins,
        [
            (12, None, vec![], vec![]),
            (14, None, vec![], vec![]),
            (20, Some(12), vec![12, 14], vec![]),
            (23, Some(12), vec![12, 14], vec![]),
            (25, None, vec![], vec![]),
            (29, Some(25), vec![12], vec![25]),
        ]
    );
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
        writeln!(
            input,
            r#"{{"in":{name},"str":{{"pre":0,"str":"name{name}"}}}}"#
        )
        .unwrap();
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
                input.as_bytes(),
                &[],
                NonZeroUsize::MIN,
                LeanParallelGapOptions {
                    workers,
                    pipeline_input: pipelined,
                    stage_theorem_types: false,
                },
                select,
                report,
            )
        } else if pipelined {
            scan_export_gaps_with_pipelined_input(
                input.as_bytes(),
                &[],
                NonZeroUsize::MIN,
                select,
                report,
            )
        } else {
            scan_export_gaps_with_diagnostics(
                input.as_bytes(),
                &[],
                NonZeroUsize::MIN,
                select,
                report,
            )
        }
        .unwrap_err();
        assert_eq!(error.line, input.lines().count());
        assert_eq!(events.len(), 2);
        (events, error.message)
    };
    let serial = run(NonZeroUsize::MIN, false);
    assert_eq!(run(NonZeroUsize::MIN, true), serial);
    assert_eq!(run(NonZeroUsize::new(4).unwrap(), true), serial);

    let error = scan_export_gaps_with_pipelined_input(
        input.as_bytes(),
        &[],
        NonZeroUsize::MIN,
        |_| false,
        |_, _| Err(io::Error::new(io::ErrorKind::BrokenPipe, "closed report")),
    )
    .unwrap_err();
    assert_eq!(error.line, 12);
    assert!(error.message.contains("closed report"));

    let error = scan_export_gaps_parallel_with_diagnostics(
        input.as_bytes(),
        &[],
        NonZeroUsize::MIN,
        LeanParallelGapOptions {
            workers: NonZeroUsize::new(4).unwrap(),
            pipeline_input: true,
            stage_theorem_types: false,
        },
        |_| false,
        |_, _| Err(io::Error::new(io::ErrorKind::BrokenPipe, "closed report")),
    )
    .unwrap_err();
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
    assert_eq!(
        check_export_parallel(input.as_bytes(), &[], workers).unwrap(),
        serial
    );
    assert_eq!(
        check_export_parallel_with_staged_theorem_types(input.as_bytes(), &[], workers).unwrap(),
        serial,
    );

    let mut bad = input.replacen(r#""type":4,"value":6"#, r#""type":4,"value":0"#, 1);
    bad.push_str("{broken json}\n");
    let serial = check_export(bad.as_bytes()).unwrap_err();
    let parallel = check_export_parallel(bad.as_bytes(), &[], workers).unwrap_err();
    assert_eq!(serial.line, 12);
    assert_eq!(
        (parallel.line, &parallel.message),
        (serial.line, &serial.message)
    );
    let staged =
        check_export_parallel_with_staged_theorem_types(bad.as_bytes(), &[], workers).unwrap_err();
    assert_eq!((staged.line, staged.message), (serial.line, serial.message));

    let history = REPLAY.split_once(r#"{"thm":{"all":[1]"#).unwrap().0;
    let forward = history.to_owned()
        + concat!(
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
    use neco_rs::proofs::lean_export::{
        LeanGapProgress, scan_export_gaps, scan_export_gaps_parallel,
    };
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
                input.as_bytes(),
                &[],
                NonZeroUsize::MIN,
                NonZeroUsize::new(4).unwrap(),
                report,
            )
        } else {
            scan_export_gaps(input.as_bytes(), &[], NonZeroUsize::MIN, report)
        }
        .unwrap_err();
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
