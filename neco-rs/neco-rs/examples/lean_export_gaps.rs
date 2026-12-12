use neco_rs::proofs::lean_export::{
    LeanAxiom, LeanGapOutcome, LeanGapProgress, LeanParallelGapOptions, LeanReplayDiagnostics,
    scan_export_gaps_parallel_with_diagnostics, scan_export_gaps_with_diagnostics, scan_export_gaps_with_pipelined_input,
};
use std::{
    env,
    error::Error,
    fs::File,
    io::{self, BufReader, BufWriter, Write},
    num::NonZeroUsize,
    time::{Duration, Instant},
};

fn report_counts(
    output: &mut impl Write,
    [checked, conditional, failed, blocked]: [usize; 4],
    line: usize,
    finished: bool,
) -> io::Result<()> {
    writeln!(
        output,
        "line={line} finished={finished} checked={checked} conditional={conditional} failed={failed} blocked={blocked}"
    )
}

fn main() -> Result<(), Box<dyn Error>> {
    const REPORT_INTERVAL: Duration = Duration::from_secs(30);
    let mut args = env::args().skip(1);
    let usage = "usage: lean_export_gaps FILE [BUDGET_MULTIPLIER] [--standard-axioms] [--gaps-only] [--workers COUNT] [--stage-theorem-types] [--pipeline-input] [--profile-line LINE]...";
    let input = BufReader::new(File::open(args.next().ok_or(usage)?)?);
    let mut multiplier = NonZeroUsize::new(3).unwrap();
    let mut standard_axioms = false;
    let mut gaps_only = false;
    let mut pipeline_input = false;
    let mut workers = None;
    let mut stage_theorem_types = false;
    let mut has_multiplier = false;
    let mut profile_lines = Vec::new();
    while let Some(argument) = args.next() {
        if argument == "--standard-axioms" && !standard_axioms {
            standard_axioms = true;
        } else if argument == "--gaps-only" && !gaps_only {
            gaps_only = true;
        } else if argument == "--pipeline-input" && !pipeline_input {
            pipeline_input = true;
        } else if argument == "--stage-theorem-types" && !stage_theorem_types {
            stage_theorem_types = true;
        } else if argument == "--workers" && workers.is_none() {
            workers = Some(args.next().ok_or(usage)?.parse::<NonZeroUsize>().map_err(|_| usage)?);
        } else if argument == "--profile-line" {
            let line: NonZeroUsize = args.next().ok_or(usage)?.parse().map_err(|_| usage)?;
            profile_lines.push(line.get());
        } else if !has_multiplier {
            multiplier = argument.parse().map_err(|_| usage)?;
            has_multiplier = true;
        } else {
            return Err(usage.into());
        }
    }
    let workers = workers.unwrap_or(NonZeroUsize::MIN);
    let axioms: &[_] = if standard_axioms {
        &[
            LeanAxiom::Propext,
            LeanAxiom::QuotSound,
            LeanAxiom::ClassicalChoice,
        ]
    } else {
        &[]
    };
    let mut output = BufWriter::new(io::stdout());
    writeln!(
        output,
        "line\tkind\tstatus\tsteps\tmicroseconds\tfirst_gap\tprovisional_theorem\tnames\tmessage\ttype_visits\tbody_visits\tbody_materializations\tbody_occurrences\tattempts\tdefinition_expansion_limit\tcanonical_memo_full\tobserved_conditional_gaps\tobserved_blocking_gaps\tobserved_gaps_truncated\tworker_retry_steps\tworker_retry_microseconds\tstage_type_steps\tstage_type_microseconds\tstage_type_ready"
    )?;
    let mut counts = [0usize; 4];
    let mut last_line = 0;
    let mut last_report = Instant::now();
    let replay_result = {
        let select = |line| profile_lines.contains(&line);
        let report = |progress: LeanGapProgress<'_>, diagnostics: Option<LeanReplayDiagnostics>| {
            let profiled = profile_lines.contains(&progress.line);
            if profiled && let Some(stats) = &progress.theorem {
                writeln!(
                    io::stderr().lock(),
                    "Lean theorem replay line {} {:?}\n{stats:#?}",
                    progress.line,
                    progress.names,
                )?;
            }
            if let Some(diagnostics) = diagnostics {
                writeln!(
                    io::stderr().lock(),
                    "Lean declaration line {} {:?}\n{:#?}",
                    progress.line,
                    progress.names,
                    diagnostics.cache,
                )?;
            }
            let (index, status, origin, provisional, message) = match progress.outcome {
                LeanGapOutcome::Checked => (0, "checked", None, false, ""),
                LeanGapOutcome::Conditional { first_gap } => {
                    (1, "conditional", Some(first_gap), false, "")
                }
                LeanGapOutcome::Failed {
                    message,
                    provisional_theorem,
                    conditional_on,
                } => (2, "failed", conditional_on, provisional_theorem, message),
                LeanGapOutcome::Blocked {
                    message,
                    first_gap,
                    provisional_theorem,
                } => (3, "blocked", Some(first_gap), provisional_theorem, message),
            };
            counts[index] += 1;
            last_line = progress.line;
            if !gaps_only || index != 0 {
                write!(
                    output,
                    "{}\t{:?}\t{status}\t{}\t{}\t{}\t{provisional}\t{:?}\t{message:?}",
                    progress.line,
                    progress.kind,
                    progress.checking_steps,
                    progress.elapsed.as_micros(),
                    origin.map_or_else(String::new, |line| line.to_string()),
                    progress.names,
                )?;
                if let Some(stats) = progress.theorem {
                    write!(
                        output,
                        "\t{}\t{}\t{}\t{}",
                        stats.type_term_visits,
                        stats.body_term_visits,
                        stats.body_term_materializations,
                        stats.body_occurrences,
                    )?;
                } else {
                    write!(output, "\t\t\t\t")?;
                }
                write!(output, "\t")?;
                for (index, attempt) in progress
                    .checking_attempts
                    .iter()
                    .flatten()
                    .chain(progress.provisional_type_check.iter())
                    .enumerate()
                {
                    if index > 0 {
                        write!(output, ",")?;
                    }
                    write!(
                        output,
                        "{:?}:{}/{}:{}us",
                        attempt.mode,
                        attempt.checking_steps,
                        attempt.checking_step_limit,
                        attempt.elapsed.as_micros(),
                    )?;
                    if let Some(failure) = attempt.failure {
                        write!(output, ":{failure:?}")?;
                    }
                }
                write!(output, "\t")?;
                if let Some(limit) = progress.definition_expansion_limit {
                    write!(
                        output,
                        "{:?}:{}/{}:{}visits",
                        limit.part, limit.occurrences, limit.occurrence_limit, limit.term_visits,
                    )?;
                }
                write!(output, "\t")?;
                for (index, (attempt, memos)) in progress
                    .checking_attempts
                    .iter()
                    .flatten()
                    .chain(progress.provisional_type_check.iter())
                    .filter_map(|attempt| {
                        let memos = match (attempt.conversion_memo_full, attempt.checking_memo_full)
                        {
                            (false, false) => return None,
                            (true, false) => "conversion",
                            (false, true) => "checking",
                            (true, true) => "conversion+checking",
                        };
                        Some((attempt, memos))
                    })
                    .enumerate()
                {
                    if index > 0 {
                        write!(output, ",")?;
                    }
                    write!(output, "{:?}:{memos}", attempt.mode)?;
                }
                write!(
                    output,
                    "\t{:?}\t{:?}\t{}",
                    progress.observed_conditional_gaps,
                    progress.observed_blocking_gaps,
                    progress.observed_gaps_truncated,
                )?;
                if let Some(worker) = progress.worker_check_before_retry {
                    write!(output, "\t{}\t{}", worker.checking_steps, worker.checking_elapsed.as_micros())?;
                } else {
                    write!(output, "\t\t")?;
                }
                if let Some(prepared) = progress.theorem_type_preparation {
                    writeln!(output, "\t{}\t{}\t{}", prepared.checking_steps, prepared.checking_elapsed.as_micros(), prepared.staged)?;
                } else {
                    writeln!(output, "\t\t\t")?;
                }
                if profiled || index == 2 || (gaps_only && index == 3) {
                    output.flush()?;
                }
            }
            if last_report.elapsed() >= REPORT_INTERVAL {
                output.flush()?;
                report_counts(&mut io::stderr().lock(), counts, last_line, false)?;
                last_report = Instant::now();
            }
            Ok(())
        };
        if workers > NonZeroUsize::MIN {
            scan_export_gaps_parallel_with_diagnostics(
                input, axioms, multiplier, LeanParallelGapOptions { workers, pipeline_input, stage_theorem_types }, select, report,
            )
        } else if pipeline_input {
            scan_export_gaps_with_pipelined_input(input, axioms, multiplier, select, report)
        } else {
            scan_export_gaps_with_diagnostics(input, axioms, multiplier, select, report)
        }
    };
    let flushing = output.flush();
    report_counts(
        &mut io::stderr().lock(),
        counts,
        last_line,
        replay_result.is_ok() && flushing.is_ok(),
    )?;
    replay_result?;
    flushing?;
    Ok(())
}
