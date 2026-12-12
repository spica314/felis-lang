//! Opt-in, strict replay with independent theorem checks in flight.

use super::{
    CheckedDeclaration, ClosedBooleanProgram, Declaration, DeclarationKind, ExpandedDefinition,
    KResult, KernelContext, KernelEnvironment, LeanAxiom, LeanGapProgress, LeanGapTypePreparation, LeanGapWorkerCheckCost, LeanReplayCacheStats, LeanReplayDiagnostics, LeanTheoremCheckAttempt,
    LeanTheoremReplayStats, Level, MAX_THEOREM_CHECK_ATTEMPTS, ReadError, Reader, Record, Replay, Sort,
    check_export_with_axioms, gaps::{GapObservations, GapReplay, spawn_input_reader}, object,
    scan_export_gaps_with_diagnostics, scan_export_gaps_with_pipelined_input,
};
use std::{
    io::{self, BufRead},
    num::NonZeroUsize,
    sync::{Arc, Mutex, atomic::Ordering, mpsc},
    thread,
    time::{Duration, Instant},
};

const CHECKER_STACK_SIZE: usize = 64 * 1024 * 1024;

/// Checks an export using up to `workers` concurrent theorem checks.
///
/// A theorem enters a batch only when its type and proof expand against
/// already published declarations. Other declarations and theorem dependencies
/// drain the batch. Results and errors are committed in source order.
pub fn check_export_parallel(
    input: impl BufRead + Send,
    allowed_axioms: &[LeanAxiom],
    workers: NonZeroUsize,
) -> Result<Vec<CheckedDeclaration>, ReadError> {
    check_export_with_workers(input, allowed_axioms, workers, false)
}

/// Strictly checks an export while staging well-formed opaque theorem types.
///
/// A worker can import the type of an earlier theorem while its proof is
/// running. The driver checks every proof and commits results in source
/// order. Transparent declarations remain barriers.
pub fn check_export_parallel_with_staged_theorem_types(
    input: impl BufRead + Send,
    allowed_axioms: &[LeanAxiom],
    workers: NonZeroUsize,
) -> Result<Vec<CheckedDeclaration>, ReadError> {
    check_export_with_workers(input, allowed_axioms, workers, true)
}

fn check_export_with_workers(
    input: impl BufRead + Send,
    allowed_axioms: &[LeanAxiom],
    workers: NonZeroUsize,
    stage_theorem_types: bool,
) -> Result<Vec<CheckedDeclaration>, ReadError> {
    if workers == NonZeroUsize::MIN {
        return check_export_with_axioms(input, allowed_axioms);
    }
    let reader = Reader::new(input)?;
    on_driver(move || drive(reader, allowed_axioms, workers.get(), None, stage_theorem_types))
}

/// Surveys declaration failures with independent theorem checks in flight.
/// Callbacks run in source order on the replay driver. A failed worker check
/// is repeated serially before updating provisional declarations and origins.
pub fn scan_export_gaps_parallel(
    input: impl BufRead + Send,
    allowed_axioms: &[LeanAxiom],
    budget_multiplier: NonZeroUsize,
    workers: NonZeroUsize,
    mut report: impl FnMut(LeanGapProgress<'_>) -> io::Result<()> + Send,
) -> Result<(), ReadError> {
    scan_export_gaps_parallel_with_diagnostics(
        input,
        allowed_axioms,
        budget_multiplier,
        LeanParallelGapOptions { workers, pipeline_input: false, stage_theorem_types: false },
        |_| false,
        |gap, _| report(gap),
    )
}

/// Options for the parallel Lean declaration survey.
pub struct LeanParallelGapOptions {
    pub workers: NonZeroUsize,
    pub pipeline_input: bool,
    pub stage_theorem_types: bool,
}

/// Surveys gaps using a bounded theorem worker pool and optional input read-ahead.
/// A selected line is checked with diagnostics on the driver in source order.
/// The selector can run while earlier theorems are still in flight.
pub fn scan_export_gaps_parallel_with_diagnostics(
    input: impl BufRead + Send,
    allowed_axioms: &[LeanAxiom],
    budget_multiplier: NonZeroUsize,
    options: LeanParallelGapOptions,
    mut profile_line: impl FnMut(usize) -> bool + Send,
    mut report: impl FnMut(LeanGapProgress<'_>, Option<LeanReplayDiagnostics>) -> io::Result<()> + Send,
) -> Result<(), ReadError> {
    let LeanParallelGapOptions { workers, pipeline_input, stage_theorem_types } = options;
    if workers == NonZeroUsize::MIN {
        return if pipeline_input {
            scan_export_gaps_with_pipelined_input(input, allowed_axioms, budget_multiplier, profile_line, report)
        } else {
            scan_export_gaps_with_diagnostics(input, allowed_axioms, budget_multiplier, profile_line, report)
        };
    }
    let reader = Reader::new(input)?;
    on_driver(move || {
        let survey = GapSurvey { budget_multiplier, profile_line: &mut profile_line, report: &mut report };
        if pipeline_input {
            thread::scope(|scope| {
                let records = spawn_input_reader(scope, reader)?.into_iter().flatten();
                drive(records, allowed_axioms, workers.get(), Some(survey), stage_theorem_types)
            })?;
        } else {
            drive(reader, allowed_axioms, workers.get(), Some(survey), stage_theorem_types)?;
        }
        Ok(())
    })
}

type GapReport<'a> =
    dyn FnMut(LeanGapProgress<'_>, Option<LeanReplayDiagnostics>) -> io::Result<()> + 'a;

struct GapSurvey<'a> {
    budget_multiplier: NonZeroUsize,
    profile_line: &'a mut dyn FnMut(usize) -> bool,
    report: &'a mut GapReport<'a>,
}

fn on_driver<T: Send>(run: impl FnOnce() -> Result<T, ReadError> + Send) -> Result<T, ReadError> {
    thread::scope(|scope| {
        let driver = thread::Builder::new()
            .name("lean-export-driver".into())
            .stack_size(CHECKER_STACK_SIZE)
            .spawn_scoped(scope, run)
            .map_err(|error| ReadError {
                line: 1,
                message: format!("could not start Lean replay driver: {error}"),
            })?;
        driver.join().unwrap_or_else(|panic| std::panic::resume_unwind(panic))
    })
}

fn drive(
    records: impl IntoIterator<Item = Result<Record, ReadError>>,
    allowed_axioms: &[LeanAxiom],
    workers: usize,
    survey: Option<GapSurvey<'_>>,
    stage_theorem_types: bool,
) -> Result<Vec<CheckedDeclaration>, ReadError> {
    thread::scope(|scope| {
        let mut replay = Replay::new(allowed_axioms);
        let (mut profile_line, mut report) = if let Some(survey) = survey {
            replay.gaps = Some(GapReplay::new(survey.budget_multiplier));
            (Some(survey.profile_line), Some(survey.report))
        } else {
            (None, None)
        };
        let mut pool = TheoremPool::new(workers, stage_theorem_types);
        let mut cache_collector = None;
        for (offset, record) in records.into_iter().enumerate() {
            let line = offset + 2;
            let record = match record {
                Ok(record) => record,
                Err(error) => {
                    pool.finish(&mut replay, &mut report)?;
                    return Err(error);
                }
            };
            if let Record::Declaration { kind, payload } = &record {
                let profiled = profile_line.as_mut().is_some_and(|select| select(line));
                if kind == "thm" && !profiled
                    && let Some((expanded, started)) = prepare_theorem(
                        &mut replay, &mut pool, &mut report, line, kind, payload,
                    )?
                {
                    let survey = report.is_some().then(|| SurveyTheorem {
                        record,
                        theorem: replay.theorem_stats.take(),
                        observations: replay.gaps.as_mut().expect("gap replay").take_observations(),
                        started,
                    });
                    pool.submit(scope, &mut replay, line, expanded, survey)
                        .map_err(|message| ReadError { line, message })?;
                    if pool.pending.len() == pool.limit {
                        pool.finish(&mut replay, &mut report)?;
                    }
                    continue;
                }
                pool.finish(&mut replay, &mut report)?;
                if let Some(report) = &mut report {
                    let stats = profiled.then(|| Arc::clone(cache_collector.get_or_insert_with(Arc::default)));
                    report_serial_gap(&mut replay, record, line, stats, None, None, *report)?;
                    continue;
                }
                replay.checking_steps.store(0, Ordering::Relaxed);
            }
            if let Err(message) = replay.consume(record) {
                pool.finish(&mut replay, &mut report)?;
                return Err(ReadError { line, message });
            }
        }
        pool.finish(&mut replay, &mut report)?;
        Ok(replay.checked)
    })
}

fn prepare_theorem(
    replay: &mut Replay<'_>,
    pool: &mut TheoremPool,
    report: &mut Option<&mut GapReport<'_>>,
    line: usize,
    kind: &str,
    payload: &neco_rs_json::JsonValue,
) -> Result<Option<(ExpandedDefinition, Instant)>, ReadError> {
    let fields_and_name = object(payload)
        .and_then(|fields| replay.name_id(fields, "name").map(|name| (fields, name)));
    let (fields, name) = match fields_and_name {
        Ok(parts) => parts,
        Err(_) if report.is_some() => return Ok(None),
        Err(message) => {
            pool.finish(replay, report)?;
            return Err(ReadError { line, message });
        }
    };
    loop {
        if pool.pending.iter().any(|pending| pending.name == name) {
            pool.finish(replay, report)?;
        }
        let started = Instant::now();
        if let Some(gap) = &mut replay.gaps {
            gap.reset_declaration();
        }
        let expanded = replay.expand_definition(kind, fields, name);
        match expanded {
            Ok(expanded) => return Ok(Some((expanded, started))),
            Err(error) => {
                replay.theorem_stats = None;
                if pool.pending.is_empty() {
                    return if report.is_some() {
                        Ok(None)
                    } else {
                        Err(ReadError { line, message: format!("{}: {error}", replay.display_name(name)) })
                    };
                }
                // A constant may refer to a theorem in the current batch.
                pool.finish(replay, report)?;
            }
        }
    }
}

fn report_serial_gap(
    replay: &mut Replay<'_>,
    record: Record,
    line: usize,
    cache_stats: Option<Arc<Mutex<LeanReplayCacheStats>>>,
    worker_check_before_retry: Option<LeanGapWorkerCheckCost>,
    theorem_type_preparation: Option<LeanGapTypePreparation>,
    report: &mut GapReport<'_>,
) -> Result<(), ReadError> {
    let Record::Declaration { kind, .. } = &record else {
        unreachable!("gap report for a declaration");
    };
    let kind = kind.clone();
    let started = Instant::now();
    replay.cache_stats = cache_stats;
    replay.checking_steps.store(0, Ordering::Relaxed);
    let result = replay.consume_gap_record(record, line);
    let elapsed = started.elapsed();
    let mut event = replay.gaps.as_mut().expect("gap replay").progress(
        line, &kind, &result, replay.checking_steps.load(Ordering::Relaxed), elapsed,
    );
    event.theorem = replay.theorem_stats.take();
    event.definition_expansion_limit = replay.definition_expansion_limit.take();
    event.worker_check_before_retry = worker_check_before_retry;
    event.theorem_type_preparation = theorem_type_preparation;
    let diagnostics = replay.cache_stats.take().map(|stats| LeanReplayDiagnostics {
        elapsed,
        cache: std::mem::take(&mut *stats.lock().expect("replay cache collector")),
        theorem: event.theorem,
        definition_expansion_limit: event.definition_expansion_limit,
    });
    report_event(report, event, diagnostics)?;
    replay.checked.clear();
    Ok(())
}

fn report_event(
    report: &mut GapReport<'_>,
    event: LeanGapProgress<'_>,
    diagnostics: Option<LeanReplayDiagnostics>,
) -> Result<(), ReadError> {
    let line = event.line;
    report(event, diagnostics).map_err(|error| ReadError {
        line,
        message: format!("could not report Lean gap survey result: {error}"),
    })
}

struct SurveyTheorem {
    record: Record,
    theorem: Option<LeanTheoremReplayStats>,
    observations: GapObservations,
    started: Instant,
}

struct PendingTheorem {
    line: usize,
    name: u32,
    survey: Option<SurveyTheorem>,
    result: mpsc::Receiver<CheckedTheorem>,
    type_preparation: Option<LeanGapTypePreparation>,
}

struct CheckedTheorem {
    expanded: ExpandedDefinition,
    accepted: bool,
    checking_steps: usize,
    checking_elapsed: Option<Duration>,
    checking_attempts: [Option<LeanTheoremCheckAttempt>; MAX_THEOREM_CHECK_ATTEMPTS],
}

struct TheoremPool {
    limit: usize,
    worker_limit: usize,
    started_workers: usize,
    jobs: mpsc::Sender<TheoremJob>,
    input: Arc<Mutex<mpsc::Receiver<TheoremJob>>>,
    pending: Vec<PendingTheorem>,
    environment: Option<Arc<TheoremEnvironment>>,
    stage_theorem_types: bool,
}

impl TheoremPool {
    fn new(worker_limit: usize, stage_theorem_types: bool) -> Self {
        let (jobs, input) = mpsc::channel();
        // Staged types can support longer runs without a dependency barrier.
        // Four pending theorems per worker keep that run fed while bounding
        // the retained expanded proofs.
        let pending_per_worker = if stage_theorem_types { 4 } else { 2 };
        Self {
            limit: worker_limit.saturating_mul(pending_per_worker),
            worker_limit,
            started_workers: 0,
            jobs,
            input: Arc::new(Mutex::new(input)),
            pending: Vec::new(),
            environment: None,
            stage_theorem_types,
        }
    }

    fn submit<'scope, 'env: 'scope>(
        &mut self,
        scope: &'scope thread::Scope<'scope, 'env>,
        replay: &mut Replay<'_>,
        line: usize,
        expanded: ExpandedDefinition,
        survey: Option<SurveyTheorem>,
    ) -> KResult<()> {
        if self.started_workers < self.worker_limit && self.started_workers == self.pending.len() {
            spawn_theorem_checker(scope, Arc::clone(&self.input))?;
            self.started_workers += 1;
        }
        let environment = self.environment.get_or_insert_with(|| Arc::new(TheoremEnvironment {
            kernel: replay.kernel_environment(),
            boolean_symbols: replay.checked_boolean_decision()
                .and_then(|decision| Some((decision, replay.checked_boolean_constructors()?))),
            budget_multiplier: replay.gaps.as_ref().map(|gap| gap.budget_multiplier),
        }));
        let name = expanded.name;
        let type_preparation = self.stage_theorem_types.then(|| stage_theorem_type(replay, &expanded));
        let type_prechecked = type_preparation.is_some_and(|check| check.staged);
        let (send_result, result) = mpsc::sync_channel(1);
        self.jobs.send(TheoremJob { environment: Arc::clone(environment), expanded, send_result, type_prechecked })
            .map_err(|_| String::from("Lean theorem checker stopped accepting jobs"))?;
        self.pending.push(PendingTheorem { line, name, survey, result, type_preparation });
        Ok(())
    }

    fn finish(
        &mut self,
        replay: &mut Replay<'_>,
        report: &mut Option<&mut GapReport<'_>>,
    ) -> Result<(), ReadError> {
        if self.pending.is_empty() {
            return Ok(());
        }
        // Each worker releases the environment before returning. Collect the
        // batch before publishing to avoid copying the theorem-name set.
        self.environment = None;
        let mut results = Vec::with_capacity(self.pending.len());
        for PendingTheorem { line, name, survey, result, type_preparation } in self.pending.drain(..) {
            let result = result.recv().map_err(|_| ReadError {
                line,
                message: "Lean theorem checker stopped before returning its result".into(),
            })?;
            results.push((line, name, survey, result, type_preparation));
        }
        // Serial recovery must only see the strictly accepted prefix. The
        // worker results own their already-expanded references.
        for &(_, name, _, _, prepared) in &results {
            if prepared.is_some_and(|check| check.staged) {
                replay.declarations.remove(&name).expect("staged theorem type");
            }
        }
        if let Some(gaps) = &mut replay.gaps {
            gaps.staged_theorem_types.clear();
        }
        for (line, name, survey, result, prepared) in results {
            if let Some(mut survey) = survey {
                let report = report.as_mut().expect("parallel gap report");
                if result.accepted && survey.observations.resolve_staged_dependencies(replay) {
                    report_parallel_gap(replay, result, survey, line, prepared, *report)?;
                } else {
                    let worker_cost = LeanGapWorkerCheckCost {
                        checking_steps: result.checking_steps,
                        checking_elapsed: result.checking_elapsed.expect("gap worker check elapsed"),
                    };
                    report_serial_gap(replay, survey.record, line, None, Some(worker_cost), prepared, *report)?;
                }
                continue;
            }
            let checked = if result.accepted {
                publish_theorem(replay, result.expanded)
            } else {
                // Worker interleaving can change the available cache entries.
                // Recheck in source order before concluding that the proof failed.
                replay.checking_steps.store(0, Ordering::Relaxed);
                let expanded = result.expanded;
                let check = expanded.check(
                    true, false, false, || replay.kernel(),
                    |value| replay.checked_boolean_program(value),
                );
                replay.finish_definition(expanded, check)
            };
            checked.map_err(|error| ReadError {
                line,
                message: format!("{}: {error}", replay.display_name(name)),
            })?;
        }
        Ok(())
    }
}

fn stage_theorem_type(
    replay: &mut Replay<'_>,
    expanded: &ExpandedDefinition,
) -> LeanGapTypePreparation {
    const STAGED_TYPE_CHECKING_STEPS: usize = 16_000_000;
    let started = Instant::now();
    replay.checking_steps.store(0, Ordering::Relaxed);
    let mut kernel = replay.kernel();
    kernel.configure_lean_declaration(expanded.body_occurrences, true);
    kernel.extend_lean_checking_budget(STAGED_TYPE_CHECKING_STEPS);
    kernel.configure_lean_theorem_normalization(expanded.body_occurrences, &expanded.ty);
    let staged = kernel.sort(&expanded.ty, &mut KernelContext::new()).ok()
        == Some(Sort::Lean(Level::number(0)));
    drop(kernel);
    let checking_steps = replay.checking_steps.load(Ordering::Relaxed);
    let checking_elapsed = started.elapsed();
    if staged {
        let previous = replay.declarations.insert(expanded.name, Declaration {
            parameters: expanded.parameters.clone(),
            ty: Arc::new(expanded.ty.clone()),
            body: None,
        });
        debug_assert!(previous.is_none());
        if let Some(gaps) = &mut replay.gaps {
            gaps.staged_theorem_types.insert(expanded.name);
        }
    }
    LeanGapTypePreparation { checking_steps, checking_elapsed, staged }
}

fn publish_theorem(replay: &mut Replay<'_>, expanded: ExpandedDefinition) -> KResult<()> {
    replay.publish(
        expanded.name,
        Declaration { parameters: expanded.parameters, ty: Arc::new(expanded.ty), body: None },
        DeclarationKind::Theorem,
    )
}

fn report_parallel_gap(
    replay: &mut Replay<'_>,
    result: CheckedTheorem,
    survey: SurveyTheorem,
    line: usize,
    theorem_type_preparation: Option<LeanGapTypePreparation>,
    report: &mut GapReport<'_>,
) -> Result<(), ReadError> {
    let mut theorem = survey.theorem;
    if let Some(stats) = &mut theorem {
        stats.checking_attempts = result.checking_attempts;
        stats.checking_elapsed = result.checking_elapsed;
    }
    let name = result.expanded.name;
    publish_theorem(replay, result.expanded).map_err(|message| ReadError { line, message })?;
    let displayed_name = replay.checked.pop().expect("published theorem").name;
    let gap = replay.gaps.as_mut().expect("gap replay");
    gap.register_parallel_theorem(name, displayed_name, survey.observations, result.checking_attempts);
    let accepted = Ok(());
    let mut event = gap.progress(line, "thm", &accepted, result.checking_steps, survey.started.elapsed());
    event.theorem = theorem;
    event.theorem_type_preparation = theorem_type_preparation;
    report_event(report, event, None)
}

struct TheoremEnvironment {
    kernel: KernelEnvironment,
    boolean_symbols: Option<(String, [String; 2])>,
    budget_multiplier: Option<NonZeroUsize>,
}

struct TheoremJob {
    environment: Arc<TheoremEnvironment>,
    expanded: ExpandedDefinition,
    send_result: mpsc::SyncSender<CheckedTheorem>,
    type_prechecked: bool,
}

fn spawn_theorem_checker<'scope, 'env: 'scope>(
    scope: &'scope thread::Scope<'scope, 'env>,
    input: Arc<Mutex<mpsc::Receiver<TheoremJob>>>,
) -> KResult<()> {
    thread::Builder::new()
        .name("lean-theorem-checker".into())
        .stack_size(CHECKER_STACK_SIZE)
        .spawn_scoped(scope, move || {
            loop {
                let job = input.lock().expect("Lean theorem input queue").recv();
                let Ok(TheoremJob { environment, expanded, send_result, type_prechecked }) = job else {
                    break;
                };
                let steps = Arc::default();
                let result = expanded.check(
                    true,
                    environment.budget_multiplier.is_some(),
                    type_prechecked,
                    || environment.kernel.clone().start(Arc::clone(&steps), None, None, environment.budget_multiplier),
                    |value| {
                        let (decision, constructors) = environment.boolean_symbols.as_ref()?;
                        ClosedBooleanProgram::mentions_decision(value, decision)
                            .then(|| ClosedBooleanProgram::new(decision.clone(), constructors.clone()))
                    },
                );
                let checked = CheckedTheorem {
                    expanded,
                    accepted: result.checked.is_ok(),
                    checking_elapsed: result.checking_elapsed,
                    checking_attempts: result.checking_attempts,
                    checking_steps: {
                        drop(result);
                        steps.load(Ordering::Relaxed)
                    },
                };
                drop(environment);
                if send_result.send(checked).is_err() {
                    break;
                }
            }
        })
        .map_err(|error| format!("could not start Lean theorem checker: {error}"))?;
    Ok(())
}
