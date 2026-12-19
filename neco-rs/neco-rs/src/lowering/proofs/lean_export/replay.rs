//! Public Lean replay API, streaming orchestration, and shared replay state.
//! Declaration traversal and bounded term expansion live in sibling modules.

use super::{
    Expression, Level as ExportLevel, Name, ReadError, Reader, Record, field, integer, object,
    string,
};
use crate::lowering::proofs::kernel::{
    ClosedBooleanProgram, Expr, KResult, Kernel, KernelContext, LeanDeltaPriority, LeanNumeralType,
    LeanTheoremBudget, LeanUniverseCache, Level, MAX_CHECKED_LEAN_TERM_DEPTH,
    MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES, NaturalFunction, NaturalNumbers,
    ProjectedNaturalOperation, Projection, SMALL_LEAN_THEOREM_OCCURRENCES, Sort,
    is_lean_fieldless_type,
};
use neco_rs_json::{JsonEntry, JsonValue};
use std::{
    cell::Cell,
    collections::{BTreeMap, BTreeSet, HashMap, HashSet, VecDeque},
    io::BufRead,
    num::NonZeroUsize,
    ops::{Deref, DerefMut},
    sync::{
        Arc, Mutex, Weak,
        atomic::{AtomicUsize, Ordering},
        mpsc,
    },
    thread,
    time::{Duration, Instant},
};

pub use crate::lowering::proofs::kernel::{
    LeanCacheActivity, LeanCheckFailure, LeanCheckingAdmissionRepeat, LeanCheckingAdmissionSample,
    LeanCheckingFuelCall, LeanCheckingFuelFrame, LeanCheckingFuelTrace, LeanComposedKeyRejections,
    LeanConversionDepthSample, LeanConversionDepthStats, LeanConversionDepthTrace,
    LeanConversionHead, LeanConversionOperand, LeanConversionProbeStats, LeanConversionProbes,
    LeanExactConversionStats, LeanHeadWorkSample, LeanHeadWorkStats, LeanHeadWorkSummary,
    LeanJudgmentKeyStats, LeanNaturalComparisonStats, LeanNormalizationCall,
    LeanNormalizationDepthCalls, LeanNormalizationDepthFrame, LeanNormalizationDepthTrace,
    LeanNormalizationStorage, LeanRepeatedConversion, LeanRepeatedConversionPattern,
    LeanRepeatedNormalization, LeanReplayCacheStats, LeanSharedSyntaxStats,
    LeanSubstitutionAbsenceActivity, LeanUniverseSpecializationStats,
};

mod axioms;
mod engine;
mod expansion;
mod gaps;
mod inductive;
mod natural;
mod natural_divmod;
mod parallel;
mod quotient;
mod raw_occurrences;
mod strings;
#[cfg(test)]
mod tests;

pub use gaps::{
    LeanGapOutcome, LeanGapProgress, LeanGapTypePreparation, LeanGapWorkerCheckCost,
    scan_export_gaps, scan_export_gaps_with_diagnostics, scan_export_gaps_with_pipelined_input,
};
pub use parallel::{
    LeanParallelGapOptions, check_export_parallel, check_export_parallel_with_staged_theorem_types,
    scan_export_gaps_parallel, scan_export_gaps_parallel_with_diagnostics,
};

/// One name published after its declaration was checked.
#[derive(Debug, PartialEq, Eq)]
pub struct CheckedDeclaration {
    pub name: String,
    pub kind: DeclarationKind,
}

#[derive(Debug, PartialEq, Eq)]
pub enum DeclarationKind {
    Definition,
    Opaque,
    Theorem,
    Inductive,
    Constructor,
    Recursor,
    Axiom,
    Quotient,
}

/// A Lean axiom that a caller can explicitly add to the trust base.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LeanAxiom {
    Propext,
    QuotSound,
    ClassicalChoice,
}

/// Resource settings for replay.
#[derive(Clone, Copy, Debug, Default)]
pub struct LeanReplayOptions {
    /// Override the logical checking budget for each declaration record.
    /// The default Lean kernel budget is three million steps, with four
    /// million above 65,536 theorem body occurrences, sixteen million above
    /// 131,072, and thirty-two million above 268,435,456.
    /// Deep bodies and those expanded with early dense sharing can also
    /// use the thirty-two-million-step default.
    /// A theorem that runs out of this default budget while
    /// checking a proof let can receive a separate one-million-step retry.
    /// A transparent definition that exhausts the standard three million
    /// steps can retry with the remainder of a combined sixteen-million-step budget.
    /// Expression expansion, normalization depth and optimization probes
    /// have separate limits.
    pub checking_steps: Option<NonZeroUsize>,
    /// Override the number of expression occurrences allowed when expanding
    /// a theorem proof, counting shared subexpressions at every occurrence.
    /// With no override, replay first tries 600 billion occurrences on 64-bit
    /// hosts and 3 billion on 32-bit hosts. Shared proofs can then use an
    /// independently checked raw occurrence count and bounded physical expansion.
    pub theorem_occurrences: Option<NonZeroUsize>,
}

/// Statistics for one declaration record, including a rejected record.
#[derive(Debug)]
pub struct LeanReplayProgress<'a> {
    pub line: usize,
    /// Steps spent by the logical declaration checker.
    pub checking_steps: usize,
    pub accepted: bool,
    /// Declarations published by this record on success.
    pub declarations: &'a [CheckedDeclaration],
}

/// Optional diagnostics for one declaration record.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanReplayDiagnostics {
    /// Elapsed time spent expanding, checking and registering this record.
    pub elapsed: Duration,
    pub cache: LeanReplayCacheStats,
    /// Present once replay starts expanding a theorem's type.
    pub theorem: Option<LeanTheoremReplayStats>,
    /// Present when expanding a transparent definition reaches a term resource limit.
    pub definition_expansion_limit: Option<LeanDefinitionExpansionLimit>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum LeanDefinitionExpansionPart {
    Type,
    Body,
}

/// Expansion work and input size when a transparent definition exhausted
/// a term resource limit before reaching the checker.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanDefinitionExpansionLimit {
    pub part: LeanDefinitionExpansionPart,
    pub occurrence_limit: usize,
    pub term_visits: usize,
    pub occurrences: usize,
    pub raw_size: Option<LeanRawExpressionSize>,
}

/// Size of the reachable raw expression graph and its unfolded tree.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanRawExpressionSize {
    pub distinct_nodes: usize,
    /// Exact logical occurrences, with the least significant limb first.
    pub logical_occurrences_le: [u64; 5],
}

/// First-attempt work included in the combined type expansion visit counts.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanTheoremTypeBeforeRetry {
    pub term_visits: usize,
    pub universe_visits: usize,
    pub occurrences: usize,
}

/// The route used to check one theorem attempt.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum LeanTheoremCheckMode {
    Initial,
    CheckedDivision,
    CheckedDivisionWithLookup,
    CheckedProofLets,
    ComposedProofLets,
    ComposedSmallProof,
    ComposedSmallProofWithoutProjectionProbes,
    ComposedMediumProof,
    ComposedMediumProofWithNormalizationShapes,
    ShortDenseProof,
    ShortSmallProof,
    ExtendedShortSmallProof,
    DeepConversion,
    StructuralGuards,
    SymbolicNaturals,
    SharedOrdinaryProof,
    ExtendedSharedOrdinaryProof,
    LimitedProjectionSearch,
    ExtendedLimitedProjectionSearch,
    WiderLimitedProjectionSearch,
    WiderCanonicalShapeSlots,
    WiderCanonicalConversionMemo,
    WithoutChangedSubstitutionCache,
    NaturalComparisonHeadroom,
    ClosedBooleanProgram,
    WithoutProjectionProbes,
    ProvisionalTheoremType,
}

const MAX_THEOREM_CHECK_ATTEMPTS: usize = 5;
const WIDER_CANONICAL_SHAPE_CHECKING_STEPS: usize = 128_000_000;
const LONG_SHARED_ORDINARY_CHECKING_STEPS: usize = 112_000_000;
const EXTENDED_SHARED_ORDINARY_CHECKING_STEPS: usize = 320_000_000;

/// Result of one attempt, including errors superseded by the public error.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanTheoremCheckAttempt {
    pub mode: LeanTheoremCheckMode,
    /// The bound on logical checking steps, excluding a separate evaluator allowance.
    pub checking_step_limit: usize,
    pub checking_steps: usize,
    /// Steps spent checking the declared type. A retry can use a proposition
    /// already established in the same declaration, for which this is absent.
    pub type_checking_steps: Option<usize>,
    /// The canonical conversion memo had reached an entry or slot limit.
    pub conversion_memo_full: bool,
    /// The canonical checking memo had reached an entry or slot limit.
    pub checking_memo_full: bool,
    pub elapsed: Duration,
    /// Present if the attempt failed.
    pub failure: Option<LeanCheckFailure>,
}

/// Work spent expanding and checking a theorem in this declaration record.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanTheoremReplayStats {
    pub type_expansion_elapsed: Duration,
    pub type_expanded: bool,
    pub type_term_visits: usize,
    /// Actual materializations in the retry that separately budgets visits.
    pub type_term_materializations: Option<usize>,
    pub type_universe_visits: usize,
    /// Occurrences in the expanded type, including shared descendants.
    pub type_occurrences: usize,
    pub type_occurrence_limit: usize,
    /// Work consumed in the first type expansion before a retry.
    pub type_before_retry: Option<LeanTheoremTypeBeforeRetry>,
    /// Raw count computed separately after an occurrence limit rejection.
    pub type_raw_size_after_limit: Option<LeanRawExpressionSize>,
    pub body_expansion_elapsed: Duration,
    pub body_expanded: bool,
    /// Greatest expansion depth reached in the final body attempt.
    pub body_depth: usize,
    /// Work discarded before a second expansion with normalized imports.
    pub body_before_retry: Option<LeanTheoremBodyBeforeRetry>,
    /// Distinct normalized shapes indexed in the final expansion attempt.
    pub body_import_shapes: usize,
    /// Visits to the physical expression graph, including sharing lookups.
    pub body_term_visits: usize,
    /// Visits that expand a node and can enqueue its children.
    pub body_term_materializations: usize,
    /// Expanded level visits charged for new universe requests.
    pub body_universe_visits: usize,
    /// Previously normalized levels reused by whole expression requests.
    pub body_universe_memo_reuses: usize,
    /// Universe nodes expanded after accounting for normalized level reuse.
    pub body_universe_normalizations: usize,
    /// Occurrences charged to the budget, including shared descendants.
    /// An expansion that fails can report a partial count.
    /// An exact wide count larger than usize is reported here as usize::MAX.
    pub body_occurrences: usize,
    pub body_occurrence_limit: usize,
    /// Exact occurrence limit for wide expansion, with the least significant limb first.
    pub body_wide_occurrence_limit: Option<[u64; 5]>,
    /// Raw count used for wide expansion or measured after a body size rejection.
    pub body_raw_size_after_limit: Option<LeanRawExpressionSize>,
    /// Time spent checking the type and body, including any proof-let retry.
    pub checking_elapsed: Option<Duration>,
    /// Attempts in execution order. Unused entries are empty.
    pub checking_attempts: [Option<LeanTheoremCheckAttempt>; MAX_THEOREM_CHECK_ATTEMPTS],
}

/// Work in the initial theorem body expansion, when it had to be retried.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanTheoremBodyBeforeRetry {
    pub term_visits: usize,
    pub term_materializations: usize,
    pub universe_visits: usize,
    pub universe_memo_reuses: usize,
}

/// Replays a small, axiom-free export fragment. Supported declarations are
/// safe definitions and opaque constants, theorems, single inductive families with direct recursion
/// and indices, projections from supported structures, and Lean's canonical
/// `Eq`, `Eq.refl`, `Eq.rec` and quotient primitives. Every declaration must be supported.
pub fn check_export(input: impl BufRead) -> Result<Vec<CheckedDeclaration>, ReadError> {
    check_export_with_axioms(input, &[])
}

/// Replays an export with exactly the listed axioms permitted. A permitted
/// axiom is checked against its built-in signature and reported as an axiom.
pub fn check_export_with_axioms(
    input: impl BufRead,
    allowed_axioms: &[LeanAxiom],
) -> Result<Vec<CheckedDeclaration>, ReadError> {
    check_export_with_options(input, allowed_axioms, LeanReplayOptions::default(), |_| {})
}

/// Replays an export with a caller-selected checking budget and reports the
/// work done for each declaration record as it finishes.
pub fn check_export_with_options(
    input: impl BufRead,
    allowed_axioms: &[LeanAxiom],
    options: LeanReplayOptions,
    mut report: impl FnMut(LeanReplayProgress<'_>),
) -> Result<Vec<CheckedDeclaration>, ReadError> {
    replay_export(
        input,
        allowed_axioms,
        options,
        None,
        None,
        |progress, _, _| {
            report(progress);
            Ok(())
        },
    )
}

/// Replays an export and reports per-record duration, theorem expansion work
/// and judgment cache activity.
/// Statistics collection is opt-in and does not change the checking budget.
pub fn check_export_with_diagnostics(
    input: impl BufRead,
    allowed_axioms: &[LeanAxiom],
    options: LeanReplayOptions,
    mut report: impl FnMut(LeanReplayProgress<'_>, LeanReplayDiagnostics),
) -> Result<Vec<CheckedDeclaration>, ReadError> {
    replay_export(
        input,
        allowed_axioms,
        options,
        Some(&mut |_| true),
        None,
        |progress, diagnostics, _| {
            report(
                progress,
                diagnostics.expect("cache profiling is enabled for every declaration"),
            );
            Ok(())
        },
    )
}

fn replay_export(
    input: impl BufRead,
    allowed_axioms: &[LeanAxiom],
    options: LeanReplayOptions,
    profile_line: Option<&mut dyn FnMut(usize) -> bool>,
    gap_budget_multiplier: Option<NonZeroUsize>,
    report: impl FnMut(
        LeanReplayProgress<'_>,
        Option<LeanReplayDiagnostics>,
        Option<LeanGapProgress<'_>>,
    ) -> Result<(), ReadError>,
) -> Result<Vec<CheckedDeclaration>, ReadError> {
    let reader = Reader::new(input)?;
    replay_records(
        reader,
        allowed_axioms,
        options,
        profile_line,
        gap_budget_multiplier,
        report,
    )
}

fn replay_records(
    records: impl IntoIterator<Item = Result<Record, ReadError>>,
    allowed_axioms: &[LeanAxiom],
    options: LeanReplayOptions,
    mut profile_line: Option<&mut dyn FnMut(usize) -> bool>,
    gap_budget_multiplier: Option<NonZeroUsize>,
    mut report: impl FnMut(
        LeanReplayProgress<'_>,
        Option<LeanReplayDiagnostics>,
        Option<LeanGapProgress<'_>>,
    ) -> Result<(), ReadError>,
) -> Result<Vec<CheckedDeclaration>, ReadError> {
    thread::scope(|scope| {
        let mut replay = Box::new(Replay::new(allowed_axioms));
        let mut worker = None;
        replay.options = options;
        replay.gaps = gap_budget_multiplier.map(gaps::GapReplay::new);
        let mut cache_collector = None;
        for (offset, record) in records.into_iter().enumerate() {
            let line = offset + 2;
            let record = record?;
            let declaration = matches!(record, Record::Declaration { .. });
            let kind = match (&record, replay.gaps.as_ref()) {
                (Record::Declaration { kind, .. }, Some(_)) => kind.clone(),
                _ => String::new(),
            };
            let first = replay.checked.len();
            let profiled = declaration && profile_line.as_mut().is_some_and(|select| select(line));
            let start = (declaration && (profiled || replay.gaps.is_some())).then(Instant::now);
            let result = if declaration {
                replay.cache_stats =
                    profiled.then(|| Arc::clone(cache_collector.get_or_insert_with(Arc::default)));
                replay.checking_steps.store(0, Ordering::Relaxed);
                let worker = match &mut worker {
                    Some(worker) => worker,
                    None => worker.insert(
                        DeclarationWorker::start(scope)
                            .map_err(|message| ReadError { line, message })?,
                    ),
                };
                let (returned, result) = worker
                    .check(replay, record, line)
                    .map_err(|message| ReadError { line, message })?;
                replay = returned;
                result
            } else {
                replay.consume(record)
            };
            if declaration {
                let elapsed = start.map_or(Duration::ZERO, |start| start.elapsed());
                let theorem = replay.theorem_stats.take();
                let definition_expansion_limit = replay.definition_expansion_limit.take();
                report(
                    LeanReplayProgress {
                        line,
                        checking_steps: replay.checking_steps.load(Ordering::Relaxed),
                        accepted: result.is_ok(),
                        declarations: if result.is_ok() {
                            &replay.checked[first..]
                        } else {
                            &[]
                        },
                    },
                    replay
                        .cache_stats
                        .as_ref()
                        .map(|stats| LeanReplayDiagnostics {
                            elapsed,
                            cache: std::mem::take(
                                &mut *stats.lock().expect("replay cache collector"),
                            ),
                            theorem,
                            definition_expansion_limit,
                        }),
                    replay.gaps.as_mut().map(|gaps| {
                        let mut progress = gaps.progress(
                            line,
                            &kind,
                            &result,
                            replay.checking_steps.load(Ordering::Relaxed),
                            elapsed,
                        );
                        progress.theorem = theorem;
                        progress.definition_expansion_limit = definition_expansion_limit;
                        progress
                    }),
                )?;
            }
            if declaration && replay.gaps.is_some() {
                replay.checked.clear();
                continue;
            }
            result.map_err(|message| ReadError { line, message })?;
        }
        Ok(replay.checked)
    })
}

// Keep report callbacks on their caller's thread. Ownership of the replay
// passes to the checker for exactly one declaration at a time.
struct DeclarationWorker<'scope, 'axioms> {
    jobs: mpsc::SyncSender<(Box<Replay<'axioms>>, Record, usize)>,
    results: mpsc::Receiver<(Box<Replay<'axioms>>, KResult<()>)>,
    thread: Option<thread::ScopedJoinHandle<'scope, ()>>,
}

impl<'scope, 'axioms: 'scope> DeclarationWorker<'scope, 'axioms> {
    fn start(scope: &'scope thread::Scope<'scope, 'axioms>) -> KResult<Self> {
        let (jobs, incoming) = mpsc::sync_channel::<(Box<Replay<'axioms>>, Record, usize)>(0);
        let (outgoing, results) = mpsc::sync_channel(0);
        let thread = thread::Builder::new()
            .stack_size(64 * 1024 * 1024)
            .spawn_scoped(scope, move || {
                while let Ok((mut replay, record, line)) = incoming.recv() {
                    let result = if replay.gaps.is_some() {
                        replay.consume_gap_record(record, line)
                    } else {
                        replay.consume(record)
                    };
                    if outgoing.send((replay, result)).is_err() {
                        break;
                    }
                }
            })
            .map_err(|error| format!("could not start Lean declaration checker: {error}"))?;
        Ok(Self {
            jobs,
            results,
            thread: Some(thread),
        })
    }

    fn check(
        &mut self,
        replay: Box<Replay<'axioms>>,
        record: Record,
        line: usize,
    ) -> KResult<(Box<Replay<'axioms>>, KResult<()>)> {
        if self.jobs.send((replay, record, line)).is_ok()
            && let Ok(result) = self.results.recv()
        {
            return Ok(result);
        }
        if let Err(panic) = self.thread.take().expect("running checker").join() {
            std::panic::resume_unwind(panic);
        }
        Err("Lean declaration checker stopped before returning its result".into())
    }
}

// Replay expands expression IDs into the existing tree kernel. Bound the
// expansion independently of the streaming reader and the kernel's fuel.
const MAX_EXPANDED_NODES: usize = 16_384;
const MAX_UNSHARED_INDUCTIVE_NODES: usize = 131_072;
const MAX_COMPACT_INDUCTIVE_TYPE_NODES: usize = 393_216;
const MAX_COMPACT_INDUCTIVE_TYPE_RAW_NODES: usize = 4096;
// A recursor body can contain both the constructor telescope and its rule.
const MAX_UNSHARED_RECURSOR_BODY_NODES: usize = 163_840;
// Theorem types can refer to the same large dependent type many times.
const MAX_UNSHARED_THEOREM_TYPE_NODES: usize = 33_554_432;
const MAX_WIDE_THEOREM_TYPE_OCCURRENCES: usize = 1_073_741_824;
const MAX_COMPACT_THEOREM_TYPE_OCCURRENCES: usize = if usize::BITS >= 64 {
    17_179_869_184u64 as usize
} else {
    MAX_WIDE_THEOREM_TYPE_OCCURRENCES
};
// Raw IDs can collapse to the same scoped import shape. This census is
// bounded separately from the type retry's visits and materializations.
const MAX_WIDE_THEOREM_TYPE_RAW_NODES: usize = 131_072;
// Theorem proofs are discarded after checking, unlike transparent bodies.
const MAX_THEOREM_BODY_MATERIALIZATIONS: usize = 131_072;
const MAX_LARGE_DENSE_BODY_MATERIALIZATIONS: usize = 393_216;
const MAX_LARGE_BODY_RETRY_RAW_NODES: usize = 262_144;
const MAX_EXTENDED_COMPACT_BODY_RAW_NODES: usize = 1_048_576;
const MAX_EXTENDED_COMPACT_BODY_MATERIALIZATIONS: usize = 1_048_576;
const EXPRESSION_OCCURRENCE_LIMIT: &str =
    "Lean replay expansion limit exceeded (expression occurrences)";
const EXPRESSION_DEPTH_LIMIT: &str = "Lean replay expression depth limit exceeded";
const TERM_MATERIALIZATION_LIMIT: &str =
    "Lean replay expansion limit exceeded (term materializations)";
const TERM_VISIT_LIMIT: &str = "Lean replay expansion limit exceeded (term visits)";
const MAX_WIDE_THEOREM_OCCURRENCES: [u64; 5] = [0, 0, 0, 0, 1 << 16];
const MAX_THEOREM_BODY_UNIVERSE_NODES: usize = 32_768;
const MAX_THEOREM_BODY_UNIVERSE_REUSES: usize = MAX_THEOREM_BODY_MATERIALIZATIONS;
const UNIVERSE_LIMIT: &str = "Lean replay universe level expansion limit exceeded";
// Logical occurrences account for shared uses independently of the
// expanded graph size and the kernel's checking budget.
const MAX_UNSHARED_THEOREM_NODES: usize = if usize::BITS >= 64 {
    600_000_000_000u64 as usize
} else {
    3_000_000_000
};
// Definition types and bodies are retained. Bound each independently of
// the proof body options.
const MAX_DEFINITION_NODES: usize = 24_576;
const MAX_UNSHARED_DEFINITION_TYPE_NODES: usize = 8_388_608;
const MAX_UNSHARED_DEFINITION_BODY_NODES: usize = 18_874_368;
const MAX_SMALL_DEFINITION_RETRY_RAW_NODES: usize = 8_192;
const MAX_COMPACT_DEFINITION_RAW_NODES: usize = 16_384;
const MAX_COMPACT_DEFINITION_TYPE_OCCURRENCES: usize = 134_217_728;
const MAX_COMPACT_DEFINITION_BODY_OCCURRENCES: usize = 268_435_456;
const MAX_LARGE_DEFINITION_RAW_NODES: usize = 65_536;
const MAX_LARGE_DEFINITION_OCCURRENCES: usize = 1_073_741_824;
// Elaborated definitions can contain several hundred nested expressions.
// This bound also applies when retaining the expanded tree for later use.
const MAX_DEPTH: usize = 384;
const STANDARD_THEOREM_BODY_DEPTH: usize = 1024;
const LARGE_ORDINARY_THEOREM_BODY_DEPTH: usize = 320;
const SHARED_ORDINARY_THEOREM_BODY_DEPTH: usize = 224;
const SHARED_ORDINARY_THEOREM_BODY_MATERIALIZATIONS: usize = 49_152;
const SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES: usize = 16_777_216;
const MAX_SHARED_ORDINARY_RETRY_OCCURRENCES: usize = 67_108_864;
const DEEP_SHARED_ORDINARY_THEOREM_BODY_DEPTH: usize = 448;
const DEEP_SHARED_ORDINARY_THEOREM_BODY_MATERIALIZATIONS: usize = 32_768;
const DEEP_COMPACT_ORDINARY_THEOREM_BODY_DEPTH: usize = 768;
const DEEP_COMPACT_ORDINARY_THEOREM_BODY_MATERIALIZATIONS: usize = 24_576;
const DEEP_SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES: usize = 134_217_728;
const MAX_THEOREM_BODY_DEPTH: usize = MAX_CHECKED_LEAN_TERM_DEPTH;
const MIN_PROACTIVE_IMPORT_SHAPE_OCCURRENCES: usize = 67_108_864;
const MAX_MEDIUM_DENSE_BODY_OCCURRENCES: u64 = 134_217_728;
const MAX_LARGE_DENSE_BODY_OCCURRENCES: u64 = 1_073_741_824;
const MAX_WIDE_SCOPE_BODY_OCCURRENCES: u64 = 4 * MAX_LARGE_DENSE_BODY_OCCURRENCES;
const MIN_DENSE_BODY_RAW_NODES: usize = 49_152;
const MIN_PROACTIVE_IMPORT_SHAPE_MATERIALIZATIONS: usize = 16_384;
const MAX_WIDE_BODY_IMPORT_SHAPE_NODES: usize = 98_304;
const MAX_LARGE_DENSE_IMPORT_SHAPE_NODES: usize = 262_144;
const MAX_IMPORT_SHAPE_NODES: usize = 65_536;
const MAX_IMPORT_SHAPE_DEPTH: usize = 256;
// Keep this bit set for an index the mask cannot represent. Such expressions
// can still be shared when their entire binder scope is the same.
const UNREPRESENTED_BINDER: u128 = 1 << 127;

struct Declaration {
    parameters: Vec<u32>,
    ty: Arc<Expr>,
    body: Option<Arc<Expr>>,
}

impl Declaration {
    fn new(parameters: Vec<u32>, ty: Expr, body: Option<Expr>) -> KResult<Self> {
        Self::with_shape_limit(parameters, ty, body, MAX_EXPANDED_NODES)
    }

    fn with_shape_limit(
        parameters: Vec<u32>,
        ty: Expr,
        body: Option<Expr>,
        mut remaining: usize,
    ) -> KResult<Self> {
        let mut shape = ShapeCharge::default();
        shape.term(&ty, MAX_DEPTH, &mut remaining)?;
        if let Some(body) = &body {
            shape.term(body, MAX_DEPTH, &mut remaining)?;
        }
        Ok(Self {
            parameters,
            ty: Arc::new(ty),
            body: body.map(Arc::new),
        })
    }

    fn with_inductive_body(
        parameters: Vec<u32>,
        ty: Expr,
        body: Expr,
        mut type_nodes: usize,
        mut body_nodes: usize,
    ) -> KResult<Self> {
        let mut shape = ShapeCharge::default();
        shape.term(&ty, MAX_DEPTH, &mut type_nodes)?;
        shape.term(&body, MAX_DEPTH, &mut body_nodes)?;
        Ok(Self {
            parameters,
            ty: Arc::new(ty),
            body: Some(Arc::new(body)),
        })
    }

    fn reference(&self, name: u32, levels: Vec<Level>) -> KResult<Expr> {
        if levels.len() != self.parameters.len() {
            return Err(format!("wrong universe argument count for name ID {name}"));
        }
        if self
            .parameters
            .iter()
            .zip(&levels)
            .all(|(&id, level)| Level::variable(universe(id)) == *level)
        {
            return Ok(Expr::Global(
                global_name(name),
                levels,
                self.ty.clone(),
                self.body.clone(),
            ));
        }
        let substitution = Arc::new(
            self.parameters
                .iter()
                .map(|&id| universe(id))
                .zip(levels.iter().cloned())
                .collect(),
        );
        let ty = Expr::defer_lean_instance(&self.ty, &substitution)?;
        Ok(Expr::Global(
            global_name(name),
            levels,
            ty,
            self.body
                .as_ref()
                .map(|body| Expr::defer_lean_instance(body, &substitution))
                .transpose()?,
        ))
    }
}

// Every raw constant ID has one declaration and one list of universe
// arguments. Reuse its specialization while a checked term still owns it.
#[derive(Default)]
struct CheckedInstances {
    entries: HashMap<u32, InstancePayload>,
    order: VecDeque<u32>,
}

struct InstancePayload {
    ty: Weak<Expr>,
    body: Option<Weak<Expr>>,
}

impl InstancePayload {
    fn upgrade(&self) -> Option<(Arc<Expr>, Option<Arc<Expr>>)> {
        let ty = self.ty.upgrade()?;
        let body = match &self.body {
            Some(body) => Some(body.upgrade()?),
            None => None,
        };
        Some((ty, body))
    }
}

impl CheckedInstances {
    fn reference(
        &mut self,
        expression: u32,
        name: u32,
        levels: Vec<Level>,
        declaration: &Declaration,
    ) -> KResult<Expr> {
        const MAX_ENTRIES: usize = 65_536;
        if let Some((ty, body)) = self
            .entries
            .get(&expression)
            .and_then(InstancePayload::upgrade)
        {
            return Ok(Expr::Global(global_name(name), levels, ty, body));
        }
        let instance = declaration.reference(name, levels)?;
        if let Expr::Global(_, _, ty, body) = &instance {
            let payload = InstancePayload {
                ty: Arc::downgrade(ty),
                body: body.as_ref().map(Arc::downgrade),
            };
            if self.entries.insert(expression, payload).is_none() {
                self.order.push_back(expression);
                if self.order.len() > MAX_ENTRIES {
                    let oldest = self.order.pop_front().expect("full checked instance cache");
                    self.entries.remove(&oldest);
                }
            }
        }
        Ok(instance)
    }
}

#[derive(PartialEq, Eq, PartialOrd, Ord)]
enum ExpansionKey {
    Imports(u32, Vec<u64>),
    Scope(u32, u64),
    Shape(u32, Vec<u64>),
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
struct ShapeEdge {
    shape: u32,
    slots: u128,
}

#[derive(PartialEq, Eq, Hash)]
enum ImportShape {
    Variable,
    Atom(u32),
    Apply(ShapeEdge, ShapeEdge),
    Lambda(ShapeEdge, ShapeEdge),
    Pi(ShapeEdge, ShapeEdge),
    Let(ShapeEdge, ShapeEdge, ShapeEdge),
}

#[derive(Default)]
struct ImportShapes {
    raw_limit: Option<usize>,
    wide_slots: bool,
    raw: HashMap<u32, Option<u32>>,
    shapes: HashMap<ImportShape, u32>,
}

#[derive(Clone, Copy)]
enum BodyOccurrenceCensus {
    Pending(u32),
    Counted(Option<LeanRawExpressionSize>),
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum InitialDenseProjectionCheck {
    Limited,
    WithoutProbes,
    WiderConversionMemo,
}

#[derive(Clone, Copy)]
enum SharedOrdinaryRecovery {
    MoreSteps(usize),
    LimitedProjections,
}

fn dense_body_budgets(size: LeanRawExpressionSize) -> Option<(usize, usize)> {
    let [occurrences, 0, 0, 0, 0] = size.logical_occurrences_le else {
        return None;
    };
    let nodes = size.distinct_nodes;
    if (MIN_DENSE_BODY_RAW_NODES..=MAX_THEOREM_BODY_MATERIALIZATIONS).contains(&nodes)
        && occurrences < MAX_MEDIUM_DENSE_BODY_OCCURRENCES
    {
        Some((
            MAX_THEOREM_BODY_MATERIALIZATIONS,
            MAX_WIDE_BODY_IMPORT_SHAPE_NODES,
        ))
    } else if nodes > MAX_THEOREM_BODY_MATERIALIZATIONS
        && nodes <= MAX_LARGE_DENSE_BODY_MATERIALIZATIONS
        && occurrences < MAX_LARGE_DENSE_BODY_OCCURRENCES
    {
        Some((
            MAX_LARGE_DENSE_BODY_MATERIALIZATIONS,
            MAX_LARGE_DENSE_IMPORT_SHAPE_NODES,
        ))
    } else {
        None
    }
}

fn proactive_body_import_shapes(size: LeanRawExpressionSize) -> Option<(usize, bool)> {
    if !(MIN_DENSE_BODY_RAW_NODES..=MAX_LARGE_DENSE_BODY_MATERIALIZATIONS)
        .contains(&size.distinct_nodes)
        || !matches!(size.logical_occurrences_le, [count, 0, 0, 0, 0]
            if (MIN_PROACTIVE_IMPORT_SHAPE_OCCURRENCES as u64
                ..=MAX_UNSHARED_THEOREM_NODES as u64).contains(&count))
    {
        return None;
    }
    if size.distinct_nodes <= MAX_THEOREM_BODY_MATERIALIZATIONS {
        Some((MAX_WIDE_BODY_IMPORT_SHAPE_NODES, true))
    } else {
        // Index the raw IDs while keeping the original materialization and
        // checking budgets. Many IDs can normalize to the same import shape.
        Some((size.distinct_nodes, false))
    }
}

fn within_wide_theorem_occurrence_limit(size: &LeanRawExpressionSize) -> bool {
    size.logical_occurrences_le
        .iter()
        .rev()
        .cmp(MAX_WIDE_THEOREM_OCCURRENCES.iter().rev())
        .is_le()
}

fn theorem_body_checking_budget(
    depth: usize,
    materializations: usize,
    initial_limit: usize,
    shared: bool,
    ordinary_occurrences: Option<usize>,
) -> Option<LeanTheoremBudget> {
    if shared {
        return Some(if initial_limit == MAX_LARGE_DENSE_BODY_MATERIALIZATIONS {
            LeanTheoremBudget::LargeDense
        } else {
            LeanTheoremBudget::Dense
        });
    }
    // A deep proof can still require a large kernel traversal after an
    // otherwise ordinary import if it expands a substantial physical graph.
    if depth > STANDARD_THEOREM_BODY_DEPTH
        || (depth >= LARGE_ORDINARY_THEOREM_BODY_DEPTH
            && materializations >= MAX_THEOREM_BODY_MATERIALIZATIONS / 2)
    {
        return Some(LeanTheoremBudget::Deep);
    }
    // Deeply shared ordinary proofs can spend much of their checking budget
    // reducing terms even when their physical expansion fits the usual tier.
    if ordinary_occurrences.is_some_and(|count| {
        (DEEP_SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES..=MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES)
            .contains(&count)
    }) {
        if depth >= DEEP_SHARED_ORDINARY_THEOREM_BODY_DEPTH
            && materializations >= DEEP_SHARED_ORDINARY_THEOREM_BODY_MATERIALIZATIONS
        {
            return Some(LeanTheoremBudget::DeepSharedOrdinary);
        }
        // A long dependent telescope can create substantial normalization
        // work even when the shared proof requires fewer materializations.
        if depth >= DEEP_COMPACT_ORDINARY_THEOREM_BODY_DEPTH
            && materializations >= DEEP_COMPACT_ORDINARY_THEOREM_BODY_MATERIALIZATIONS
        {
            return Some(LeanTheoremBudget::DeepCompactOrdinary);
        }
    }
    // Choose the budget before checking when both the imported graph and
    // its unfolded occurrences indicate substantial shared work.
    if materializations >= SHARED_ORDINARY_THEOREM_BODY_MATERIALIZATIONS
        && ordinary_occurrences
            .is_some_and(|count| count >= SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES)
    {
        return Some(if depth >= SHARED_ORDINARY_THEOREM_BODY_DEPTH {
            LeanTheoremBudget::SharedOrdinary
        } else {
            // The imported proof can be shallow while conversion reuses large
            // propositions under fresh local bindings.
            LeanTheoremBudget::ShallowSharedOrdinary
        });
    }
    None
}

struct ExpandedTerm {
    term: Arc<Expr>,
    required_depth: usize,
    unshared_nodes: usize,
}

enum ExpansionNode {
    Owned(Expr),
    Shared(Arc<Expr>),
}

impl ExpansionNode {
    fn into_term(self) -> Expr {
        match self {
            Self::Owned(term) => term,
            Self::Shared(term) => Arc::unwrap_or_clone(term),
        }
    }

    fn into_shared(self) -> Arc<Expr> {
        match self {
            Self::Owned(term) => Arc::new(term),
            Self::Shared(term) => term,
        }
    }
}

struct ExpandedLevel {
    level: Level,
    required_depth: usize,
    visits: usize,
}

// The compact streaming mask has a sticky overflow bit. Recover the exact
// imports of affected nodes in a bounded memo belonging to one expansion.
struct WideFreeBinderMemo {
    masks: HashMap<u32, Option<[u64; 4]>>,
    limit: usize,
}

struct Expansion {
    depth_limit: usize,
    term_nodes: usize,
    term_visits: usize,
    term_visit_limit: usize,
    charge_cached_visits: bool,
    prechecked_occurrences: bool,
    body_census: Option<BodyOccurrenceCensus>,
    unshared_nodes: usize,
    universe_nodes: usize,
    universe_memo_uses_remaining: Option<usize>,
    universe_normalizations: usize,
    universe_memo: Option<BTreeMap<u32, ExpandedLevel>>,
    universe_parameter_ids: Option<HashSet<u32>>,
    least_remaining_depth: usize,
    instances: BTreeMap<(u32, Vec<Level>), Expr>,
    memo: Option<BTreeMap<ExpansionKey, ExpandedTerm>>,
    binder_scope: Option<u64>,
    wide_binders: Option<WideFreeBinderMemo>,
    import_shapes: Option<ImportShapes>,
    import_shape_remaining_trigger: Option<usize>,
    shared_variables: Option<HashMap<u64, Arc<Expr>>>,
    share_binders: bool,
    share_atoms: bool,
    // Only source definition, opaque or theorem expansions may assume a
    // published global is immutable. Inductive rules use temporary headers.
    reuse_checked_instances: bool,
}

struct ExpandedDefinition {
    name: u32,
    parameters: Vec<u32>,
    declaration_kind: DeclarationKind,
    delta_priority: Option<LeanDeltaPriority>,
    ty: Expr,
    value: Expr,
    body_occurrences: Option<usize>,
    proof_budget: Option<LeanTheoremBudget>,
    wide_theorem: bool,
    compact_dense_retry: bool,
    extended_compact_retry: bool,
    dense_projection_start: InitialDenseProjectionCheck,
    shared_ordinary_recovery: Option<SharedOrdinaryRecovery>,
}

struct DefinitionCheck {
    kernel: ReplayKernel,
    checked: KResult<()>,
    checking_attempts: [Option<LeanTheoremCheckAttempt>; MAX_THEOREM_CHECK_ATTEMPTS],
    checking_elapsed: Option<Duration>,
    theorem_type_checked: bool,
}

#[derive(Clone)]
struct KernelEnvironment {
    structure_constructors: Arc<BTreeMap<String, Arc<Projection>>>,
    lean_numeral_types: Arc<Vec<LeanNumeralType>>,
    projected_natural_operations: Arc<Vec<ProjectedNaturalOperation>>,
    specialized_universes: Arc<Mutex<LeanUniverseCache>>,
    fieldless_type_heads: Arc<BTreeMap<String, usize>>,
    checked_theorems: Arc<HashSet<String>>,
    delta_priorities: Arc<HashMap<u32, LeanDeltaPriority>>,
}

impl KernelEnvironment {
    fn start(
        self,
        checking_steps: Arc<AtomicUsize>,
        cache_stats: Option<Arc<Mutex<LeanReplayCacheStats>>>,
        checking_limit: Option<NonZeroUsize>,
        multiplier: Option<NonZeroUsize>,
    ) -> ReplayKernel {
        let mut kernel = Kernel::for_lean(self.structure_constructors);
        if let Some(multiplier) = multiplier {
            kernel.multiply_lean_checking_budget(multiplier);
        }
        kernel.set_lean_numeral_types(&self.lean_numeral_types);
        kernel.set_projected_natural_operations(&self.projected_natural_operations);
        kernel.set_lean_universe_cache(self.specialized_universes);
        kernel.set_lean_fieldless_type_heads(self.fieldless_type_heads);
        kernel.set_checked_lean_theorems(self.checked_theorems);
        kernel.set_lean_delta_priorities(self.delta_priorities);
        if let Some(limit) = checking_limit {
            let spent = checking_steps.load(Ordering::Relaxed);
            kernel.set_checking_budget(limit.get().saturating_sub(spent));
        }
        if cache_stats.is_some() {
            kernel.enable_cache_stats();
        }
        ReplayKernel {
            kernel,
            checking_steps,
            cache_stats,
        }
    }
}

struct ReplayKernel {
    kernel: Kernel,
    checking_steps: Arc<AtomicUsize>,
    cache_stats: Option<Arc<Mutex<LeanReplayCacheStats>>>,
}

impl Deref for ReplayKernel {
    type Target = Kernel;

    fn deref(&self) -> &Kernel {
        &self.kernel
    }
}

impl DerefMut for ReplayKernel {
    fn deref_mut(&mut self) -> &mut Kernel {
        &mut self.kernel
    }
}

impl Drop for ReplayKernel {
    fn drop(&mut self) {
        let spent = self.checking_steps.load(Ordering::Relaxed);
        self.checking_steps.store(
            spent.saturating_add(self.kernel.replay_checking_steps_used()),
            Ordering::Relaxed,
        );
        if let Some(stats) = &self.cache_stats
            && let Some(cache_stats) = self.kernel.cache_stats()
        {
            stats
                .lock()
                .expect("replay cache collector")
                .add(cache_stats);
        }
    }
}

// Keep the fields used to expand the kernel term in expression ID order.
// Constants and literals index separate vectors for their variable-sized data.
// Keep the less common three-word expressions out of the main table as well.
enum ReplayExpression {
    Bound(u32),
    Sort(u32),
    Constant { name: u32, levels: u32 },
    Apply { function: u32, argument: u32 },
    Lambda { ty: u32, body: u32 },
    Pi { ty: u32, body: u32 },
    Let(u32),
    Project(u32),
    Natural(u32),
    String(u32),
    Metadata(u32),
}

// Encode the common low binder masks directly. The top bit tags an
// index into the wide masks, which preserve all the original binder bits.
#[derive(Default)]
struct BinderMasks {
    packed: Vec<u64>,
    wide: Vec<u128>,
}

impl BinderMasks {
    const WIDE: u64 = 1 << 63;

    fn push(&mut self, mask: u128) {
        let word = if mask < u128::from(Self::WIDE) {
            mask as u64
        } else {
            // There is at most one wide entry per u32 expression ID.
            let slot = self.wide.len() as u64;
            self.wide.push(mask);
            Self::WIDE | slot
        };
        self.packed.push(word);
    }

    fn get(&self, id: u32) -> u128 {
        let word = self.packed[id as usize];
        if word & Self::WIDE == 0 {
            u128::from(word)
        } else {
            self.wide[(word & !Self::WIDE) as usize]
        }
    }
}

struct Replay<'a> {
    allowed_axioms: &'a [LeanAxiom],
    options: LeanReplayOptions,
    gaps: Option<gaps::GapReplay>,
    checking_steps: Arc<AtomicUsize>,
    cache_stats: Option<Arc<Mutex<LeanReplayCacheStats>>>,
    theorem_stats: Option<LeanTheoremReplayStats>,
    definition_expansion_limit: Option<LeanDefinitionExpansionLimit>,
    names: Vec<Option<Name>>,
    name_ids: BTreeMap<Name, u32>,
    levels: Vec<Option<ExportLevel>>,
    expressions: Vec<ReplayExpression>,
    let_expressions: Vec<[u32; 3]>,
    project_expressions: Vec<[u32; 3]>,
    constant_levels: Vec<Vec<u32>>,
    literals: Vec<String>,
    free_binders: BinderMasks,
    declarations: HashMap<u32, Declaration>,
    checked_theorems: Arc<HashSet<String>>,
    delta_priorities: Arc<HashMap<u32, LeanDeltaPriority>>,
    specialized_universes: Arc<Mutex<LeanUniverseCache>>,
    checked_instances: CheckedInstances,
    inductive_constructors: BTreeMap<u32, Vec<u32>>,
    projections: BTreeMap<u32, Arc<Projection>>,
    structure_constructors: Arc<BTreeMap<String, Arc<Projection>>>,
    fieldless_type_heads: Arc<BTreeMap<String, usize>>,
    quotient_names: BTreeMap<quotient::Role, u32>,
    natural_numbers: Option<Arc<NaturalNumbers>>,
    lean_numeral_types: Arc<Vec<LeanNumeralType>>,
    projected_natural_operations: Arc<Vec<ProjectedNaturalOperation>>,
    string_type: Option<Arc<Expr>>,
    verified_natural_functions: BTreeMap<NaturalFunction, u32>,
    checked: Vec<CheckedDeclaration>,
    next_binder: u64,
}

fn global_name(id: u32) -> String {
    format!("lean:{id}")
}
fn universe(id: u32) -> String {
    format!("u:{id}")
}

#[derive(Default)]
struct ShapeCharge {
    // The immutable type and body roots keep every keyed allocation live through this walk.
    checked: HashMap<*const Expr, (usize, usize)>,
}

impl ShapeCharge {
    fn shared(&mut self, term: &Arc<Expr>, depth: usize, remaining: &mut usize) -> KResult<usize> {
        if Arc::strong_count(term) == 1
            || !matches!(
                term.as_ref(),
                Expr::Apply(..)
                    | Expr::Pi(..)
                    | Expr::Lambda(..)
                    | Expr::Fix(..)
                    | Expr::Let(..)
                    | Expr::LeanProject(..)
                    | Expr::Eliminate(..)
            )
        {
            return self.term(term, depth, remaining);
        }
        let key = Arc::as_ptr(term);
        if let Some(&(occurrences, height)) = self.checked.get(&key)
            && occurrences <= *remaining
            && height <= depth
        {
            *remaining -= occurrences;
            return Ok(height);
        }

        // Revisit a subtree that cannot fit to preserve left-to-right error order.
        let before = *remaining;
        let height = self.term(term, depth, remaining)?;
        self.checked.insert(key, (before - *remaining, height));
        Ok(height)
    }

    fn term(&mut self, term: &Expr, depth: usize, remaining: &mut usize) -> KResult<usize> {
        let depth = descend(depth)?;
        spend(remaining, 1)?;
        let child_height = match term {
            // Closed global payloads are validated and shared at their own declaration.
            Expr::Var(_)
            | Expr::Sort(_)
            | Expr::LeanNat(..)
            | Expr::LeanString(..)
            | Expr::LeanNatOperation(_)
            | Expr::LeanUniverseInstance(_)
            | Expr::LeanQuotElim(..)
            | Expr::LeanNestedRec(..)
            | Expr::Global(..) => 0,
            Expr::LeanProject(receiver, _, _) => self.term(receiver, depth, remaining)?,
            Expr::Apply(left, right)
            | Expr::Pi(_, left, right)
            | Expr::Lambda(_, left, right)
            | Expr::Fix(_, left, right) => {
                let left = self.shared(left, depth, remaining)?;
                left.max(self.shared(right, depth, remaining)?)
            }
            Expr::Let(_, ty, value, body) => {
                let ty = self.term(ty, depth, remaining)?;
                let value = self.term(value, depth, remaining)?;
                ty.max(value).max(self.term(body, depth, remaining)?)
            }
            Expr::Eliminate(elimination) => {
                let mut height = 0;
                for term in elimination.terms() {
                    height = height.max(self.term(term, depth, remaining)?);
                }
                height
            }
            _ => return Err("unexpected expression in Lean replay".into()),
        };
        Ok(child_height + 1)
    }
}

fn descend(depth: usize) -> KResult<usize> {
    depth
        .checked_sub(1)
        .ok_or_else(|| EXPRESSION_DEPTH_LIMIT.into())
}

fn spend(remaining: &mut usize, nodes: usize) -> KResult<()> {
    *remaining = remaining
        .checked_sub(nodes)
        .ok_or("Lean replay expansion limit exceeded")?;
    Ok(())
}

fn spend_occurrences(remaining: &mut usize, nodes: usize) -> KResult<()> {
    spend(remaining, nodes).map_err(|_| EXPRESSION_OCCURRENCE_LIMIT.into())
}

fn array<'a>(fields: &'a [JsonEntry], key: &str) -> KResult<&'a [JsonValue]> {
    let JsonValue::Array(values) = field(fields, key)? else {
        return Err(format!("expected array in {key}"));
    };
    Ok(values)
}

fn ids(fields: &[JsonEntry], key: &str) -> KResult<Vec<u32>> {
    array(fields, key)?.iter().map(integer).collect()
}
