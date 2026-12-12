use super::{
    Expression, Level as ExportLevel, Name, ReadError, Reader, Record, field, integer, object,
    string,
};
use crate::lowering::proofs::kernel::{
    ClosedBooleanProgram, Expr, KResult, Kernel, KernelContext, LeanDeltaPriority, LeanNumeralType, LeanTheoremBudget,
    LeanUniverseCache, Level,
    MAX_CHECKED_LEAN_TERM_DEPTH, MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES, SMALL_LEAN_THEOREM_OCCURRENCES,
    NaturalFunction, NaturalNumbers, ProjectedNaturalOperation, Projection, Sort,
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
        Arc, Mutex, Weak, mpsc,
        atomic::{AtomicUsize, Ordering},
    },
    thread,
    time::{Duration, Instant},
};

pub use crate::lowering::proofs::kernel::{
    LeanCheckFailure,
    LeanCheckingFuelCall, LeanCheckingFuelFrame, LeanCheckingFuelTrace,
    LeanCacheActivity, LeanCheckingAdmissionRepeat, LeanCheckingAdmissionSample,
    LeanComposedKeyRejections, LeanConversionDepthSample, LeanConversionDepthStats,
    LeanConversionDepthTrace, LeanNormalizationCall, LeanNormalizationDepthCalls,
    LeanNormalizationDepthFrame, LeanNormalizationDepthTrace, LeanNormalizationStorage,
    LeanConversionHead, LeanConversionOperand, LeanConversionProbeStats,
    LeanHeadWorkSample, LeanHeadWorkStats, LeanHeadWorkSummary,
    LeanConversionProbes, LeanExactConversionStats, LeanJudgmentKeyStats, LeanRepeatedConversion, LeanRepeatedConversionPattern,
    LeanRepeatedNormalization, LeanReplayCacheStats, LeanSharedSyntaxStats, LeanSubstitutionAbsenceActivity,
    LeanNaturalComparisonStats, LeanUniverseSpecializationStats,
};

mod axioms;
mod inductive;
mod gaps;
pub use gaps::{
    LeanGapOutcome, LeanGapProgress, LeanGapTypePreparation, LeanGapWorkerCheckCost, scan_export_gaps, scan_export_gaps_with_diagnostics,
    scan_export_gaps_with_pipelined_input,
};
mod natural;
mod natural_divmod;
mod parallel;
pub use parallel::{
    LeanParallelGapOptions, check_export_parallel, check_export_parallel_with_staged_theorem_types,
    scan_export_gaps_parallel,
    scan_export_gaps_parallel_with_diagnostics,
};
mod quotient;
mod raw_occurrences;
mod strings;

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
    replay_export(input, allowed_axioms, options, None, None, |progress, _, _| {
        report(progress);
        Ok(())
    })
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
        input, allowed_axioms, options, Some(&mut |_| true), None,
        |progress, diagnostics, _| {
            report(progress, diagnostics.expect("cache profiling is enabled for every declaration"));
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
        LeanReplayProgress<'_>, Option<LeanReplayDiagnostics>, Option<LeanGapProgress<'_>>,
    ) -> Result<(), ReadError>,
) -> Result<Vec<CheckedDeclaration>, ReadError> {
    let reader = Reader::new(input)?;
    replay_records(reader, allowed_axioms, options, profile_line, gap_budget_multiplier, report)
}

fn replay_records(
    records: impl IntoIterator<Item = Result<Record, ReadError>>,
    allowed_axioms: &[LeanAxiom],
    options: LeanReplayOptions,
    mut profile_line: Option<&mut dyn FnMut(usize) -> bool>,
    gap_budget_multiplier: Option<NonZeroUsize>,
    mut report: impl FnMut(
        LeanReplayProgress<'_>, Option<LeanReplayDiagnostics>, Option<LeanGapProgress<'_>>,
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
                replay.cache_stats = profiled.then(|| Arc::clone(cache_collector.get_or_insert_with(Arc::default)));
                replay.checking_steps.store(0, Ordering::Relaxed);
                let worker = match &mut worker {
                    Some(worker) => worker,
                    None => worker.insert(DeclarationWorker::start(scope).map_err(|message| {
                        ReadError { line, message }
                    })?),
                };
                let (returned, result) = worker.check(replay, record, line)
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
                    replay.cache_stats.as_ref().map(|stats| LeanReplayDiagnostics {
                        elapsed,
                        cache: std::mem::take(&mut *stats.lock().expect("replay cache collector")),
                        theorem,
                        definition_expansion_limit,
                    }),
                    replay.gaps.as_mut().map(|gaps| {
                        let mut progress = gaps.progress(
                            line, &kind, &result,
                            replay.checking_steps.load(Ordering::Relaxed), elapsed,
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
            result.map_err(|message| ReadError {
                line,
                message,
            })?;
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
        Ok(Self { jobs, results, thread: Some(thread) })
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
const EXPRESSION_OCCURRENCE_LIMIT: &str = "Lean replay expansion limit exceeded (expression occurrences)";
const EXPRESSION_DEPTH_LIMIT: &str = "Lean replay expression depth limit exceeded";
const TERM_MATERIALIZATION_LIMIT: &str = "Lean replay expansion limit exceeded (term materializations)";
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
        if let Some((ty, body)) = self.entries.get(&expression).and_then(InstancePayload::upgrade) {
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

impl ImportShapes {
    fn shape(
        &mut self,
        replay: &Replay,
        id: u32,
        depth: usize,
        mut wide: Option<&mut WideFreeBinderMemo>,
    ) -> Option<u32> {
        if let Some(saved) = self.raw.get(&id) {
            return *saved;
        }
        if depth == 0 || self.raw.len() >= self.raw_limit.unwrap_or(MAX_IMPORT_SHAPE_NODES) {
            return None;
        }
        // Count even unfinished nodes against the bounded scratch table.
        self.raw.insert(id, None);
        let mask = replay.free_binders.get(id);
        let wide_mask = if mask & UNREPRESENTED_BINDER == 0 {
            None
        } else {
            Some(wide.as_deref_mut()?.exact(replay, id, WideFreeBinderMemo::MAX_DEPTH)?)
        };
        let mut edge = |child, under: bool| {
            let slots = if let Some(parent) = wide_mask {
                let imports = wide.as_deref_mut()?.exact(replay, child, WideFreeBinderMemo::MAX_DEPTH)?;
                Self::exact_slots(parent, imports, under)?
            } else {
                let imports = replay.free_binders.get(child);
                // The high marker denotes the locally bound variable, which
                // precedes the ordered imported slots in the child.
                let (mut incoming, mut slots) = if under {
                    (imports >> 1, (imports & 1) << 127)
                } else {
                    (imports, 0)
                };
                while incoming != 0 {
                    let bit = incoming.isolate_lowest_one();
                    slots |= 1 << (mask & (bit - 1)).count_ones();
                    incoming ^= bit;
                }
                slots
            };
            let shape = self.shape(replay, child, depth - 1, wide.as_deref_mut())?;
            Some(ShapeEdge { shape, slots })
        };
        let shape = match *replay.expressions.get(id as usize)? {
            ReplayExpression::Bound(_) => ImportShape::Variable,
            ReplayExpression::Sort(_)
            | ReplayExpression::Constant { .. }
            | ReplayExpression::Natural(_)
            | ReplayExpression::String(_) => ImportShape::Atom(id),
            ReplayExpression::Apply { function, argument } => {
                ImportShape::Apply(edge(function, false)?, edge(argument, false)?)
            }
            ReplayExpression::Lambda { ty, body } => {
                ImportShape::Lambda(edge(ty, false)?, edge(body, true)?)
            }
            ReplayExpression::Pi { ty, body } => {
                ImportShape::Pi(edge(ty, false)?, edge(body, true)?)
            }
            ReplayExpression::Let(slot) => {
                let [ty, value, body] = replay.let_expressions[slot as usize];
                ImportShape::Let(edge(ty, false)?, edge(value, false)?, edge(body, true)?)
            }
            ReplayExpression::Project(_) | ReplayExpression::Metadata(_) => return None,
        };
        let next = self.shapes.len() as u32;
        let interned = *self.shapes.entry(shape).or_insert(next);
        self.raw.insert(id, Some(interned));
        Some(interned)
    }

    // A large de Bruijn index can still occupy a small position in the
    // ordered free variables. Encode that position and keep slot 127 for
    // the variable bound by a Lambda, Pi, or Let body.
    fn exact_slots(parent: [u64; 4], mut imports: [u64; 4], under: bool) -> Option<u128> {
        let mut slots = 0;
        if under {
            slots = ((imports[0] & 1) as u128) << 127;
            imports = std::array::from_fn(|lane| {
                imports[lane] >> 1 | imports.get(lane + 1).copied().unwrap_or(0) << 63
            });
        }
        let mut preceding = 0;
        for (mask, mut used) in parent.into_iter().zip(imports) {
            if used & !mask != 0 {
                return None;
            }
            while used != 0 {
                let bit = used.isolate_lowest_one();
                let slot = preceding + (mask & (bit - 1)).count_ones();
                if slot >= 127 {
                    return None;
                }
                slots |= 1 << slot;
                used ^= bit;
            }
            preceding += mask.count_ones();
        }
        Some(slots)
    }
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
        Some((MAX_THEOREM_BODY_MATERIALIZATIONS, MAX_WIDE_BODY_IMPORT_SHAPE_NODES))
    } else if nodes > MAX_THEOREM_BODY_MATERIALIZATIONS
        && nodes <= MAX_LARGE_DENSE_BODY_MATERIALIZATIONS
        && occurrences < MAX_LARGE_DENSE_BODY_OCCURRENCES
    {
        Some((MAX_LARGE_DENSE_BODY_MATERIALIZATIONS, MAX_LARGE_DENSE_IMPORT_SHAPE_NODES))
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
        && ordinary_occurrences.is_some_and(|count| count >= SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES)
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

impl Default for WideFreeBinderMemo {
    fn default() -> Self {
        Self::with_limit(65_536)
    }
}

impl WideFreeBinderMemo {
    const MAX_DEPTH: usize = 512;

    fn with_limit(limit: usize) -> Self {
        Self { masks: HashMap::new(), limit }
    }

    fn bindings(&mut self, replay: &Replay, id: u32, binders: &[u64]) -> KResult<Option<Vec<u64>>> {
        let Some(bits) = self.exact(replay, id, Self::MAX_DEPTH) else {
            return Ok(None);
        };
        let mut bindings = Vec::new();
        for (lane, mut mask) in bits.into_iter().enumerate() {
            while mask != 0 {
                let index = lane * 64 + mask.trailing_zeros() as usize;
                let position = binders.len().checked_sub(index + 1)
                    .ok_or("out-of-scope de Bruijn variable")?;
                bindings.push(binders[position]);
                mask &= mask - 1;
            }
        }
        Ok(Some(bindings))
    }

    fn exact(&mut self, replay: &Replay, id: u32, depth: usize) -> Option<[u64; 4]> {
        let compact = replay.free_binders.get(id);
        if compact & UNREPRESENTED_BINDER == 0 {
            return Some([compact as u64, (compact >> 64) as u64, 0, 0]);
        }
        if let Some(found) = self.masks.get(&id) {
            return *found;
        }
        if depth == 0 || self.masks.len() >= self.limit {
            return None;
        }
        self.masks.insert(id, None);
        let mut bits = [0; 4];
        let mut merge = |child, under| {
            let mut child = self.exact(replay, child, depth - 1)?;
            if under {
                child = std::array::from_fn(|lane| {
                    child[lane] >> 1 | child.get(lane + 1).copied().unwrap_or(0) << 63
                });
            }
            for (target, source) in bits.iter_mut().zip(child) {
                *target |= source;
            }
            Some(())
        };
        match *replay.expressions.get(id as usize)? {
            ReplayExpression::Bound(index) => {
                *bits.get_mut(index as usize / 64)? = 1 << (index % 64);
            }
            ReplayExpression::Apply { function, argument } => {
                merge(function, false)?;
                merge(argument, false)?;
            }
            ReplayExpression::Lambda { ty, body } | ReplayExpression::Pi { ty, body } => {
                merge(ty, false)?;
                merge(body, true)?;
            }
            ReplayExpression::Let(slot) => {
                let [ty, value, body] = replay.let_expressions[slot as usize];
                merge(ty, false)?;
                merge(value, false)?;
                merge(body, true)?;
            }
            ReplayExpression::Project(slot) => {
                merge(replay.project_expressions[slot as usize][2], false)?;
            }
            ReplayExpression::Metadata(term) => merge(term, false)?,
            ReplayExpression::Sort(_)
            | ReplayExpression::Constant { .. }
            | ReplayExpression::Natural(_)
            | ReplayExpression::String(_) => {}
        }
        self.masks.insert(id, Some(bits));
        Some(bits)
    }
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

impl Expansion {
    fn universe_memo_reuses(&self) -> usize {
        self.universe_memo_uses_remaining
            .map_or(0, |remaining| MAX_THEOREM_BODY_UNIVERSE_REUSES - remaining)
    }

    fn descend(&mut self, depth: usize) -> KResult<usize> {
        let depth = descend(depth)?;
        self.least_remaining_depth = self.least_remaining_depth.min(depth);
        Ok(depth)
    }

    fn term() -> Self {
        Self {
            depth_limit: MAX_DEPTH,
            term_nodes: MAX_EXPANDED_NODES,
            term_visits: 0,
            term_visit_limit: usize::MAX,
            charge_cached_visits: true,
            prechecked_occurrences: false,
            body_census: None,
            unshared_nodes: MAX_EXPANDED_NODES,
            universe_nodes: MAX_EXPANDED_NODES,
            universe_memo_uses_remaining: None,
            universe_normalizations: 0,
            universe_memo: None,
            universe_parameter_ids: None,
            least_remaining_depth: usize::MAX,
            instances: BTreeMap::new(),
            memo: None,
            binder_scope: None,
            wide_binders: None,
            import_shapes: None,
            import_shape_remaining_trigger: None,
            shared_variables: None,
            share_binders: false,
            share_atoms: false,
            reuse_checked_instances: false,
        }
    }

    fn theorem_body_with_import_shapes(occurrence_limit: usize) -> Self {
        Self {
            import_shapes: Some(ImportShapes::default()),
            ..Self::theorem_body(occurrence_limit)
        }
    }

    fn theorem_body(occurrence_limit: usize) -> Self {
        Self {
            depth_limit: MAX_THEOREM_BODY_DEPTH,
            universe_nodes: MAX_THEOREM_BODY_UNIVERSE_NODES,
            universe_memo_uses_remaining: Some(MAX_THEOREM_BODY_UNIVERSE_REUSES),
            universe_memo: Some(BTreeMap::new()),
            shared_variables: Some(HashMap::new()),
            share_binders: true,
            import_shape_remaining_trigger: occurrence_limit
                .checked_sub(MIN_PROACTIVE_IMPORT_SHAPE_OCCURRENCES),
            charge_cached_visits: false,
            ..Self::shared_term(MAX_THEOREM_BODY_MATERIALIZATIONS, occurrence_limit)
        }
    }

    fn inductive_term(occurrence_limit: usize) -> Self {
        // Sharing is local to this term. Recursive rules can see a temporary
        // header, so they cannot reuse instances from other expansions.
        Self {
            unshared_nodes: occurrence_limit,
            memo: Some(BTreeMap::new()),
            ..Self::term()
        }
    }

    fn theorem_type() -> Self {
        Self::shared_term(MAX_EXPANDED_NODES, MAX_UNSHARED_THEOREM_TYPE_NODES)
    }

    fn theorem_type_retry(term_nodes: usize, universe_nodes: usize) -> Self {
        Self {
            universe_nodes,
            import_shapes: Some(ImportShapes {
                raw_limit: Some(MAX_EXPANDED_NODES),
                ..ImportShapes::default()
            }),
            shared_variables: Some(HashMap::new()),
            share_binders: true,
            ..Self::shared_term(term_nodes, MAX_WIDE_THEOREM_TYPE_OCCURRENCES)
        }
    }

    fn theorem_type_visit_retry(universe_nodes: usize, previous_visits: usize) -> Self {
        let visit_limit = MAX_EXPANDED_NODES + 3 * MAX_EXPANDED_NODES + 1;
        Self {
            term_visit_limit: visit_limit - previous_visits,
            charge_cached_visits: false,
            unshared_nodes: MAX_COMPACT_THEOREM_TYPE_OCCURRENCES,
            share_atoms: true,
            wide_binders: Some(WideFreeBinderMemo::default()),
            universe_memo: Some(BTreeMap::new()),
            import_shapes: Some(ImportShapes {
                raw_limit: Some(MAX_WIDE_THEOREM_TYPE_RAW_NODES),
                ..ImportShapes::default()
            }),
            ..Self::theorem_type_retry(MAX_EXPANDED_NODES, universe_nodes)
        }
    }

    fn definition_type() -> Self {
        Self::shared_term(MAX_DEFINITION_NODES, MAX_UNSHARED_DEFINITION_TYPE_NODES)
    }

    fn definition_body() -> Self {
        Self::shared_term(MAX_DEFINITION_NODES, MAX_UNSHARED_DEFINITION_BODY_NODES)
    }

    fn retry_large_definition(&self, occurrence_limit: usize, raw_nodes: usize) -> Self {
        Self {
            term_visits: self.term_visits,
            term_visit_limit: 4 * MAX_DEFINITION_NODES + 3 * MAX_THEOREM_BODY_MATERIALIZATIONS + 1,
            universe_nodes: MAX_THEOREM_BODY_UNIVERSE_NODES - (MAX_EXPANDED_NODES - self.universe_nodes),
            import_shapes: Some(ImportShapes {
                raw_limit: Some(raw_nodes),
                wide_slots: true,
                ..ImportShapes::default()
            }),
            wide_binders: Some(WideFreeBinderMemo::default()),
            share_atoms: true,
            ..Self::theorem_body(occurrence_limit)
        }
    }

    fn retry_definition_with_shared_visits(&self, occurrence_limit: usize) -> Self {
        // The first term was dropped. Retain the bounds on combined visits
        // and universe expansion, and on the retry's retained materializations.
        Self {
            term_visits: self.term_visits,
            term_visit_limit: 4 * MAX_DEFINITION_NODES + 1,
            charge_cached_visits: false,
            universe_nodes: self.universe_nodes,
            shared_variables: Some(HashMap::new()),
            share_binders: true,
            share_atoms: true,
            ..Self::shared_term(MAX_DEFINITION_NODES, occurrence_limit)
        }
    }

    fn shared_term(term_nodes: usize, occurrence_limit: usize) -> Self {
        Self {
            term_nodes,
            unshared_nodes: occurrence_limit,
            memo: Some(BTreeMap::new()),
            reuse_checked_instances: true,
            ..Self::term()
        }
    }

    fn visit_term(&mut self) -> KResult<()> {
        if self.term_visits == self.term_visit_limit {
            return Err(TERM_VISIT_LIMIT.into());
        }
        self.term_visits += 1;
        if self.charge_cached_visits {
            spend(&mut self.term_nodes, 1)
                .map_err(|_| TERM_VISIT_LIMIT)?;
        }
        Ok(())
    }

    fn materialize_term(&mut self) -> KResult<()> {
        if !self.charge_cached_visits {
            // A successful lookup schedules no children. On a miss, a node
            // can schedule at most three, so this also bounds all visits.
            spend(&mut self.term_nodes, 1)
                .map_err(|_| TERM_MATERIALIZATION_LIMIT)?;
        }
        Ok(())
    }

    fn spend_occurrence(&mut self) -> KResult<()> {
        if !self.prechecked_occurrences {
            spend_occurrences(&mut self.unshared_nodes, 1)?;
        }
        Ok(())
    }

    fn reuse(&mut self, key: Option<&ExpansionKey>, depth: usize) -> KResult<Option<Arc<Expr>>> {
        let Some(saved) = key
            .and_then(|key| self.memo.as_ref()?.get(key))
            .filter(|saved| depth >= saved.required_depth)
        else {
            return Ok(None);
        };
        // The caller spent the root occurrence. Charge the logical tree even
        // when the same checked scope makes its physical expansion reusable.
        if !self.prechecked_occurrences {
            spend_occurrences(&mut self.unshared_nodes, saved.unshared_nodes - 1)?;
        }
        self.least_remaining_depth = self.least_remaining_depth.min(depth - saved.required_depth);
        Ok(Some(saved.term.clone()))
    }

    fn remember(
        &mut self,
        key: Option<ExpansionKey>,
        depth: usize,
        prior_depth: usize,
        unshared_before: usize,
        term: Expr,
    ) -> ExpansionNode {
        let required_depth = depth - self.least_remaining_depth;
        self.least_remaining_depth = prior_depth.min(self.least_remaining_depth);
        if let Some((key, memo)) = key.zip(self.memo.as_mut()) {
            let term = Arc::new(term);
            memo.insert(
                key,
                ExpandedTerm {
                    term: term.clone(),
                    required_depth,
                    unshared_nodes: unshared_before - self.unshared_nodes,
                },
            );
            ExpansionNode::Shared(term)
        } else {
            ExpansionNode::Owned(term)
        }
    }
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

impl ExpandedDefinition {
    fn check(
        &self,
        use_default_budget: bool,
        record_attempts: bool,
        theorem_type_prechecked: bool,
        new_kernel: impl Fn() -> ReplayKernel,
        closed_boolean_program: impl Fn(&Expr) -> Option<ClosedBooleanProgram>,
    ) -> DefinitionCheck {
        let Self {
            ref ty, ref value, ref declaration_kind, body_occurrences, proof_budget,
            wide_theorem, compact_dense_retry, extended_compact_retry, dense_projection_start,
            shared_ordinary_recovery, ..
        } = *self;
        let theorem = *declaration_kind == DeclarationKind::Theorem;
        let transparent = *declaration_kind == DeclarationKind::Definition;
        let theorem_occurrences = body_occurrences.filter(|_| theorem);
        let definition_occurrences = body_occurrences.filter(|_| transparent);
        let checking_start = record_attempts.then(Instant::now);
        let configure_initial = |kernel: &mut Kernel| {
            kernel.configure_lean_declaration(
                theorem_occurrences,
                use_default_budget,
            );
            if matches!(proof_budget, Some(LeanTheoremBudget::LargeDense)) {
                kernel.enable_dense_capture_batches();
                if use_default_budget {
                    kernel.enable_scoped_normalization_admission();
                }
            }
            if let Some(proof_budget) = proof_budget {
                kernel.extend_shared_lean_theorem_budget(use_default_budget, proof_budget);
            }
            if matches!(proof_budget, Some(LeanTheoremBudget::Dense))
                && !wide_theorem
                && use_default_budget
            {
                kernel.enable_lookup_only_normalization_shapes();
                kernel.enable_lean_application_memo_growth();
                // Spend the larger allowance on the first check of these shared
                // terms. Recovery checks keep their own bounded budgets.
                if compact_dense_retry {
                    kernel.extend_lean_compact_dense_checking_budget();
                }
            }
            if wide_theorem {
                kernel.configure_lean_wide_theorem(use_default_budget);
            }
            if extended_compact_retry && use_default_budget {
                kernel.configure_lean_extended_compact_body();
            }
            if let Some(occurrences) = definition_occurrences {
                kernel.configure_lean_definition(occurrences, use_default_budget);
            }
        };
        let mut kernel = new_kernel();
        configure_initial(&mut kernel);
        if use_default_budget
            && matches!(proof_budget, Some(LeanTheoremBudget::SharedOrdinary))
            && matches!(shared_ordinary_recovery, Some(SharedOrdinaryRecovery::MoreSteps(_)))
        {
            // Shared ordinary proofs with a larger ordinary retry can spend
            // more of that allowance before restarting the same traversal.
            kernel.extend_lean_checking_budget(96_000_000);
        }
        let mut checking_attempts = [None; MAX_THEOREM_CHECK_ATTEMPTS];
        let attempt_count = Cell::new(0);
        let conversion_memo_full = Cell::new(false);
        let mut established_theorem_type = theorem_type_prechecked;
        let mut check = |kernel: &mut Kernel, mode| {
            let attempt_index = attempt_count.get();
            attempt_count.set(attempt_index + 1);
            let started = checking_start.map(|_| Instant::now());
            let mut type_checking_steps = None;
            let result = (|| {
                kernel.configure_lean_theorem_normalization(theorem_occurrences, ty);
                let mut context = KernelContext::new();
                // The declaration and its expanded type are the same in
                // each attempt. The substitution recovery repeats the
                // initial traversal, including checking the type.
                if !established_theorem_type
                    || matches!(
                        mode,
                        LeanTheoremCheckMode::WithoutChangedSubstitutionCache
                            | LeanTheoremCheckMode::WiderCanonicalConversionMemo
                    )
                {
                    let before = kernel.replay_checking_steps_used();
                    let sort = kernel.sort(ty, &mut context);
                    type_checking_steps = Some(kernel.replay_checking_steps_used() - before);
                    let sort = sort?;
                    if theorem && sort != Sort::Lean(Level::number(0)) {
                        return Err("Lean theorem must prove a proposition".into());
                    }
                    established_theorem_type = theorem;
                }
                kernel.check(value, ty, &mut context)
            })();
            let [full_conversions, full_checks] = kernel.full_lean_canonical_memos();
            if result.is_err() && full_conversions {
                conversion_memo_full.set(true);
            }
            kernel.finish_lean_checking_attempt(attempt_index + 1, &result);
            if let Some(started) = started {
                checking_attempts[attempt_index] = Some(LeanTheoremCheckAttempt {
                    mode,
                    checking_step_limit: kernel.replay_checking_step_limit(),
                    checking_steps: kernel.replay_checking_steps_used(),
                    type_checking_steps,
                    conversion_memo_full: full_conversions,
                    checking_memo_full: full_checks,
                    elapsed: started.elapsed(),
                    failure: result.as_ref().err().map(|error| LeanCheckFailure::classify(error)),
                });
            }
            result
        };
        let dense_projection_retry = matches!(proof_budget, Some(LeanTheoremBudget::Dense))
            && !compact_dense_retry
            && !wide_theorem
            && use_default_budget
            && theorem_occurrences.is_some_and(|count| {
                count >= MAX_LARGE_DENSE_BODY_OCCURRENCES as usize
            });
        let start_without_projection_probes = dense_projection_retry
            && dense_projection_start == InitialDenseProjectionCheck::WithoutProbes;
        let start_with_wider_conversion_memo = dense_projection_retry
            && dense_projection_start == InitialDenseProjectionCheck::WiderConversionMemo;
        let shared_ordinary_projection_search =
            matches!(shared_ordinary_recovery, Some(SharedOrdinaryRecovery::LimitedProjections));
        let limited_projection_steps = if start_without_projection_probes || start_with_wider_conversion_memo {
            Some(128_000_000)
        } else if dense_projection_retry {
            Some(32_000_000)
        } else if shared_ordinary_projection_search {
            Some(16_000_000)
        } else {
            None
        };
        let mut exhausted_extended_projection_search = false;
        const INITIAL_PROJECTION_STEPS: usize = 2_000_000;
        let result = if let Some(limited_steps) = limited_projection_steps
            && use_default_budget
        {
            let mode = if start_without_projection_probes {
                // Sharing the imported binder scopes can expose long chains of
                // dependent projections. Try ordinary reduction before
                // speculative searches through those chains.
                kernel.limit_lean_check_without_projection_probes(limited_steps);
                LeanTheoremCheckMode::WithoutProjectionProbes
            } else if start_with_wider_conversion_memo {
                // Large materialized proofs can fill the conversion memo
                // before finishing even with the ordinary projection limit.
                kernel.widen_lean_conversion_judgments();
                kernel.limit_lean_projection_search(limited_steps, INITIAL_PROJECTION_STEPS);
                LeanTheoremCheckMode::WiderCanonicalConversionMemo
            } else {
                // Bound unsuccessful projection search across the proof.
                kernel.limit_lean_projection_search(limited_steps, INITIAL_PROJECTION_STEPS);
                LeanTheoremCheckMode::LimitedProjectionSearch
            };
            let limited = check(&mut kernel, mode);
            let limited = if dense_projection_retry
                && !start_without_projection_probes
                && !start_with_wider_conversion_memo
                && limited.as_ref().is_err_and(|error| kernel.can_retry_lean_shape_slots(error))
            {
                // The dense route leaves room for this retry and the usual
                // fallbacks. Keep the speculative projection allowance.
                drop(kernel);
                kernel = new_kernel();
                configure_initial(&mut kernel);
                kernel.widen_lean_shape_slots();
                kernel.limit_lean_projection_search(
                    WIDER_CANONICAL_SHAPE_CHECKING_STEPS,
                    INITIAL_PROJECTION_STEPS,
                );
                check(&mut kernel, LeanTheoremCheckMode::WiderCanonicalShapeSlots).or(limited)
            } else {
                limited
            };
            let limited = if shared_ordinary_projection_search
                && limited.as_ref().is_err_and(|error| kernel.exhausted_lean_projection_search(error))
            {
                // Both allowances were exhausted. Let more projected comparisons
                // run while reserving most of the retry for ordinary conversion.
                drop(kernel);
                kernel = new_kernel();
                configure_initial(&mut kernel);
                kernel.limit_lean_projection_search(32_000_000, 6_000_000);
                let extended = check(&mut kernel, LeanTheoremCheckMode::ExtendedLimitedProjectionSearch);
                exhausted_extended_projection_search = extended.as_ref().is_err_and(|error| {
                    kernel.exhausted_lean_projection_search(error)
                });
                extended.or(limited)
            } else {
                limited
            };
            if limited.is_ok() {
                limited
            } else {
                drop(kernel);
                kernel = new_kernel();
                configure_initial(&mut kernel);
                check(&mut kernel, LeanTheoremCheckMode::Initial)
            }
        } else {
            check(&mut kernel, LeanTheoremCheckMode::Initial)
        };
        let retry_without_changed_substitution = matches!(proof_budget, Some(LeanTheoremBudget::Dense))
            && !dense_projection_retry
            && !compact_dense_retry
            && !wide_theorem
            && use_default_budget
            && theorem_occurrences.is_some_and(|count| count > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES)
            && result.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            })
            && kernel.reused_changed_lean_substitutions();
        let initial_shape_recovery = matches!(
            proof_budget,
            Some(LeanTheoremBudget::Dense
                | LeanTheoremBudget::SharedOrdinary
                | LeanTheoremBudget::ShallowSharedOrdinary)
        ) || (proof_budget.is_none()
            && theorem_occurrences.is_some_and(|count| count > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES));
        let result = if initial_shape_recovery
            && !dense_projection_retry
            && !shared_ordinary_projection_search
            && !wide_theorem
            && !compact_dense_retry
            && use_default_budget
            && result.as_ref().is_err_and(|error| kernel.can_retry_lean_shape_slots(error))
        {
            // Retry the same checking mode when its shape slots were exhausted.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.widen_lean_shape_slots();
            kernel.extend_lean_checking_budget(WIDER_CANONICAL_SHAPE_CHECKING_STEPS);
            check(&mut kernel, LeanTheoremCheckMode::WiderCanonicalShapeSlots).or(result)
        } else {
            result
        };
        let retry_ordinary_without_projections = proof_budget.is_none()
            && !wide_theorem
            && use_default_budget
            && theorem_occurrences.is_some_and(|count| {
                (SMALL_LEAN_THEOREM_OCCURRENCES + 1..SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES)
                    .contains(&count)
            })
            && result.as_ref().is_err_and(|error| kernel.can_retry_without_projection_probes(error));
        let result = if proof_budget.is_none()
            && !wide_theorem
            && use_default_budget
            && theorem_occurrences.is_some_and(|count| {
                (SMALL_LEAN_THEOREM_OCCURRENCES + 1..SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES)
                    .contains(&count)
            })
            && result.as_ref().is_err_and(|error| kernel.can_retry_natural_comparison_headroom(error))
        {
            // Give completed numeric comparisons more checking headroom while
            // keeping the allowances for individual comparison probes.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.extend_lean_natural_comparison_headroom();
            check(&mut kernel, LeanTheoremCheckMode::NaturalComparisonHeadroom).or(result)
        } else {
            result
        };
        let result = if use_default_budget
            && let (Some(occurrences), Err(error)) = (definition_occurrences, &result)
            && let Some(budget) = kernel.lean_definition_retry_budget(error)
        {
            // A small value can still require expensive comparisons of its
            // dependent types. Reuse the expanded terms and charge both checks.
            drop(kernel);
            kernel = new_kernel();
            kernel.configure_lean_declaration(None, false);
            kernel.configure_lean_definition(occurrences, false);
            kernel.set_checking_budget(budget);
            check(&mut kernel, LeanTheoremCheckMode::Initial).or(result)
        } else {
            result
        };
        let result = if matches!(proof_budget, Some(LeanTheoremBudget::Dense))
            && !wide_theorem
            && use_default_budget
            && theorem_occurrences.is_some_and(|count| {
                count >= MAX_LARGE_DENSE_BODY_OCCURRENCES as usize
            })
            && result.as_ref().err().is_some_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::ConversionDepth
            })
        {
            // Congruence and reduction can alternate under many dependent
            // binders even when the imported proof itself is shallow.
            drop(kernel);
            kernel = new_kernel();
            kernel.retry_lean_dense_conversion(theorem_occurrences);
            check(&mut kernel, LeanTheoremCheckMode::DeepConversion).or(result)
        } else {
            result
        };
        let result = if proof_budget.is_none()
            && !wide_theorem
            && use_default_budget
            && theorem_occurrences.is_some_and(|count| count > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES)
            && result.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::ConversionDepth
            })
        {
            // Congruence can alternate with reduction through many dependent
            // binders even when the shared proof fits ordinary expansion.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.extend_lean_conversion_depth();
            check(&mut kernel, LeanTheoremCheckMode::DeepConversion).or(result)
        } else {
            result
        };
        let retry_structural_guards = theorem
            && proof_budget.is_none()
            && !wide_theorem
            && use_default_budget
            && result.as_ref().is_err_and(|error| kernel.can_retry_structural_guards(error));
        let retry_symbolic_naturals = retry_structural_guards && kernel.can_retry_symbolic_naturals();
        let result = if theorem
            && use_default_budget
            && result.as_ref().is_err_and(|error| kernel.can_retry_checked_division(error))
        {
            // Checked numeric division can still leave enclosing computation
            // too deep for the ordinary weak-head normalization stack.
            let initial_limit = kernel.checking_step_limit();
            drop(kernel);
            kernel = new_kernel();
            kernel.configure_lean_declaration(theorem_occurrences, false);
            kernel.extend_lean_division_normalization_depth();
            let checked = check(&mut kernel, LeanTheoremCheckMode::CheckedDivision);
            let checked = if initial_limit > kernel.checking_step_limit()
                && checked.as_ref().is_err_and(|error| {
                    LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
                })
            {
                // This proof needed more than the small retry's budget.
                // Keep the initial limit and index only completed weak-head
                // normalizations when checking again at the same depth.
                drop(kernel);
                kernel = new_kernel();
                kernel.configure_lean_declaration(theorem_occurrences, true);
                kernel.set_checking_budget(initial_limit);
                kernel.enable_lookup_only_normalization_shapes();
                kernel.extend_lean_division_normalization_depth();
                check(&mut kernel, LeanTheoremCheckMode::CheckedDivisionWithLookup).or(checked)
            } else {
                checked
            };
            checked.or(result)
        } else {
            result
        };
        let result = if retry_structural_guards && result.is_err() {
            drop(kernel);
            kernel = new_kernel();
            kernel.retry_lean_structural_guards(theorem_occurrences);
            check(&mut kernel, LeanTheoremCheckMode::StructuralGuards).or(result)
        } else {
            result
        };
        let checked = if theorem
            && use_default_budget
            && result.as_ref().is_err_and(|error| kernel.can_retry_proof_lets(error))
        {
            // A checked local definition can avoid expanding the witness into
            // every use of the proof. Recheck the entire theorem in a fresh
            // kernel and charge the first attempt through ReplayKernel::drop.
            drop(kernel);
            kernel = new_kernel();
            kernel.configure_lean_declaration(theorem_occurrences, false);
            kernel.retry_with_checked_proof_lets();
            let checked = check(&mut kernel, LeanTheoremCheckMode::CheckedProofLets);
            let checked = if checked.as_ref().is_err_and(|error| {
                Kernel::can_retry_small_proof(theorem_occurrences, error)
            }) {
                // A small witness can still compare large inferred types
                // after opening its lets. Recheck with composed keys for them.
                drop(kernel);
                kernel = new_kernel();
                kernel.configure_lean_declaration(theorem_occurrences, false);
                kernel.retry_composed_small_proof_lets();
                check(&mut kernel, LeanTheoremCheckMode::ComposedProofLets).or(checked)
            } else {
                checked
            };
            checked.or(result)
        } else if theorem
            && use_default_budget
            && result.as_ref().is_err_and(|error| {
                Kernel::can_retry_small_proof(theorem_occurrences, error)
            })
        {
            // A small body can still compare large dependent types. If the
            // first check spent most of its allowance in unsuccessful
            // projection searches, try composed judgments without them first.
            let without_projections_first = result.as_ref().is_err_and(|error| {
                kernel.can_retry_without_projection_probes(error)
            });
            let configure = |kernel: &mut Kernel, without_projections| {
                kernel.configure_lean_declaration(theorem_occurrences, false);
                kernel.retry_composed_small_proof();
                if without_projections {
                    kernel.disable_lean_projection_probes();
                    LeanTheoremCheckMode::ComposedSmallProofWithoutProjectionProbes
                } else {
                    LeanTheoremCheckMode::ComposedSmallProof
                }
            };
            drop(kernel);
            kernel = new_kernel();
            let mode = configure(&mut kernel, without_projections_first);
            let composed = check(&mut kernel, mode);
            if composed.as_ref().is_err_and(|error| {
                without_projections_first || kernel.can_retry_without_projection_probes(error)
            }) {
                drop(kernel);
                kernel = new_kernel();
                let mode = configure(&mut kernel, !without_projections_first);
                check(&mut kernel, mode).or(result)
            } else {
                composed.or(result)
            }
        } else {
            result
        };
        let checked = if theorem
            && use_default_budget
            && checked.as_ref().is_err_and(|error| {
                Kernel::can_retry_composed_medium_proof(theorem_occurrences, error)
            })
        {
            // Leave room for the ordinary recovery and its later fallbacks.
            // The separate shape table admits only completed normalizations.
            let use_normalization_shapes = attempt_count.get() == 1
                && proof_budget.is_none()
                && shared_ordinary_recovery.is_none()
                && !wide_theorem
                && kernel.normalization_shapes_at_capacity();
            drop(kernel);
            kernel = new_kernel();
            let completed = use_normalization_shapes && {
                kernel.retry_composed_medium_with_normalization_shapes(theorem_occurrences);
                check(&mut kernel, LeanTheoremCheckMode::ComposedMediumProofWithNormalizationShapes)
                    .is_ok()
            };
            if completed {
                Ok(())
            } else {
                if use_normalization_shapes {
                    drop(kernel);
                    kernel = new_kernel();
                }
                kernel.retry_composed_medium_proof(theorem_occurrences);
                check(&mut kernel, LeanTheoremCheckMode::ComposedMediumProof).or(checked)
            }
        } else {
            checked
        };
        let short_retry = if !wide_theorem
            && !extended_compact_retry
            && use_default_budget
            && let Err(error) = &checked
        {
            match proof_budget {
                Some(LeanTheoremBudget::Dense)
                    if Kernel::can_retry_short_dense_proof(theorem_occurrences, error) =>
                {
                    Some(LeanTheoremCheckMode::ShortDenseProof)
                }
                None if Kernel::can_retry_small_proof(theorem_occurrences, error) => {
                    Some(LeanTheoremCheckMode::ShortSmallProof)
                }
                _ => None,
            }
        } else {
            None
        };
        let checked = if let Some(mode) = short_retry {
            // Drop the previous kernel to account for its work and recheck the
            // same expanded terms with shorter speculative comparisons.
            drop(kernel);
            kernel = new_kernel();
            kernel.retry_short_lean_proof(theorem_occurrences, proof_budget);
            let shortened = check(&mut kernel, mode);
            if matches!(mode, LeanTheoremCheckMode::ShortSmallProof)
                && shortened.as_ref().is_err_and(|error| {
                    LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
                })
            {
                // A syntactically small witness may contain a large closed
                // decision computation. Reserve room for the ordinary extended
                // check if the closure evaluator cannot complete it.
                let closed_checked = if attempt_count.get() + 1 < MAX_THEOREM_CHECK_ATTEMPTS
                    && let Some(program) = closed_boolean_program(value)
                {
                    drop(kernel);
                    kernel = new_kernel();
                    configure_initial(&mut kernel);
                    kernel.retry_closed_boolean_program(program);
                    check(&mut kernel, LeanTheoremCheckMode::ClosedBooleanProgram).is_ok()
                } else {
                    false
                };
                if closed_checked {
                    Ok(())
                } else {
                    drop(kernel);
                    kernel = new_kernel();
                    kernel.retry_short_lean_proof(theorem_occurrences, proof_budget);
                    kernel.extend_lean_short_small_proof_budget();
                    check(&mut kernel, LeanTheoremCheckMode::ExtendedShortSmallProof).or(checked)
                }
            } else {
                shortened.or(checked)
            }
        } else {
            checked
        };
        let checked = if retry_symbolic_naturals && checked.is_err() {
            // Preserve the ordinary proof and guard retries. Only an observed
            // deep chain of structural guards enters this conversion search.
            drop(kernel);
            kernel = new_kernel();
            kernel.retry_lean_symbolic_naturals(theorem_occurrences);
            check(&mut kernel, LeanTheoremCheckMode::SymbolicNaturals).or(checked)
        } else {
            checked
        };
        let mut extended_shared_mode = None;
        let checked = if let Some(SharedOrdinaryRecovery::MoreSteps(retry_steps)) =
            shared_ordinary_recovery
            && use_default_budget
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            })
        {
            drop(kernel);
            kernel = new_kernel();
            kernel.retry_lean_shared_ordinary_proof(theorem_occurrences, retry_steps);
            let extended = check(&mut kernel, LeanTheoremCheckMode::SharedOrdinaryProof);
            if let Err(error) = &extended {
                if kernel.can_retry_lean_shape_slots(error) {
                    extended_shared_mode = Some(LeanTheoremCheckMode::WiderCanonicalShapeSlots);
                } else if retry_steps == LONG_SHARED_ORDINARY_CHECKING_STEPS
                    && LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
                {
                    // A long shared proof can exhaust its checking budget
                    // even when its canonical shapes fit the ordinary table.
                    extended_shared_mode = Some(LeanTheoremCheckMode::ExtendedSharedOrdinaryProof);
                }
            }
            extended.or(checked)
        } else {
            checked
        };
        let prioritize_conversion_memo = dense_projection_retry
            && !start_without_projection_probes
            && conversion_memo_full.get()
            && attempt_count.get() + 1 < MAX_THEOREM_CHECK_ATTEMPTS
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            });
        let checked = if prioritize_conversion_memo {
            // Try a larger conversion memo before another search with the
            // usual cap. Reserve an attempt for disabling projection probes.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.configure_lean_conversion_memo_recovery();
            check(&mut kernel, LeanTheoremCheckMode::WiderCanonicalConversionMemo).or(checked)
        } else {
            checked
        };
        let checked = if (proof_budget.is_none() || dense_projection_retry)
            && !compact_dense_retry
            && !wide_theorem
            && !start_without_projection_probes
            && use_default_budget
            && theorem_occurrences.is_some_and(|count| count > MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES)
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            })
        {
            // A speculative projection search can consume the budget before
            // ordinary reduction gets to the same operands. Keep projection
            // reduction and congruence available in the second check.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.disable_lean_projection_probes();
            check(&mut kernel, LeanTheoremCheckMode::WithoutProjectionProbes).or(checked)
        } else {
            checked
        };
        let checked = if retry_ordinary_without_projections && checked.is_err() {
            // Keep the existing recovery paths and try the ordinary budget
            // without the projection search that consumed the initial check.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.disable_lean_projection_probes();
            check(&mut kernel, LeanTheoremCheckMode::WithoutProjectionProbes).or(checked)
        } else {
            checked
        };
        let checked = if exhausted_extended_projection_search
            && attempt_count.get() < MAX_THEOREM_CHECK_ATTEMPTS
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            })
        {
            // The ordinary fallbacks have also stopped. Give the bounded
            // projection search a larger share of the same checking budget.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.limit_lean_projection_search(32_000_000, 12_000_000);
            check(&mut kernel, LeanTheoremCheckMode::WiderLimitedProjectionSearch).or(checked)
        } else {
            checked
        };
        let checked = if let Some(mode) = extended_shared_mode
            && attempt_count.get() < MAX_THEOREM_CHECK_ATTEMPTS
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            })
        {
            // Use the same shared-proof configuration after the existing
            // recovery paths have exhausted their fuel.
            drop(kernel);
            kernel = new_kernel();
            kernel.retry_lean_shared_ordinary_proof(
                theorem_occurrences,
                EXTENDED_SHARED_ORDINARY_CHECKING_STEPS,
            );
            if mode == LeanTheoremCheckMode::WiderCanonicalShapeSlots {
                kernel.widen_lean_shape_slots();
            }
            check(&mut kernel, mode).or(checked)
        } else {
            checked
        };
        let checked = if retry_without_changed_substitution
            && attempt_count.get() < MAX_THEOREM_CHECK_ATTEMPTS
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            })
        {
            // Reusing a substituted expression can change which later
            // reductions share their operands. Recompute substitutions
            // when the memoized attempt exhausted its checking budget.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.disable_changed_lean_substitutions();
            kernel.enable_lean_shape_node_recovery();
            // This recovery recomputes substitutions and restarts type checking.
            // Give the uncached traversal its own allowance.
            kernel.extend_lean_checking_budget(128_000_000);
            check(&mut kernel, LeanTheoremCheckMode::WithoutChangedSubstitutionCache).or(checked)
        } else {
            checked
        };
        let checked = if dense_projection_retry
            && !prioritize_conversion_memo
            && conversion_memo_full.get()
            && attempt_count.get() < MAX_THEOREM_CHECK_ATTEMPTS
            && checked.as_ref().is_err_and(|error| {
                LeanCheckFailure::classify(error) == LeanCheckFailure::CheckingSteps
            })
        {
            // Retain more established conversions when the dense proof
            // filled that memo and its existing attempts ran out of fuel.
            drop(kernel);
            kernel = new_kernel();
            configure_initial(&mut kernel);
            kernel.configure_lean_conversion_memo_recovery();
            check(&mut kernel, LeanTheoremCheckMode::WiderCanonicalConversionMemo).or(checked)
        } else {
            checked
        };
        DefinitionCheck {
            kernel,
            checked,
            checking_attempts,
            checking_elapsed: checking_start.map(|start| start.elapsed()),
            theorem_type_checked: established_theorem_type,
        }
    }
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
        ReplayKernel { kernel, checking_steps, cache_stats }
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
    Constant {
        name: u32,
        levels: u32,
    },
    Apply {
        function: u32,
        argument: u32,
    },
    Lambda {
        ty: u32,
        body: u32,
    },
    Pi {
        ty: u32,
        body: u32,
    },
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

impl<'a> Replay<'a> {
    fn new(allowed_axioms: &'a [LeanAxiom]) -> Self {
        Self {
            allowed_axioms,
            options: LeanReplayOptions::default(),
            gaps: None,
            checking_steps: Arc::new(AtomicUsize::new(0)),
            cache_stats: None,
            theorem_stats: None,
            definition_expansion_limit: None,
            names: vec![None],
            name_ids: BTreeMap::new(),
            levels: vec![None],
            expressions: Vec::new(),
            let_expressions: Vec::new(),
            project_expressions: Vec::new(),
            constant_levels: Vec::new(),
            literals: Vec::new(),
            free_binders: BinderMasks::default(),
            declarations: HashMap::new(),
            checked_theorems: Arc::default(),
            delta_priorities: Arc::default(),
            specialized_universes: Arc::default(),
            checked_instances: CheckedInstances::default(),
            inductive_constructors: BTreeMap::new(),
            projections: BTreeMap::new(),
            structure_constructors: Arc::new(BTreeMap::new()),
            fieldless_type_heads: Arc::new(BTreeMap::new()),
            quotient_names: BTreeMap::new(),
            natural_numbers: None,
            lean_numeral_types: Arc::default(),
            projected_natural_operations: Arc::default(),
            string_type: None,
            verified_natural_functions: BTreeMap::new(),
            checked: Vec::new(),
            next_binder: 1,
        }
    }

    fn kernel_environment(&self) -> KernelEnvironment {
        KernelEnvironment {
            structure_constructors: self.structure_constructors.clone(),
            lean_numeral_types: self.lean_numeral_types.clone(),
            projected_natural_operations: self.projected_natural_operations.clone(),
            specialized_universes: self.specialized_universes.clone(),
            fieldless_type_heads: self.fieldless_type_heads.clone(),
            checked_theorems: self.checked_theorems.clone(),
            delta_priorities: self.delta_priorities.clone(),
        }
    }

    fn kernel(&self) -> ReplayKernel {
        self.kernel_environment().start(
            self.checking_steps.clone(),
            self.cache_stats.clone(),
            self.options.checking_steps,
            self.gaps.as_ref().map(|gaps| gaps.budget_multiplier),
        )
    }

    fn checked_boolean_decision(&self) -> Option<String> {
        let id = self.canonical_name_id("Decidable.decide")?;
        self.declarations.get(&id)?.body.as_ref()?;
        Some(global_name(id))
    }

    fn checked_boolean_constructors(&self) -> Option<[String; 2]> {
        let (_, Expr::Global(no, _, _, None), Expr::Global(yes, _, _, None)) =
            self.checked_boolean_values().ok()??
        else {
            return None;
        };
        Some([no, yes])
    }

    fn checked_boolean_program(&self, witness: &Expr) -> Option<ClosedBooleanProgram> {
        let decision = self.checked_boolean_decision()?;
        if !ClosedBooleanProgram::mentions_decision(witness, &decision) {
            return None;
        }
        Some(ClosedBooleanProgram::new(decision, self.checked_boolean_constructors()?))
    }

    fn push_expression(&mut self, expression: Expression) {
        // Each side-table index is at most the current expression ID (u32).
        let expression = match expression {
            Expression::Bound(index) => ReplayExpression::Bound(index),
            Expression::Sort(level) => ReplayExpression::Sort(level),
            Expression::Constant { name, levels } => {
                let slot = self.constant_levels.len() as u32;
                self.constant_levels.push(levels);
                ReplayExpression::Constant { name, levels: slot }
            }
            Expression::Apply { function, argument } => {
                ReplayExpression::Apply { function, argument }
            }
            Expression::Lambda(binder) => ReplayExpression::Lambda {
                ty: binder.ty,
                body: binder.body,
            },
            Expression::Pi(binder) => ReplayExpression::Pi {
                ty: binder.ty,
                body: binder.body,
            },
            Expression::Let { ty, value, body, .. } => {
                let slot = self.let_expressions.len() as u32;
                self.let_expressions.push([ty, value, body]);
                ReplayExpression::Let(slot)
            }
            Expression::Project {
                type_name,
                field,
                structure,
            } => {
                let slot = self.project_expressions.len() as u32;
                self.project_expressions.push([type_name, field, structure]);
                ReplayExpression::Project(slot)
            }
            Expression::Natural(digits) => {
                let slot = self.literals.len() as u32;
                self.literals.push(digits);
                ReplayExpression::Natural(slot)
            }
            Expression::String(value) => {
                let slot = self.literals.len() as u32;
                self.literals.push(value);
                ReplayExpression::String(slot)
            }
            Expression::Metadata { expression, .. } => ReplayExpression::Metadata(expression),
        };
        // The reader has already checked that each child ID precedes this ID.
        let mask = |id: u32| self.free_binders.get(id);
        let under = |body| {
            let body = mask(body);
            (body >> 1) | (body & UNREPRESENTED_BINDER)
        };
        let required = match &expression {
            ReplayExpression::Bound(index) => 1u128 << (*index).min(127),
            ReplayExpression::Apply { function, argument } => mask(*function) | mask(*argument),
            ReplayExpression::Pi { ty, body } | ReplayExpression::Lambda { ty, body } => {
                mask(*ty) | under(*body)
            }
            ReplayExpression::Let(slot) => {
                let [ty, value, body] = self.let_expressions[*slot as usize];
                mask(ty) | mask(value) | under(body)
            }
            ReplayExpression::Project(slot) => {
                let [_, _, structure] = self.project_expressions[*slot as usize];
                mask(structure)
            }
            ReplayExpression::Metadata(expression) => mask(*expression),
            ReplayExpression::Sort(_)
            | ReplayExpression::Constant { .. }
            | ReplayExpression::Natural(_)
            | ReplayExpression::String(_) => 0,
        };
        self.free_binders.push(required);
        self.expressions.push(expression);
    }

    fn consume(&mut self, record: Record) -> KResult<()> {
        match record {
            Record::Name(id, name) => {
                let std::collections::btree_map::Entry::Vacant(entry) =
                    self.name_ids.entry(name.clone())
                else {
                    return Err("duplicate Lean name".into());
                };
                entry.insert(id);
                self.names.push(Some(name));
            }
            Record::Level(_, level) => self.levels.push(Some(level)),
            Record::Expression(_, expression) => self.push_expression(expression),
            Record::Declaration { kind, payload } => {
                let fields = object(&payload)?;
                match kind.as_str() {
                    "def" | "thm" | "opaque" => {
                        let name = self.name_id(fields, "name")?;
                        self.definition(&kind, fields, name)
                            .map_err(|error| format!("{}: {error}", self.display_name(name)))?;
                    }
                    "inductive" => self.inductive(fields)?,
                    "quot" => {
                        let name = self.name_id(fields, "name")?;
                        self.quotient(fields, name)
                            .map_err(|error| format!("{}: {error}", self.display_name(name)))?;
                    }
                    "axiom" => {
                        let name = self.name_id(fields, "name")?;
                        self.axiom(fields, name)
                            .map_err(|error| format!("{}: {error}", self.display_name(name)))?;
                    }
                    _ => {
                        let name = self.name_id(fields, "name")?;
                        return Err(format!(
                            "{}: unsupported Lean declaration: {kind}",
                            self.display_name(name)
                        ));
                    }
                }
            }
        }
        Ok(())
    }

    fn definition(&mut self, kind: &str, fields: &[JsonEntry], name: u32) -> KResult<()> {
        let expanded = self.expand_definition(kind, fields, name)?;
        let check = expanded.check(
            self.options.checking_steps.is_none(),
            self.theorem_stats.is_some() || self.gaps.is_some(),
            false,
            || self.kernel(),
            |value| self.checked_boolean_program(value),
        );
        self.finish_definition(expanded, check)
    }

    fn expand_definition(
        &mut self,
        kind: &str,
        fields: &[JsonEntry],
        name: u32,
    ) -> KResult<ExpandedDefinition> {
        if ids(fields, "all")? != [name] {
            return Err("mutual declaration groups are unsupported".into());
        }
        let mut delta_priority = None;
        let declaration_kind = match kind {
            "def" => {
                if string(field(fields, "safety")?)? != "safe" {
                    return Err("only safe definitions are supported".into());
                }
                delta_priority = Some(match field(fields, "hints")? {
                    JsonValue::String(hint) if hint == "abbrev" => LeanDeltaPriority::Abbrev,
                    JsonValue::String(hint) if hint == "opaque" => LeanDeltaPriority::Opaque,
                    value @ JsonValue::Object(_) => {
                        LeanDeltaPriority::Regular(integer(field(object(value)?, "regular")?)?)
                    }
                    _ => return Err("unsupported definition reducibility hint".into()),
                });
                DeclarationKind::Definition
            }
            "thm" => DeclarationKind::Theorem,
            "opaque" => {
                if field(fields, "isUnsafe")? != &JsonValue::Boolean(false) {
                    return Err("only safe opaque Lean declarations are supported".into());
                }
                DeclarationKind::Opaque
            }
            _ => return Err("unexpected definition kind".into()),
        };
        self.require_fresh_name(name)?;
        let parameters = self.parameters(fields)?;
        let theorem = declaration_kind == DeclarationKind::Theorem;
        let transparent = declaration_kind == DeclarationKind::Definition;
        let occurrence_limit = self
            .options
            .theorem_occurrences
            .map_or(MAX_UNSHARED_THEOREM_NODES, NonZeroUsize::get);
        let ty = if theorem {
            let mut expansion = Expansion::theorem_type();
            let start = (self.cache_stats.is_some() || self.gaps.is_some()).then(Instant::now);
            let mut ty = self.expand_term(fields, "type", &parameters, &mut expansion);
            let occurrence_limited = ty.as_ref().is_err_and(|error| error == EXPRESSION_OCCURRENCE_LIMIT);
            let visit_limited = ty.as_ref().is_err_and(|error| error == TERM_VISIT_LIMIT);
            let compact_type = if visit_limited {
                let root = integer(field(fields, "type")?)?;
                self.raw_expression_size_bounded(root, MAX_WIDE_THEOREM_TYPE_RAW_NODES)
            } else {
                None
            };
            let retry_compact = compact_type.is_some_and(|size| {
                matches!(size.logical_occurrences_le, [count, 0, 0, 0, 0]
                    if count <= MAX_COMPACT_THEOREM_TYPE_OCCURRENCES as u64)
            });
            let mut type_occurrence_limit = MAX_UNSHARED_THEOREM_TYPE_NODES;
            let mut type_before_retry = None;
            if (occurrence_limited && expansion.term_nodes != 0) || retry_compact {
                let previous_visits = MAX_EXPANDED_NODES - expansion.term_nodes;
                type_before_retry = Some(LeanTheoremTypeBeforeRetry {
                    term_visits: previous_visits,
                    universe_visits: MAX_EXPANDED_NODES - expansion.universe_nodes,
                    occurrences: type_occurrence_limit - expansion.unshared_nodes,
                });
                expansion = if retry_compact {
                    // Bound physical visits and materializations independently
                    // on a verified compact raw graph, while retaining the
                    // universe budget from the first attempt.
                    Expansion::theorem_type_visit_retry(expansion.universe_nodes, expansion.term_visits)
                } else {
                    // Retain the remaining physical budgets from the initial
                    // type expansion when the logical occurrence bound failed.
                    Expansion::theorem_type_retry(expansion.term_nodes, expansion.universe_nodes)
                };
                type_occurrence_limit = if retry_compact {
                    MAX_COMPACT_THEOREM_TYPE_OCCURRENCES
                } else {
                    MAX_WIDE_THEOREM_TYPE_OCCURRENCES
                };
                ty = self.expand_term(fields, "type", &parameters, &mut expansion);
            }
            self.theorem_stats = start.map(|start| LeanTheoremReplayStats {
                type_expansion_elapsed: start.elapsed(),
                type_raw_size_after_limit: if occurrence_limited {
                    self.raw_field_size(fields, "type")
                } else {
                    compact_type
                },
                type_before_retry,
                type_expanded: ty.is_ok(),
                type_term_visits: if retry_compact {
                    expansion.term_visits + type_before_retry.map_or(0, |first| first.term_visits)
                } else {
                    MAX_EXPANDED_NODES - expansion.term_nodes
                },
                type_term_materializations: retry_compact
                    .then(|| MAX_EXPANDED_NODES - expansion.term_nodes),
                type_universe_visits: MAX_EXPANDED_NODES - expansion.universe_nodes,
                type_occurrences: type_occurrence_limit - expansion.unshared_nodes,
                type_occurrence_limit,
                body_occurrence_limit: occurrence_limit,
                ..LeanTheoremReplayStats::default()
            });
            ty?
        } else if transparent {
            self.expand_definition_part(fields, &parameters, LeanDefinitionExpansionPart::Type)?.0
        } else {
            self.term(fields, "type", &parameters)?
        };
        if theorem && let Some(gaps) = &mut self.gaps {
            gaps.remember_theorem_type(&parameters, &ty);
        }
        let (
            value,
            body_occurrences,
            proof_budget,
            wide_theorem,
            compact_dense_retry,
            extended_compact_retry,
            dense_projection_start,
            shared_ordinary_recovery,
        ) = if theorem {
            let start = self.theorem_stats.is_some().then(Instant::now);
            let mut expansion = Expansion::theorem_body(occurrence_limit);
            if self.options.theorem_occurrences.is_none() {
                let root = integer(field(fields, "value")?)?;
                self.prepare_theorem_body_sharing(root, &mut expansion);
            }
            let mut materialization_limit = expansion.term_nodes;
            let mut value = self.expand_term(fields, "value", &parameters, &mut expansion);
            // A materialized node can schedule at most three children.
            // Share the corresponding visit bound across both attempts.
            let visit_limit = 3 * materialization_limit + 1;
            let retry_visits = visit_limit.saturating_sub(expansion.term_visits);
            let mut census = match expansion.body_census {
                Some(BodyOccurrenceCensus::Counted(size)) => Some(size),
                _ => None,
            };
            let occurrence_limited = value.as_ref().is_err_and(|error| error == EXPRESSION_OCCURRENCE_LIMIT);
            let raw_size = if expansion.prechecked_occurrences
                || (self.options.theorem_occurrences.is_none() && retry_visits != 0 && occurrence_limited)
            {
                *census.get_or_insert_with(|| self.raw_field_size(fields, "value"))
            } else {
                None
            };
            let materialization_limited =
                value.as_ref().is_err_and(|err| err == TERM_MATERIALIZATION_LIMIT);
            let large_compact_retry = if materialization_limited
                && self.options.theorem_occurrences.is_none()
            {
                let root = integer(field(fields, "value")?)?;
                let raw_limit = MAX_EXTENDED_COMPACT_BODY_RAW_NODES;
                census.get_or_insert_with(|| self.raw_expression_size_bounded(root, raw_limit))
                    .filter(|size| {
                        let [count, 0, 0, 0, 0] = size.logical_occurrences_le else {
                            return false;
                        };
                        if size.distinct_nodes > raw_limit {
                            return false;
                        }
                        if size.distinct_nodes > MAX_LARGE_BODY_RETRY_RAW_NODES {
                            // More raw IDs can fit within the ordinary logical
                            // bound while requiring many more scoped instances.
                            return count <= MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES as u64;
                        }
                        count > MAX_LARGE_DENSE_BODY_OCCURRENCES
                            || size.distinct_nodes > MAX_THEOREM_BODY_MATERIALIZATIONS
                            || (size.distinct_nodes >= MAX_THEOREM_BODY_MATERIALIZATIONS / 2
                                && count > MAX_MEDIUM_DENSE_BODY_OCCURRENCES)
                    })
            } else {
                None
            };
            let wide_scope_retry = if materialization_limited
                && !expansion.prechecked_occurrences
                && retry_visits != 0
                && large_compact_retry.is_none()
                && self.options.theorem_occurrences.is_none()
            {
                // A bounded census can cover the exact imports for every raw
                // node. This avoids falling back to the full binder scope when
                // the small memo fills up, within the original physical budget.
                let root = integer(field(fields, "value")?)?;
                census.flatten().filter(|size| {
                    self.free_binders.get(root) & UNREPRESENTED_BINDER != 0
                        && (MAX_LARGE_BODY_RETRY_RAW_NODES + 1..=MAX_LARGE_DENSE_BODY_MATERIALIZATIONS)
                            .contains(&size.distinct_nodes)
                        && matches!(size.logical_occurrences_le, [count, 0, 0, 0, 0]
                            if count <= MAX_WIDE_SCOPE_BODY_OCCURRENCES && count <= occurrence_limit as u64)
                })
            } else {
                None
            };
            // A proof can exhaust physical expansion before reaching the
            // logical occurrence limit. The bounded census establishes
            // whether the retry also needs the wider logical profile.
            let wide_size = raw_size.filter(within_wide_theorem_occurrence_limit).or_else(|| {
                large_compact_retry.filter(|size| size.logical_occurrences_le[0] > occurrence_limit as u64)
            });
            let extended_compact_retry = large_compact_retry
                .is_some_and(|size| size.distinct_nodes > MAX_LARGE_BODY_RETRY_RAW_NODES);
            let mut compact_dense_retry = false;
            if large_compact_retry.is_some()
                || (!expansion.prechecked_occurrences && retry_visits != 0
                    && (wide_size.is_some() || materialization_limited))
            {
                if let Some(stats) = self.theorem_stats.as_mut() {
                    stats.body_before_retry = Some(LeanTheoremBodyBeforeRetry {
                        term_visits: expansion.term_visits,
                        term_materializations: materialization_limit - expansion.term_nodes,
                        universe_visits: MAX_THEOREM_BODY_UNIVERSE_NODES - expansion.universe_nodes,
                        universe_memo_reuses: expansion.universe_memo_reuses(),
                    });
                }
                let shared_import = expansion.share_atoms
                    && expansion.wide_binders.is_some()
                    && materialization_limited
                    && self.options.theorem_occurrences.is_none()
                    && materialization_limit == MAX_THEOREM_BODY_MATERIALIZATIONS;
                let retry_raw_limit = census.flatten()
                    .filter(|&size| shared_import && dense_body_budgets(size)
                        == Some((MAX_THEOREM_BODY_MATERIALIZATIONS, MAX_WIDE_BODY_IMPORT_SHAPE_NODES)))
                    .map(|size| size.distinct_nodes);
                expansion = Expansion::theorem_body_with_import_shapes(occurrence_limit);
                compact_dense_retry = retry_raw_limit.is_some();
                let raw_limit = retry_raw_limit.or_else(|| {
                    large_compact_retry.or(wide_scope_retry).map(|size| size.distinct_nodes)
                });
                if let Some(raw_limit) = raw_limit {
                    expansion.share_atoms = true;
                    expansion.import_shapes = Some(ImportShapes {
                        raw_limit: Some(raw_limit),
                        wide_slots: true,
                        ..ImportShapes::default()
                    });
                }
                expansion.wide_binders = materialization_limited.then(|| {
                    wide_scope_retry.map_or_else(WideFreeBinderMemo::default, |size| {
                        WideFreeBinderMemo::with_limit(size.distinct_nodes)
                    })
                });
                expansion.term_visit_limit = retry_visits;
                if large_compact_retry.is_some() {
                    // The census verifies the reachable graph before allowing
                    // more instances of its scoped terms. This retry has its
                    // own materialization allowance and at most three child
                    // visits for each materialization.
                    expansion.term_nodes = if extended_compact_retry {
                        MAX_EXTENDED_COMPACT_BODY_MATERIALIZATIONS
                    } else {
                        MAX_LARGE_DENSE_BODY_MATERIALIZATIONS
                    };
                    expansion.term_visit_limit = 3 * expansion.term_nodes + 1;
                }
                materialization_limit = expansion.term_nodes;
                // The raw graph count covers logical occurrences. The retry
                // still expands in scope and charges materializations and visits.
                expansion.prechecked_occurrences = wide_size.is_some()
                    || large_compact_retry.is_some()
                    || wide_scope_retry.is_some();
                value = self.expand_term(fields, "value", &parameters, &mut expansion);
            }
            let occurrences = wide_size
                .or(large_compact_retry)
                .or(wide_scope_retry)
                .map_or(occurrence_limit - expansion.unshared_nodes, |size| {
                    if size.logical_occurrences_le[1..].iter().any(|&limb| limb != 0) {
                        usize::MAX
                    } else {
                        usize::try_from(size.logical_occurrences_le[0]).unwrap_or(usize::MAX)
                    }
                });
            let body_depth = expansion.depth_limit.saturating_sub(expansion.least_remaining_depth);
            if let Some(start) = start {
                let elapsed = start.elapsed();
                let raw_size = raw_size.or(large_compact_retry).or_else(|| {
                    value.as_ref().is_err_and(|error| matches!(
                        error.as_str(), EXPRESSION_OCCURRENCE_LIMIT | TERM_MATERIALIZATION_LIMIT | TERM_VISIT_LIMIT
                    ))
                        .then(|| *census.get_or_insert_with(|| self.raw_field_size(fields, "value")))
                        .flatten()
                });
                let stats = self.theorem_stats.as_mut().expect("theorem diagnostics are active");
                stats.body_expansion_elapsed = elapsed;
                stats.body_raw_size_after_limit = raw_size;
                stats.body_expanded = value.is_ok();
                stats.body_depth = body_depth;
                stats.body_import_shapes = expansion
                    .import_shapes
                    .as_ref()
                    .map_or(0, |shapes| shapes.shapes.len());
                stats.body_term_visits = expansion.term_visits;
                stats.body_term_materializations = materialization_limit - expansion.term_nodes;
                stats.body_universe_visits = MAX_THEOREM_BODY_UNIVERSE_NODES - expansion.universe_nodes;
                stats.body_universe_memo_reuses = expansion.universe_memo_reuses();
                stats.body_universe_normalizations = expansion.universe_normalizations;
                stats.body_occurrences = occurrences;
                stats.body_wide_occurrence_limit = wide_size.map(|_| MAX_WIDE_THEOREM_OCCURRENCES);
            }
            let checking_materialization_limit = if large_compact_retry.is_some() {
                MAX_THEOREM_BODY_MATERIALIZATIONS
            } else {
                materialization_limit
            };
            let proof_budget = theorem_body_checking_budget(
                body_depth,
                materialization_limit - expansion.term_nodes,
                checking_materialization_limit,
                expansion.share_atoms,
                wide_size.is_none().then_some(occurrences),
            );
            // Repeated references can make an otherwise ordinary proof
            // expensive to check even when its DAG is small enough to import.
            let materializations = materialization_limit - expansion.term_nodes;
            let enough_sharing = if materializations >= 8192 {
                occurrences >= 64 * materializations
            } else {
                // A small import can still produce many dependent comparisons
                // when shared subterms are referenced thousands of times.
                materializations >= 1024
                    && occurrences < SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES
                    && occurrences >= 1024 * materializations
            };
            let shared_ordinary_recovery = if wide_size.is_none() && enough_sharing {
                match proof_budget {
                    // This tier already has a larger first attempt. Give
                    // proofs that exhaust it a separate ordinary retry.
                    Some(LeanTheoremBudget::SharedOrdinary) => {
                        Some(SharedOrdinaryRecovery::MoreSteps(128_000_000))
                    }
                    None => match occurrences {
                        1_048_576..SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES => {
                            Some(SharedOrdinaryRecovery::MoreSteps(64_000_000))
                        }
                        SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES..MAX_SHARED_ORDINARY_RETRY_OCCURRENCES => {
                            Some(SharedOrdinaryRecovery::MoreSteps(LONG_SHARED_ORDINARY_CHECKING_STEPS))
                        }
                        MAX_SHARED_ORDINARY_RETRY_OCCURRENCES..=MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES => {
                            Some(SharedOrdinaryRecovery::LimitedProjections)
                        }
                        _ => None,
                    },
                    Some(_) => None,
                }
            } else {
                None
            };
            (
                value?,
                Some(occurrences),
                proof_budget,
                wide_size.is_some(),
                compact_dense_retry,
                extended_compact_retry,
                if wide_scope_retry.is_some() {
                    InitialDenseProjectionCheck::WithoutProbes
                } else if materializations >= 2 * MAX_THEOREM_BODY_MATERIALIZATIONS {
                    InitialDenseProjectionCheck::WiderConversionMemo
                } else {
                    InitialDenseProjectionCheck::Limited
                },
                shared_ordinary_recovery,
            )
        } else if transparent {
            let (value, occurrences) =
                self.expand_definition_part(fields, &parameters, LeanDefinitionExpansionPart::Body)?;
            (value, Some(occurrences), None, false, false, false, InitialDenseProjectionCheck::Limited, None)
        } else {
            (self.term(fields, "value", &parameters)?, None, None, false, false, false, InitialDenseProjectionCheck::Limited, None)
        };
        Ok(ExpandedDefinition {
            name,
            parameters,
            declaration_kind,
            delta_priority,
            ty,
            value,
            body_occurrences,
            proof_budget,
            wide_theorem,
            compact_dense_retry,
            extended_compact_retry,
            dense_projection_start,
            shared_ordinary_recovery,
        })
    }

    fn finish_definition(
        &mut self,
        expanded: ExpandedDefinition,
        check: DefinitionCheck,
    ) -> KResult<()> {
        let DefinitionCheck {
            mut kernel, checked, checking_attempts, checking_elapsed, theorem_type_checked,
        } = check;
        if let Some(stats) = self.theorem_stats.as_mut() {
            stats.checking_elapsed = checking_elapsed;
            stats.checking_attempts = checking_attempts;
        }
        if let Some(gaps) = &mut self.gaps {
            gaps.checking_attempts = checking_attempts;
            gaps.theorem_type_checked.set(theorem_type_checked);
        }
        checked?;
        let ExpandedDefinition { name, parameters, ty, value, declaration_kind, delta_priority, .. } = expanded;
        let theorem = declaration_kind == DeclarationKind::Theorem;
        let transparent = declaration_kind == DeclarationKind::Definition;
        let declaration = if theorem || transparent {
            // These checked terms already passed their separate expansion bounds.
            let mut declaration = Declaration {
                parameters,
                ty: Arc::new(ty),
                body: transparent.then(|| Arc::new(value)),
            };
            if transparent {
                self.enable_natural_operation(name, &mut declaration, &mut kernel)?;
            }
            declaration
        } else {
            Declaration::new(parameters, ty, None)?
        };
        drop(kernel);
        if let Some(mut body) = declaration.body.as_deref() {
            let mut parameters = 0;
            while let Expr::Lambda(_, _, result) = body {
                body = result;
                parameters += 1;
            }
            if is_lean_fieldless_type(body, &self.fieldless_type_heads) {
                Arc::make_mut(&mut self.fieldless_type_heads)
                    .insert(global_name(name), parameters);
            }
        }
        self.publish(name, declaration, declaration_kind)?;
        if let Some(priority) = delta_priority {
            Arc::make_mut(&mut self.delta_priorities).insert(name, priority);
        }
        Ok(())
    }

    fn term(&mut self, fields: &[JsonEntry], key: &str, parameters: &[u32]) -> KResult<Expr> {
        self.expand_term(fields, key, parameters, &mut Expansion::term())
    }

    fn inductive_type(
        &mut self,
        fields: &[JsonEntry],
        parameters: &[u32],
        occurrence_limit: usize,
    ) -> KResult<(Expr, usize, usize)> {
        self.expand_inductive_term(fields, "type", parameters, occurrence_limit, false)
    }

    fn expand_inductive_term(
        &mut self,
        fields: &[JsonEntry],
        field_name: &str,
        parameters: &[u32],
        mut occurrence_limit: usize,
        derived_claim: bool,
    ) -> KResult<(Expr, usize, usize)> {
        const MAX_CLAIM_RAW_NODES: usize = 8_192;
        const MAX_CLAIM_OCCURRENCES: usize = 67_108_864;

        let max_occurrences = if derived_claim {
            MAX_CLAIM_OCCURRENCES
        } else {
            MAX_COMPACT_INDUCTIVE_TYPE_NODES
        };
        let mut expansion = Expansion::inductive_term(occurrence_limit);
        let mut term = self.expand_term(fields, field_name, parameters, &mut expansion);
        if occurrence_limit < max_occurrences
            && expansion.term_nodes != 0
            && term.as_ref().is_err_and(|error| error == EXPRESSION_OCCURRENCE_LIMIT)
        {
            let root = integer(field(fields, field_name)?)?;
            let raw_limit = if derived_claim {
                MAX_CLAIM_RAW_NODES
            } else {
                MAX_COMPACT_INDUCTIVE_TYPE_RAW_NODES
            };
            if let Some(size) = self.raw_expression_size_bounded(root, raw_limit)
                && let [count, 0, 0, 0, 0] = size.logical_occurrences_le
                && count <= max_occurrences as u64
            {
                // A small family type can have heavily shared constructor fields.
                // Count physical expansion across both attempts independently.
                occurrence_limit = if derived_claim {
                    (4 * count as usize).next_power_of_two().min(max_occurrences)
                } else {
                    max_occurrences
                };
                let term_nodes = if derived_claim {
                    // A scoped instance can visit the same raw node under
                    // different binders. Bound both attempts together.
                    (4 * MAX_EXPANDED_NODES).saturating_sub(expansion.term_visits)
                } else {
                    expansion.term_nodes
                };
                expansion = Expansion {
                    term_nodes,
                    term_visits: expansion.term_visits,
                    universe_nodes: expansion.universe_nodes,
                    ..Expansion::inductive_term(occurrence_limit)
                };
                term = self.expand_term(fields, field_name, parameters, &mut expansion);
            }
        }
        let occurrences = occurrence_limit - expansion.unshared_nodes;
        Ok((term?, occurrences, occurrence_limit))
    }

    fn expand_term(
        &mut self,
        fields: &[JsonEntry],
        key: &str,
        parameters: &[u32],
        expansion: &mut Expansion,
    ) -> KResult<Expr> {
        let id = integer(field(fields, key)?)?;
        // Recursive expansions keep the same universe parameter scope. Reset
        // both the memo and the index before entering the next expression.
        const INDEXED_PARAMETER_COUNT: usize = 512;
        expansion.universe_parameter_ids = (parameters.len() >= INDEXED_PARAMETER_COUNT)
            .then(|| parameters.iter().copied().collect());
        if let Some(memo) = &mut expansion.universe_memo {
            memo.clear();
        }
        self.expression(id, parameters, &mut Vec::new(), expansion.depth_limit, expansion)
    }

    fn prepare_theorem_body_sharing(&self, root: u32, expansion: &mut Expansion) {
        expansion.body_census = Some(BodyOccurrenceCensus::Pending(root));
        if self.expressions.get(root as usize).is_none()
            || self.free_binders.get(root) & UNREPRESENTED_BINDER == 0
        {
            return;
        }
        // Dense graphs with deep imports can reach the materialization cap
        // before the ordinary trigger based on logical occurrences. Choose
        // sharing up front, while the full visit allowance is available.
        let Some(size) = self.raw_expression_size(root) else {
            return;
        };
        let Some((materializations, shapes)) = dense_body_budgets(size) else {
            return;
        };
        expansion.body_census = Some(BodyOccurrenceCensus::Counted(Some(size)));
        expansion.term_nodes = materializations;
        if materializations > MAX_THEOREM_BODY_MATERIALIZATIONS {
            expansion.term_visit_limit = 3 * materializations + 1;
        }
        expansion.import_shapes = Some(ImportShapes {
            raw_limit: Some(shapes),
            ..ImportShapes::default()
        });
        expansion.import_shape_remaining_trigger = None;
        expansion.wide_binders = Some(WideFreeBinderMemo::default());
        expansion.share_atoms = true;
    }

    fn expand_definition_part(
        &mut self,
        fields: &[JsonEntry],
        parameters: &[u32],
        part: LeanDefinitionExpansionPart,
    ) -> KResult<(Expr, usize)> {
        let (field, mut expansion, compact_limit) = match part {
            LeanDefinitionExpansionPart::Type => (
                "type",
                Expansion::definition_type(),
                MAX_COMPACT_DEFINITION_TYPE_OCCURRENCES,
            ),
            LeanDefinitionExpansionPart::Body => (
                "value",
                Expansion::definition_body(),
                MAX_COMPACT_DEFINITION_BODY_OCCURRENCES,
            ),
        };
        let mut occurrence_limit = expansion.unshared_nodes;
        let mut term = self.expand_term(fields, field, parameters, &mut expansion);
        let mut raw_size = None;
        if term.as_ref().is_err_and(|error| error == EXPRESSION_DEPTH_LIMIT) {
            let root = integer(super::field(fields, field)?)?;
            raw_size = self.raw_expression_size_bounded(root, MAX_LARGE_DEFINITION_RAW_NODES);
            if let Some(size) = raw_size
                && matches!(size.logical_occurrences_le, [count, 0, 0, 0, 0]
                    if count <= occurrence_limit as u64)
            {
                expansion = expansion.retry_large_definition(occurrence_limit, size.distinct_nodes);
                term = self.expand_term(fields, field, parameters, &mut expansion);
            }
        }
        let compact_raw_limit = MAX_COMPACT_DEFINITION_RAW_NODES;
        if expansion.depth_limit == MAX_DEPTH
            && term.as_ref().is_err_and(|error| error == EXPRESSION_OCCURRENCE_LIMIT)
            && expansion.term_nodes != 0
        {
            let root = integer(super::field(fields, field)?)?;
            raw_size = self.raw_expression_size_bounded(root, compact_raw_limit);
            if let Some(size) = raw_size.filter(|size| {
                matches!(size.logical_occurrences_le,
                    [count, 0, 0, 0, 0] if count <= compact_limit as u64)
            }) {
                if size.distinct_nodes > MAX_SMALL_DEFINITION_RETRY_RAW_NODES {
                    expansion = expansion.retry_definition_with_shared_visits(compact_limit);
                } else {
                    // A compact raw graph can still represent many expanded uses.
                    // Clear the scope-dependent expansion memo but retain the
                    // remaining term and universe budgets.
                    expansion = Expansion {
                        term_visits: expansion.term_visits,
                        universe_nodes: expansion.universe_nodes,
                        ..Expansion::shared_term(expansion.term_nodes, compact_limit)
                    };
                }
                occurrence_limit = compact_limit;
                term = self.expand_term(fields, field, parameters, &mut expansion);
            }
        }
        if expansion.charge_cached_visits
            && term.as_ref().is_err_and(|error| error == TERM_VISIT_LIMIT)
        {
            let body = matches!(part, LeanDefinitionExpansionPart::Body);
            let root = integer(super::field(fields, field)?)?;
            if raw_size.is_none() {
                let raw_limit = if body { MAX_DEFINITION_NODES } else { compact_raw_limit };
                raw_size = self.raw_expression_size_bounded(root, raw_limit);
            }
            if let Some(size) = raw_size
                && let [count, 0, 0, 0, 0] = size.logical_occurrences_le
                && ((body && count <= occurrence_limit as u64)
                    || (size.distinct_nodes <= compact_raw_limit && count <= compact_limit as u64))
            {
                // A type, or a body after the logical retry, can still
                // spend its visit budget on repeated hits. Preserve all
                // preceding visits and retain only one bounded shared term.
                if count > occurrence_limit as u64 {
                    occurrence_limit = compact_limit;
                }
                expansion = expansion.retry_definition_with_shared_visits(occurrence_limit);
                term = self.expand_term(fields, field, parameters, &mut expansion);
            }
        }
        if expansion.depth_limit == MAX_DEPTH
            && term.as_ref().is_err_and(|error| matches!(
                error.as_str(),
                EXPRESSION_OCCURRENCE_LIMIT | TERM_VISIT_LIMIT | TERM_MATERIALIZATION_LIMIT | EXPRESSION_DEPTH_LIMIT
            ))
        {
            let root = integer(super::field(fields, field)?)?;
            let size = raw_size.or_else(|| {
                self.raw_expression_size_bounded(root, MAX_LARGE_DEFINITION_RAW_NODES)
            });
            raw_size = size;
            if let Some(size) = size
                && matches!(size.logical_occurrences_le, [count, 0, 0, 0, 0]
                    if count <= MAX_LARGE_DEFINITION_OCCURRENCES as u64
                        && size.distinct_nodes > MAX_COMPACT_DEFINITION_RAW_NODES)
            {
                occurrence_limit = MAX_LARGE_DEFINITION_OCCURRENCES;
                expansion = expansion.retry_large_definition(occurrence_limit, size.distinct_nodes);
                term = self.expand_term(fields, field, parameters, &mut expansion);
            }
        }
        let occurrences = occurrence_limit - expansion.unshared_nodes;
        if (self.cache_stats.is_some() || self.gaps.is_some())
            && term.as_ref().is_err_and(|error| matches!(
                error.as_str(), EXPRESSION_OCCURRENCE_LIMIT | TERM_VISIT_LIMIT | TERM_MATERIALIZATION_LIMIT
            ))
        {
            self.definition_expansion_limit = Some(LeanDefinitionExpansionLimit {
                part,
                occurrence_limit,
                term_visits: expansion.term_visits,
                occurrences,
                raw_size: raw_size.or_else(|| self.raw_field_size(fields, field)),
            });
        }
        Ok((term?, occurrences))
    }

    fn expression(
        &mut self,
        id: u32,
        parameters: &[u32],
        binders: &mut Vec<u64>,
        depth: usize,
        expansion: &mut Expansion,
    ) -> KResult<Expr> {
        Ok(self
            .expression_node(id, parameters, binders, depth, expansion, false)?
            .into_term())
    }

    fn expression_node(
        &mut self,
        id: u32,
        parameters: &[u32],
        binders: &mut Vec<u64>,
        depth: usize,
        expansion: &mut Expansion,
        keep_shared_root: bool,
    ) -> KResult<ExpansionNode> {
        if matches!(self.expressions.get(id as usize), Some(ReplayExpression::Apply { .. })) {
            return self.expand_application(id, parameters, binders, depth, expansion);
        }
        let depth = expansion.descend(depth)?;
        expansion.visit_term()?;
        let unshared_before = expansion.unshared_nodes;
        expansion.spend_occurrence()?;
        let expression = self
            .expressions
            .get(id as usize)
            .ok_or_else(|| format!("undefined expression ID {id}"))?;
        let resolve_binder = |index: u32| {
            binders
                .iter()
                .rev()
                .nth(index as usize)
                .copied()
                .ok_or("out-of-scope de Bruijn variable")
        };
        // Depth, visits and the logical occurrence are charged before reuse.
        if keep_shared_root
            && let Some(variables) = expansion.shared_variables.as_ref()
            && let ReplayExpression::Bound(index) = expression
        {
            let binder = resolve_binder(*index)?;
            if let Some(term) = variables.get(&binder) {
                return Ok(ExpansionNode::Shared(term.clone()));
            }
            expansion.materialize_term()?;
            // The same binder can appear at different de Bruijn indices.
            let term = Arc::new(Expr::Var(binder));
            expansion
                .shared_variables
                .as_mut()
                .expect("variable sharing enabled")
                .insert(binder, term.clone());
            return Ok(ExpansionNode::Shared(term));
        }
        // An application can keep a shared binder root. An owned binder
        // body would have to clone its boxed suffix out of the memo.
        let key = if keep_shared_root
            && expansion.share_atoms
            && matches!(
                expression,
                ReplayExpression::Sort(_)
                    | ReplayExpression::Constant { .. }
                    | ReplayExpression::Natural(_)
                    | ReplayExpression::String(_)
            )
        {
            // These nodes have no term imports. Universe parameters and
            // declarations stay fixed for the lifetime of this expansion.
            Some(ExpansionKey::Imports(id, Vec::new()))
        } else if keep_shared_root
            && expansion.share_binders
            && matches!(
                expression,
                ReplayExpression::Lambda { .. }
                    | ReplayExpression::Pi { .. }
                    | ReplayExpression::Let(_)
            )
        {
            self.expansion_key(id, binders, expansion)?
        } else {
            None
        };
        if let Some(term) = expansion.reuse(key.as_ref(), depth)? {
            return Ok(ExpansionNode::Shared(term));
        }
        expansion.materialize_term()?;
        let prior_depth = key
            .as_ref()
            .map(|_| std::mem::replace(&mut expansion.least_remaining_depth, depth));
        let term = match expression {
            ReplayExpression::Bound(index) => Expr::Var(resolve_binder(*index)?),
            ReplayExpression::Sort(level) => Expr::Sort(Sort::Lean(self.expression_level(
                *level,
                parameters,
                depth,
                expansion,
            )?)),
            ReplayExpression::Constant { name, levels } => {
                self.observe_gap_reference(*name);
                let declaration = self
                    .declarations
                    .get(name)
                    .ok_or_else(|| format!("unchecked constant name ID {name}"))?;
                let levels = self.constant_levels[*levels as usize]
                    .iter()
                    .map(|&id| self.expression_level(id, parameters, depth, expansion))
                    .collect::<KResult<Vec<_>>>()?;
                if levels.is_empty() {
                    declaration.reference(*name, levels)?
                } else {
                    let key = (*name, levels);
                    if let Some(instance) = expansion.instances.get(&key) {
                        instance.clone()
                    } else {
                        // The current declaration's universe scope has already
                        // been checked above, even when an instance is reused.
                        let instance = if expansion.reuse_checked_instances {
                            self.checked_instances.reference(
                                id, *name, key.1.clone(), declaration,
                            )?
                        } else {
                            declaration.reference(*name, key.1.clone())?
                        };
                        expansion.instances.insert(key, instance.clone());
                        instance
                    }
                }
            }
            ReplayExpression::Apply { .. } => unreachable!("application expanded separately"),
            ReplayExpression::Lambda { ty, body } | ReplayExpression::Pi { ty, body } => {
                let (ty, body) = (*ty, *body);
                let lambda = matches!(expression, ReplayExpression::Lambda { .. });
                let ty = Arc::new(self.expression(ty, parameters, binders, depth, expansion)?);
                let (id, body) = self.binder_body(body, parameters, binders, depth, expansion)?;
                let body = Arc::new(body);
                if lambda {
                    Expr::Lambda(id, ty, body)
                } else {
                    Expr::Pi(id, ty, body)
                }
            }
            ReplayExpression::Let(slot) => {
                let [ty, value, body] = self.let_expressions[*slot as usize];
                let ty = Box::new(self.expression(ty, parameters, binders, depth, expansion)?);
                let value =
                    Box::new(self.expression(value, parameters, binders, depth, expansion)?);
                let (id, body) = self.binder_body(body, parameters, binders, depth, expansion)?;
                Expr::Let(id, ty, value, Box::new(body))
            }
            ReplayExpression::Project(slot) => {
                let [type_name, field, structure] = self.project_expressions[*slot as usize];
                self.observe_gap_reference(type_name);
                let info = self
                    .projections
                    .get(&type_name)
                    .cloned()
                    .ok_or("unchecked or unsupported Lean projection family")?;
                let field = field as usize;
                if field >= info.fields {
                    return Err("Lean projection field out of range".into());
                }
                let structure =
                    self.expression(structure, parameters, binders, depth, expansion)?;
                Expr::LeanProject(Box::new(structure), field, info)
            }
            ReplayExpression::Metadata(expression) => {
                self.expression(*expression, parameters, binders, depth, expansion)?
            }
            ReplayExpression::Natural(digits) => {
                if self.gaps.as_ref().is_some_and(|gaps| !gaps.origins.is_empty())
                    && let Some(name) = self.canonical_name_id("Nat")
                {
                    self.observe_gap_reference(name);
                }
                let info = self
                    .natural_numbers
                    .clone()
                    .ok_or("natural number literal requires the checked Lean Nat declaration")?;
                let digits = self.literals[*digits as usize].trim_start_matches('0');
                let digits = if digits.is_empty() { "0" } else { digits };
                Expr::LeanNat(digits.into(), info)
            }
            ReplayExpression::String(value) => {
                let value: Arc<str> = self.literals[*value as usize].as_str().into();
                Expr::LeanString(value, self.checked_string_type()?)
            }
        };
        if let Some(prior_depth) = prior_depth {
            Ok(expansion.remember(key, depth, prior_depth, unshared_before, term))
        } else {
            Ok(ExpansionNode::Owned(term))
        }
    }

    fn binder_body(
        &mut self,
        body: u32,
        parameters: &[u32],
        binders: &mut Vec<u64>,
        depth: usize,
        expansion: &mut Expansion,
    ) -> KResult<(u64, Expr)> {
        let binder = self.fresh();
        // Only freshly allocated IDs enter this stack. A memoized binder
        // expression returns as a whole, without entering its body again.
        // Thus this ID uniquely identifies the full prefix of binders.
        let outer = expansion.binder_scope.replace(binder);
        binders.push(binder);
        let body = self.expression(body, parameters, binders, depth, expansion);
        binders.pop();
        expansion.binder_scope = outer;
        Ok((binder, body?))
    }

    fn expansion_key(
        &self,
        id: u32,
        binders: &[u64],
        expansion: &mut Expansion,
    ) -> KResult<Option<ExpansionKey>> {
        // The raw indices determine the relevant fragment of the binder scope.
        let mut required = self.free_binders.get(id);
        if expansion.memo.is_none() {
            return Ok(None);
        }
        if required & UNREPRESENTED_BINDER != 0 {
            if let Some(memo) = &mut expansion.wide_binders
                && let Some(bindings) = memo.bindings(self, id, binders)?
            {
                if let Some(shapes) = &mut expansion.import_shapes
                    && shapes.wide_slots
                    && let Some(shape) = shapes.shape(self, id, MAX_IMPORT_SHAPE_DEPTH, Some(memo))
                {
                    return Ok(Some(ExpansionKey::Shape(shape, bindings)));
                }
                return Ok(Some(ExpansionKey::Imports(id, bindings)));
            }
            let scope = expansion.binder_scope.or_else(|| binders.is_empty().then_some(0));
            return Ok(scope.map(|scope| ExpansionKey::Scope(id, scope)));
        }
        let mut bindings = Vec::with_capacity(required.count_ones() as usize);
        while required != 0 {
            let index = required.trailing_zeros() as usize;
            let position = binders
                .len()
                .checked_sub(index + 1)
                .ok_or("out-of-scope de Bruijn variable")?;
            bindings.push(binders[position]);
            required &= required - 1;
        }
        let raw = ExpansionKey::Imports(id, bindings);
        if expansion.import_shapes.is_none()
            && expansion.term_nodes <= MAX_THEOREM_BODY_MATERIALIZATIONS
                - MIN_PROACTIVE_IMPORT_SHAPE_MATERIALIZATIONS
            && let Some(BodyOccurrenceCensus::Pending(root)) = expansion.body_census
            && self.free_binders.get(root) & UNREPRESENTED_BINDER == 0
        {
            // A compact physical graph can exhaust materializations before
            // the logical occurrence trigger. Share the rest of such a graph
            // in place, keeping the already expanded nodes and counters.
            let size = self.raw_expression_size(root);
            expansion.body_census = Some(BodyOccurrenceCensus::Counted(size));
            if let Some((raw_limit, share_atoms)) = size.and_then(proactive_body_import_shapes) {
                expansion.import_shapes = Some(ImportShapes {
                    raw_limit: Some(raw_limit),
                    ..ImportShapes::default()
                });
                expansion.share_atoms = share_atoms;
            }
        }
        let proactive = expansion.import_shape_remaining_trigger.is_some_and(|trigger| {
            expansion.unshared_nodes <= trigger
                && MAX_THEOREM_BODY_MATERIALIZATIONS - expansion.term_nodes
                    >= MIN_PROACTIVE_IMPORT_SHAPE_MATERIALIZATIONS
        });
        if expansion.import_shapes.is_none() && !proactive {
            return Ok(Some(raw));
        }
        // Preserve every raw lookup once shape interning starts.
        if expansion.memo.as_ref().is_some_and(|memo| memo.contains_key(&raw)) {
            return Ok(Some(raw));
        }
        if expansion.import_shapes.is_none() && let Some(census) = expansion.body_census {
            let size = match census {
                BodyOccurrenceCensus::Pending(root) => self.raw_expression_size(root),
                BodyOccurrenceCensus::Counted(size) => size,
            };
            expansion.body_census = Some(BodyOccurrenceCensus::Counted(size));
            if let Some(size) = size
                && (size.logical_occurrences_le[1..].iter().any(|&limb| limb != 0)
                    || size.logical_occurrences_le[0] > MAX_UNSHARED_THEOREM_NODES as u64)
                && within_wide_theorem_occurrence_limit(&size)
            {
                // The census counts the entire raw graph. Retain the existing
                // expansion, including its physical counters and scope memo.
                expansion.prechecked_occurrences = true;
                expansion.import_shapes = Some(ImportShapes {
                    raw_limit: Some(MAX_WIDE_BODY_IMPORT_SHAPE_NODES),
                    ..ImportShapes::default()
                });
            }
        }
        let shape = expansion
            .import_shapes
            .get_or_insert_with(ImportShapes::default)
            .shape(self, id, MAX_IMPORT_SHAPE_DEPTH, None);
        Ok(Some(match (shape, raw) {
            (Some(shape), ExpansionKey::Imports(_, bindings)) => ExpansionKey::Shape(shape, bindings),
            (_, raw) => raw,
        }))
    }

    fn expand_application(
        &mut self,
        root: u32,
        parameters: &[u32],
        binders: &mut Vec<u64>,
        depth: usize,
        expansion: &mut Expansion,
    ) -> KResult<ExpansionNode> {
        enum Frame {
            Visit(u32, usize),
            Assemble {
                key: Option<ExpansionKey>,
                depth: usize,
                prior_depth: usize,
                unshared_before: usize,
            },
        }

        // Traverse both application edges on the work list. Other syntax can
        // change the binder scope and is still handled by expression.
        let mut work = vec![Frame::Visit(root, depth)];
        let mut terms = Vec::new();
        while let Some(frame) = work.pop() {
            match frame {
                Frame::Visit(id, depth) => {
                    let Some(&ReplayExpression::Apply { function, argument }) =
                        self.expressions.get(id as usize)
                    else {
                        terms.push(self.expression_node(
                            id, parameters, binders, depth, expansion, true,
                        )?);
                        continue;
                    };
                    let depth = expansion.descend(depth)?;
                    expansion.visit_term()?;
                    let unshared_before = expansion.unshared_nodes;
                    expansion.spend_occurrence()?;

                    let key = self.expansion_key(id, binders, expansion)?;
                    if let Some(term) = expansion.reuse(key.as_ref(), depth)? {
                        terms.push(ExpansionNode::Shared(term));
                    } else {
                        expansion.materialize_term()?;
                        let prior_depth =
                            std::mem::replace(&mut expansion.least_remaining_depth, depth);
                        work.push(Frame::Assemble {
                            key,
                            depth,
                            prior_depth,
                            unshared_before,
                        });
                        work.push(Frame::Visit(argument, depth));
                        work.push(Frame::Visit(function, depth));
                    }
                }
                Frame::Assemble {
                    key,
                    depth,
                    prior_depth,
                    unshared_before,
                } => {
                    let argument = terms.pop().expect("expanded application argument");
                    let function = terms.pop().expect("expanded application function");
                    let term = Expr::Apply(function.into_shared(), argument.into_shared());
                    terms.push(expansion.remember(key, depth, prior_depth, unshared_before, term));
                }
            }
        }
        Ok(terms.pop().expect("expanded application root"))
    }

    fn expression_level(
        &self,
        id: u32,
        parameters: &[u32],
        depth: usize,
        expansion: &mut Expansion,
    ) -> KResult<Level> {
        // A whole level already normalized in this parameter scope only needs
        // one lookup. A new level still pays for all of its recursive visits.
        if let Some(remaining) = &mut expansion.universe_memo_uses_remaining
            && let Some(depth) = depth.checked_sub(1)
            && let Some(saved) = expansion.universe_memo.as_ref().and_then(|memo| memo.get(&id))
            && depth >= saved.required_depth
        {
            spend(remaining, 1).map_err(|_| UNIVERSE_LIMIT)?;
            expansion.least_remaining_depth = expansion
                .least_remaining_depth
                .min(depth - saved.required_depth);
            return Ok(saved.level.clone());
        }
        self.level(id, parameters, depth, expansion)
    }

    fn level(
        &self,
        id: u32,
        parameters: &[u32],
        depth: usize,
        expansion: &mut Expansion,
    ) -> KResult<Level> {
        const LEVEL_MEMO_CAPACITY: usize = 256;
        let depth = expansion.descend(depth)?;
        let before = expansion.universe_nodes;
        spend(&mut expansion.universe_nodes, 1).map_err(|_| UNIVERSE_LIMIT)?;
        if let Some(saved) = expansion
            .universe_memo
            .as_ref()
            .and_then(|memo| memo.get(&id))
            .filter(|saved| depth >= saved.required_depth)
        {
            // Keep the same visit guard even when normalization is shared.
            // On exhaustion retain the partial count the old walk reports.
            let rest = saved.visits - 1;
            if rest > expansion.universe_nodes {
                expansion.universe_nodes = 0;
                return Err(UNIVERSE_LIMIT.into());
            }
            expansion.universe_nodes -= rest;
            expansion.least_remaining_depth = expansion
                .least_remaining_depth
                .min(depth - saved.required_depth);
            return Ok(saved.level.clone());
        }
        expansion.universe_normalizations += 1;
        let prior = expansion
            .universe_memo
            .as_ref()
            .filter(|memo| memo.len() < LEVEL_MEMO_CAPACITY)
            .map(|_| std::mem::replace(&mut expansion.least_remaining_depth, depth));
        let level = self
            .levels
            .get(id as usize)
            .ok_or_else(|| format!("undefined level ID {id}"))?;
        let normalized = match level {
            None => Ok(Level::number(0)),
            Some(ExportLevel::Param(id)) => {
                let declared = expansion.universe_parameter_ids.as_ref().map_or_else(
                    || parameters.contains(id),
                    |index| index.contains(id),
                );
                if !declared {
                    return Err(format!("undeclared universe parameter ID {id}"));
                }
                Ok(Level::variable(universe(*id)))
            }
            Some(ExportLevel::Succ(n)) => self.level(*n, parameters, depth, expansion)?.successor(),
            Some(ExportLevel::Max(a, b) | ExportLevel::Imax(a, b)) => {
                let a = self.level(*a, parameters, depth, expansion)?;
                let b = self.level(*b, parameters, depth, expansion)?;
                Ok(if matches!(level, Some(ExportLevel::Max(..))) {
                    a.into_maximum(b)
                } else {
                    a.imax(&b)
                })
            }
        }?;
        if let Some(prior) = prior {
            let required_depth = depth - expansion.least_remaining_depth;
            expansion.least_remaining_depth = prior.min(expansion.least_remaining_depth);
            let memo = expansion.universe_memo.as_mut().expect("level memo enabled");
            if memo.len() < LEVEL_MEMO_CAPACITY {
                memo.insert(
                    id,
                    ExpandedLevel {
                        level: normalized.clone(),
                        required_depth,
                        visits: before - expansion.universe_nodes,
                    },
                );
            }
        }
        Ok(normalized)
    }

    fn fresh(&mut self) -> u64 {
        let fresh = self.next_binder;
        self.next_binder += 1;
        fresh
    }

    fn parameters(&self, fields: &[JsonEntry]) -> KResult<Vec<u32>> {
        let parameters = ids(fields, "levelParams")?;
        let mut seen = BTreeSet::new();
        for &id in &parameters {
            self.require_name(id)?;
            if !seen.insert(id) {
                return Err("duplicate universe parameter".into());
            }
        }
        Ok(parameters)
    }

    fn name_id(&self, fields: &[JsonEntry], key: &str) -> KResult<u32> {
        let id = integer(field(fields, key)?)?;
        self.require_name(id)?;
        Ok(id)
    }

    fn require_name(&self, id: u32) -> KResult<()> {
        if id == 0 || id as usize >= self.names.len() {
            return Err(format!("undefined declaration or universe name ID {id}"));
        }
        Ok(())
    }

    fn require_fresh_name(&self, name: u32) -> KResult<()> {
        if self.declarations.contains_key(&name)
            || self.gaps.as_ref().is_some_and(|gaps| gaps.origins.contains_key(&name))
        {
            return Err(format!("duplicate declaration name ID {name}"));
        }
        Ok(())
    }

    fn publish(
        &mut self,
        name: u32,
        declaration: Declaration,
        kind: DeclarationKind,
    ) -> KResult<()> {
        self.require_fresh_name(name)?;
        if kind == DeclarationKind::Theorem {
            Arc::make_mut(&mut self.checked_theorems).insert(global_name(name));
        }
        self.checked.push(CheckedDeclaration {
            name: self.display_name(name),
            kind,
        });
        self.declarations.insert(name, declaration);
        Ok(())
    }

    // Built-in names such as Nat.pred have a canonical path of plain
    // components. Resolve each component by its interned parent and spelling.
    fn canonical_name_id(&self, path: &str) -> Option<u32> {
        let mut prefix = 0;
        for component in path.split('.') {
            if component.is_empty() || component.contains(['"', '\\']) {
                return None;
            }
            let component = if component.bytes().all(|byte| byte.is_ascii_digit()) {
                Name::Number { prefix, digits: component.into() }
            } else {
                Name::String { prefix, text: component.into() }
            };
            prefix = *self.name_ids.get(&component)?;
        }
        Some(prefix)
    }

    fn checked_named_reference(&self, expected: &str, universes: Vec<Level>) -> KResult<Expr> {
        let Some(name) = self.canonical_name_id(expected) else {
            return Err(format!("missing checked declaration {expected}"));
        };
        self.observe_gap_reference(name);
        let declaration = self.declarations.get(&name)
            .ok_or_else(|| format!("missing checked declaration {expected}"))?;
        declaration.reference(name, universes)
    }

    fn display_name(&self, mut id: u32) -> String {
        let mut parts = Vec::new();
        while let Some(name) = &self.names[id as usize] {
            match name {
                Name::String { prefix, text } => {
                    parts.push(
                        if text.is_empty()
                            || text.contains(['.', '"', '\\'])
                            || text.bytes().all(|byte| byte.is_ascii_digit())
                        {
                            format!("{text:?}")
                        } else {
                            text.clone()
                        },
                    );
                    id = *prefix;
                }
                Name::Number { prefix, digits } => {
                    parts.push(digits.clone());
                    id = *prefix;
                }
            }
        }
        parts.reverse();
        parts.join(".")
    }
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
            || !matches!(term.as_ref(),
                Expr::Apply(..) | Expr::Pi(..) | Expr::Lambda(..) | Expr::Fix(..)
                    | Expr::Let(..) | Expr::LeanProject(..) | Expr::Eliminate(..))
        {
            return self.term(term, depth, remaining);
        }
        let key = Arc::as_ptr(term);
        if let Some(&(occurrences, height)) = self.checked.get(&key)
            && occurrences <= *remaining && height <= depth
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
    spend(remaining, nodes)
        .map_err(|_| EXPRESSION_OCCURRENCE_LIMIT.into())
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn deep_ordinary_theorem_budget_accounts_for_physical_expansion() {
        let selected = |depth, nodes| {
            theorem_body_checking_budget(depth, nodes, MAX_THEOREM_BODY_MATERIALIZATIONS, false, None)
        };
        let depth = LARGE_ORDINARY_THEOREM_BODY_DEPTH;
        let nodes = MAX_THEOREM_BODY_MATERIALIZATIONS / 2;
        assert!(selected(depth - 1, nodes).is_none());
        assert!(selected(depth, nodes - 1).is_none());
        assert!(matches!(selected(depth, nodes), Some(LeanTheoremBudget::Deep)));
        assert!(matches!(
            selected(STANDARD_THEOREM_BODY_DEPTH + 1, 1),
            Some(LeanTheoremBudget::Deep),
        ));
    }

    #[test]
    fn deep_shared_ordinary_theorem_budget_requires_all_expansion_bounds() {
        let selected = |depth, nodes, occurrences| {
            theorem_body_checking_budget(
                depth,
                nodes,
                MAX_THEOREM_BODY_MATERIALIZATIONS,
                false,
                Some(occurrences),
            )
        };
        let depth = DEEP_SHARED_ORDINARY_THEOREM_BODY_DEPTH;
        let nodes = DEEP_SHARED_ORDINARY_THEOREM_BODY_MATERIALIZATIONS;
        let occurrences = DEEP_SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES;
        assert!(selected(depth - 1, nodes, occurrences).is_none());
        assert!(selected(depth, nodes - 1, occurrences).is_none());
        assert!(selected(depth, nodes, occurrences - 1).is_none());
        assert!(selected(depth, nodes, MAX_ORDINARY_LEAN_THEOREM_OCCURRENCES + 1).is_none());
        assert!(matches!(
            selected(depth, nodes, occurrences),
            Some(LeanTheoremBudget::DeepSharedOrdinary),
        ));
    }

    #[test]
    fn shared_ordinary_theorem_budget_requires_large_physical_and_logical_expansions() {
        let select = |depth, nodes, occurrences| {
            theorem_body_checking_budget(
                depth, nodes, MAX_THEOREM_BODY_MATERIALIZATIONS, false, occurrences,
            )
        };
        let depth = SHARED_ORDINARY_THEOREM_BODY_DEPTH;
        let nodes = SHARED_ORDINARY_THEOREM_BODY_MATERIALIZATIONS;
        let occurrences = SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES;
        assert!(matches!(
            select(depth - 1, nodes, Some(occurrences)),
            Some(LeanTheoremBudget::ShallowSharedOrdinary),
        ));
        assert!(select(depth, nodes - 1, Some(occurrences)).is_none());
        assert!(select(depth, nodes, Some(occurrences - 1)).is_none());
        assert!(select(depth, nodes, None).is_none());
        assert!(matches!(
            select(depth, nodes, Some(occurrences)),
            Some(LeanTheoremBudget::SharedOrdinary),
        ));
    }

    #[test]
    fn larger_proactive_body_indexes_raw_ids_without_enabling_dense_checking() {
        let size = LeanRawExpressionSize {
            distinct_nodes: 330_902,
            logical_occurrences_le: [4_057_353_819, 0, 0, 0, 0],
        };
        assert_eq!(proactive_body_import_shapes(size), Some((330_902, false)));
        assert_eq!(
            proactive_body_import_shapes(LeanRawExpressionSize {
                distinct_nodes: MAX_THEOREM_BODY_MATERIALIZATIONS,
                ..size
            }),
            Some((MAX_WIDE_BODY_IMPORT_SHAPE_NODES, true)),
        );
        assert_eq!(
            proactive_body_import_shapes(LeanRawExpressionSize {
                distinct_nodes: MAX_LARGE_DENSE_BODY_MATERIALIZATIONS + 1,
                ..size
            }),
            None,
        );
    }

    #[test]
    fn dense_body_budgets_are_bounded_by_graph_and_occurrence_counts() {
        let budgets = |distinct_nodes, occurrences| dense_body_budgets(LeanRawExpressionSize {
            distinct_nodes,
            logical_occurrences_le: [occurrences, 0, 0, 0, 0],
        });
        let medium = MAX_THEOREM_BODY_MATERIALIZATIONS;
        let large = MAX_LARGE_DENSE_BODY_MATERIALIZATIONS;
        assert_eq!(budgets(MIN_DENSE_BODY_RAW_NODES - 1, 1), None);
        assert_eq!(
            budgets(MIN_DENSE_BODY_RAW_NODES, 1),
            Some((medium, MAX_WIDE_BODY_IMPORT_SHAPE_NODES)),
        );
        assert_eq!(budgets(medium, MAX_MEDIUM_DENSE_BODY_OCCURRENCES - 1),
            Some((medium, MAX_WIDE_BODY_IMPORT_SHAPE_NODES)));
        assert_eq!(budgets(medium, MAX_MEDIUM_DENSE_BODY_OCCURRENCES), None);
        assert_eq!(budgets(large, MAX_LARGE_DENSE_BODY_OCCURRENCES - 1),
            Some((large, MAX_LARGE_DENSE_IMPORT_SHAPE_NODES)));
        assert_eq!(budgets(large, MAX_LARGE_DENSE_BODY_OCCURRENCES), None);
        assert_eq!(budgets(large + 1, MAX_LARGE_DENSE_BODY_OCCURRENCES - 1), None);
    }

    #[test]
    fn theorem_application_sharing_preserves_scope_and_the_unshared_budget() {
        let mut replay = Replay::new(&[]);
        for expression in [
            Expression::Bound(2),
            Expression::Bound(0),
            Expression::Apply {
                function: 0,
                argument: 1,
            },
        ] {
            replay.push_expression(expression);
        }
        let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
        let mut parse = |outer, middle, inner| {
            let ExpansionNode::Shared(term) = replay
                .expression_node(
                    2,
                    &[],
                    &mut vec![outer, middle, inner],
                    MAX_DEPTH,
                    &mut expansion,
                    false,
                )
                .unwrap()
            else {
                panic!("expected application");
            };
            let Expr::Apply(f, a) = term.as_ref() else {
                panic!("expected application");
            };
            assert!(matches!(f.as_ref(), Expr::Var(id) if *id == outer));
            assert!(matches!(a.as_ref(), Expr::Var(id) if *id == inner));
            term
        };
        let first = parse(40, 45, 50);
        assert!(Arc::ptr_eq(&first, &parse(40, 45, 50)));
        assert!(Arc::ptr_eq(&first, &parse(40, 46, 50)));
        assert!(!Arc::ptr_eq(&first, &parse(40, 45, 51)));
        assert!(!Arc::ptr_eq(&first, &parse(41, 45, 50)));
        assert_eq!(expansion.term_visits, 11);
        assert_eq!(MAX_THEOREM_BODY_MATERIALIZATIONS - expansion.term_nodes, 7);
        assert_eq!(MAX_UNSHARED_THEOREM_NODES - expansion.unshared_nodes, 15);
    }

    #[test]
    fn theorem_applications_reuse_expansion_across_irrelevant_outer_binders() {
        let mut replay = Replay::new(&[]);
        for expression in [
            Expression::Bound(1),
            Expression::Sort(0),
            Expression::Lambda(super::super::Binder {
                name: 0,
                ty: 1,
                body: 0,
                info: super::super::BinderInfo::Default,
            }),
            Expression::Apply {
                function: 2,
                argument: 1,
            },
        ] {
            replay.push_expression(expression);
        }

        let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
        let mut expand =
            |mut binders| replay.expression(3, &[], &mut binders, MAX_DEPTH, &mut expansion);
        let (Expr::Apply(first, _), Expr::Apply(reused, _), Expr::Apply(distinct, _)) = (
            expand(vec![7, 99]).unwrap(),
            expand(vec![8, 9, 99]).unwrap(),
            expand(vec![8, 9, 100]).unwrap(),
        ) else {
            panic!("expected three applications");
        };
        assert!(Arc::ptr_eq(&first, &reused));
        assert!(!Arc::ptr_eq(&first, &distinct));
        assert!(
            matches!(first.as_ref(), Expr::Lambda(_, _, body) if matches!(body.as_ref(), Expr::Var(99)))
        );
        assert!(
            matches!(distinct.as_ref(), Expr::Lambda(_, _, body) if matches!(body.as_ref(), Expr::Var(100)))
        );
        assert_eq!(
            expand(vec![]).unwrap_err(),
            "out-of-scope de Bruijn variable"
        );
    }

    #[test]
    fn proactive_import_shapes_preserve_existing_raw_entries() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Bound(0));
        replay.push_expression(Expression::Bound(1));
        replay.push_expression(Expression::Apply { function: 0, argument: 0 });
        replay.push_expression(Expression::Apply { function: 1, argument: 1 });
        let mut expansion =
            Expansion::theorem_body(MIN_PROACTIVE_IMPORT_SHAPE_OCCURRENCES + 10);
        let ExpansionNode::Shared(first) = replay
            .expression_node(2, &[], &mut vec![10], 2, &mut expansion, true).unwrap()
        else {
            panic!("expected shared application");
        };
        assert!(expansion.import_shapes.is_none());

        expansion.term_nodes =
            MAX_THEOREM_BODY_MATERIALIZATIONS - MIN_PROACTIVE_IMPORT_SHAPE_MATERIALIZATIONS;
        expansion.unshared_nodes = 10;
        let ExpansionNode::Shared(same_raw) = replay
            .expression_node(2, &[], &mut vec![10], 2, &mut expansion, true).unwrap()
        else {
            panic!("expected shared application");
        };
        assert!(Arc::ptr_eq(&first, &same_raw));
        assert!(expansion.import_shapes.is_none());
        replay.expression_node(3, &[], &mut vec![10, 11], 2, &mut expansion, true).unwrap();
        assert!(expansion.import_shapes.is_some());
    }

    #[test]
    fn proactive_import_shapes_can_reuse_the_earlier_census() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
        expansion.body_census = Some(BodyOccurrenceCensus::Counted(Some(LeanRawExpressionSize {
            distinct_nodes: 64,
            logical_occurrences_le: [MAX_UNSHARED_THEOREM_NODES as u64 + 1, 0, 0, 0, 0],
        })));
        expansion.term_nodes =
            MAX_THEOREM_BODY_MATERIALIZATIONS - MIN_PROACTIVE_IMPORT_SHAPE_MATERIALIZATIONS;
        expansion.unshared_nodes = 100;
        assert!(matches!(
            replay.expansion_key(0, &[], &mut expansion).unwrap(),
            Some(ExpansionKey::Shape(..)),
        ));
        assert!(expansion.prechecked_occurrences);
        assert_eq!(expansion.unshared_nodes, 100);
    }

    #[test]
    fn import_shapes_preserve_scope_and_raw_accounting() {
        let mut replay = Replay::new(&[]);
        for term in [
            Expression::Bound(0),
            Expression::Bound(1),
            Expression::Bound(2),
            Expression::Apply { function: 0, argument: 1 },
            Expression::Apply { function: 1, argument: 2 },
            Expression::Apply { function: 2, argument: 1 },
        ] {
            replay.push_expression(term);
        }
        let mut expansion = Expansion::theorem_body_with_import_shapes(9);
        let mut expand = |id, binders: &[u64], depth| {
            replay.expression_node(id, &[], &mut binders.to_vec(), depth, &mut expansion, true)
        };
        let ExpansionNode::Shared(first) = expand(3, &[10, 11], 2).unwrap() else {
            panic!("expected application");
        };
        let ExpansionNode::Shared(shifted) = expand(4, &[10, 11, 12], 2).unwrap() else {
            panic!("expected application");
        };
        let ExpansionNode::Shared(reversed) = expand(5, &[10, 11, 12], 2).unwrap() else {
            panic!("expected application");
        };
        assert!(Arc::ptr_eq(&first, &shifted));
        assert!(!Arc::ptr_eq(&first, &reversed));
        assert_eq!(expansion.term_visits, 7);
        assert_eq!(expansion.unshared_nodes, 0);
        assert_eq!(MAX_THEOREM_BODY_MATERIALIZATIONS - expansion.term_nodes, 4);

        let mut limited = Expansion::theorem_body_with_import_shapes(9);
        limited.term_visit_limit = 2;
        let error = replay
            .expression(3, &[], &mut vec![10, 11], 2, &mut limited)
            .unwrap_err();
        assert_eq!(error, "Lean replay expansion limit exceeded (term visits)");
        assert_eq!(limited.term_visits, 2);

        expansion.unshared_nodes = 10;
        assert!(matches!(
            replay.expression_node(4, &[], &mut vec![10, 11, 12], 1, &mut expansion, true),
            Err(e) if e.contains("depth limit")
        ));
        assert!(matches!(
            replay.expression_node(4, &[], &mut vec![10, 11], 2, &mut expansion, true),
            Err(e) if e == "out-of-scope de Bruijn variable"
        ));
        expansion.unshared_nodes = 2;
        assert!(matches!(
            replay.expression_node(4, &[], &mut vec![10, 11, 12], 2, &mut expansion, true),
            Err(e) if e.contains("expression occurrences")
        ));
    }

    #[test]
    fn import_shape_binders_keep_the_local_slot_separate() {
        let mut replay = Replay::new(&[]);
        for term in [
            Expression::Sort(0),
            Expression::Bound(0),
            Expression::Bound(1),
            Expression::Bound(2),
            Expression::Apply { function: 1, argument: 2 },
            Expression::Apply { function: 1, argument: 3 },
            Expression::Apply { function: 2, argument: 1 },
        ] {
            replay.push_expression(term);
        }
        for body in [4, 5, 6] {
            replay.push_expression(Expression::Lambda(super::super::Binder {
                name: 0,
                ty: 0,
                body,
                info: super::super::BinderInfo::Default,
            }));
        }
        let mut expansion = Expansion::theorem_body_with_import_shapes(15);
        let mut expand = |id, binders: &[u64]| {
            replay.expression_node(id, &[], &mut binders.to_vec(), 3, &mut expansion, true)
        };
        let ExpansionNode::Shared(first) = expand(7, &[10]).unwrap() else {
            panic!("expected lambda");
        };
        let ExpansionNode::Shared(shifted) = expand(8, &[10, 11]).unwrap() else {
            panic!("expected lambda");
        };
        let ExpansionNode::Shared(swapped) = expand(9, &[10]).unwrap() else {
            panic!("expected lambda");
        };
        assert!(Arc::ptr_eq(&first, &shifted));
        assert!(!Arc::ptr_eq(&first, &swapped));
        assert_eq!(expansion.unshared_nodes, 0);
    }

    #[test]
    fn import_shape_falls_back_for_high_masks_or_incomplete_walk() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        replay.push_expression(Expression::Bound(127));
        replay.push_expression(Expression::Apply { function: 0, argument: 1 });
        replay.push_expression(Expression::Apply { function: 0, argument: 0 });
        replay.push_expression(Expression::Metadata {
            expression: 0,
            data: JsonValue::Object(Vec::new()),
        });
        replay.push_expression(Expression::Apply { function: 4, argument: 0 });
        let mut expansion = Expansion::theorem_body_with_import_shapes(20);
        let scope = (0..128).collect::<Vec<_>>();
        assert!(replay.expansion_key(2, &scope, &mut expansion).unwrap().is_none());
        expansion.binder_scope = Some(128);
        assert!(matches!(
            replay.expansion_key(2, &scope, &mut expansion).unwrap(),
            Some(ExpansionKey::Scope(2, 128)),
        ));
        assert!(matches!(
            replay.expansion_key(5, &[], &mut expansion).unwrap(),
            Some(ExpansionKey::Imports(5, bindings)) if bindings.is_empty(),
        ));
        assert!(ImportShapes::default().shape(&replay, 3, 1, None).is_none());
        assert!(ImportShapes::default().shape(&replay, 3, 2, None).is_some());
    }

    #[test]
    fn theorem_application_variables_share_by_resolved_binder() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Bound(0));
        replay.push_expression(Expression::Bound(1));
        let mut expansion = Expansion::theorem_body(4);

        let mut visit = |id, binders: &[u64], depth, keep_shared| {
            replay.expression_node(id, &[], &mut binders.to_vec(), depth, &mut expansion, keep_shared)
        };
        let ExpansionNode::Shared(first) = visit(0, &[10], 2, true).unwrap() else {
            panic!("expected shared variable");
        };
        let ExpansionNode::Shared(outer) = visit(1, &[10, 11], 1, true).unwrap() else {
            panic!("expected shared variable");
        };
        let ExpansionNode::Shared(inner) = visit(0, &[10, 11], 1, true).unwrap() else {
            panic!("expected shared variable");
        };
        assert!(Arc::ptr_eq(&first, &outer));
        assert!(matches!(inner.as_ref(), Expr::Var(11)));
        assert!(!Arc::ptr_eq(&outer, &inner));
        assert!(matches!(
            visit(1, &[10, 11], 1, false).unwrap(),
            ExpansionNode::Owned(Expr::Var(10))
        ));
        assert!(matches!(visit(0, &[10], 0, true), Err(e) if e.contains("depth limit")));
        assert!(matches!(visit(0, &[10], 1, true), Err(e) if e.contains("expression occurrences")));
        assert_eq!(expansion.term_visits, 5);
        assert_eq!(MAX_THEOREM_BODY_MATERIALIZATIONS - expansion.term_nodes, 3);

        let mut ordinary_type = Expansion::theorem_type();
        assert!(matches!(
            replay.expression_node(0, &[], &mut vec![10], 1, &mut ordinary_type, true).unwrap(),
            ExpansionNode::Owned(Expr::Var(10))
        ));
    }

    #[test]
    fn theorem_binder_sharing_reuses_the_local_binder_and_charges_all_occurrences() {
        let mut replay = Replay::new(&[]);
        for expression in [
            Expression::Sort(0),
            Expression::Bound(0),
            Expression::Bound(1),
            Expression::Apply {
                function: 2,
                argument: 1,
            },
            Expression::Lambda(super::super::Binder {
                name: 0,
                ty: 0,
                body: 3,
                info: super::super::BinderInfo::Default,
            }),
            Expression::Apply {
                function: 4,
                argument: 4,
            },
        ] {
            replay.push_expression(expression);
        }
        let mut expansion = Expansion::theorem_body(11);
        let Expr::Apply(left, right) = replay
            .expression(5, &[], &mut vec![99], MAX_DEPTH, &mut expansion)
            .unwrap()
        else {
            panic!("expected application");
        };
        let lambda = |term: &Expr| match term {
            Expr::Lambda(binder, _, body) => {
                let Expr::Apply(outer, inner) = body.as_ref() else {
                    panic!("expected application in lambda");
                };
                assert!(matches!(outer.as_ref(), Expr::Var(99)));
                assert!(matches!(inner.as_ref(), Expr::Var(id) if id == binder));
                (*binder, inner.clone())
            }
            _ => panic!("expected lambda"),
        };
        let (left_binder, left_body) = lambda(&left);
        let (right_binder, right_body) = lambda(&right);
        assert_eq!(left_binder, right_binder);
        assert!(Arc::ptr_eq(&left, &right));
        assert!(Arc::ptr_eq(&left_body, &right_body));
        assert_eq!(expansion.term_visits, 7);
        assert_eq!(MAX_THEOREM_BODY_MATERIALIZATIONS - expansion.term_nodes, 6);
        assert_eq!(expansion.unshared_nodes, 0);

        let mut bounds = Expansion::theorem_body(25);
        replay
            .expression(4, &[], &mut vec![99], MAX_DEPTH, &mut bounds)
            .unwrap();
        assert_eq!(
            replay.expression(4, &[], &mut vec![99], 2, &mut bounds).unwrap_err(),
            "Lean replay expression depth limit exceeded"
        );
        assert_eq!(
            replay.expression(4, &[], &mut vec![], MAX_DEPTH, &mut bounds).unwrap_err(),
            "out-of-scope de Bruijn variable"
        );
    }

    #[test]
    fn deep_binder_imports_share_only_in_the_same_full_scope() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        replay.push_expression(Expression::Bound(128));
        replay.push_expression(Expression::Apply { function: 1, argument: 1 });
        replay.push_expression(Expression::Apply { function: 2, argument: 2 });
        let lambda = |body| Expression::Lambda(super::super::Binder {
            name: 0,
            ty: 0,
            body,
            info: super::super::BinderInfo::Default,
        });
        let mut prefix = 3;
        for _ in 0..128 {
            replay.push_expression(lambda(prefix));
            prefix += 1;
        }
        replay.push_expression(lambda(prefix));
        replay.push_expression(lambda(prefix));
        replay.push_expression(Expression::Apply {
            function: prefix + 1,
            argument: prefix + 2,
        });
        let Expr::Apply(first, second) = replay
            .expression(
                prefix + 3,
                &[],
                &mut vec![],
                MAX_THEOREM_BODY_DEPTH,
                &mut Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES),
            )
            .unwrap()
        else {
            panic!("expected the two scopes");
        };
        let imported = |mut term: &Expr| {
            let Expr::Lambda(outer, _, _) = term else {
                panic!("expected the outer binder");
            };
            for _ in 0..129 {
                let Expr::Lambda(_, _, body) = term else {
                    panic!("expected a binder");
                };
                term = body;
            }
            let Expr::Apply(left, right) = term else {
                panic!("expected the shared term");
            };
            assert!(Arc::ptr_eq(left, right));
            let Expr::Apply(variable, _) = left.as_ref() else {
                panic!("expected the imported variable");
            };
            assert!(matches!(variable.as_ref(), Expr::Var(id) if id == outer));
            *outer
        };
        assert_ne!(imported(&first), imported(&second));
    }

    #[test]
    fn owned_let_bodies_do_not_cache_their_boxed_suffixes() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        for body in 0..256 {
            replay.push_expression(Expression::Let {
                name: 0,
                ty: 0,
                value: 0,
                body,
                nondependent: true,
            });
        }
        let mut expansion = Expansion::theorem_body(769);
        replay
            .expression(256, &[], &mut vec![], MAX_THEOREM_BODY_DEPTH, &mut expansion)
            .unwrap();
        assert_eq!(expansion.term_visits, 769);
        assert!(expansion.memo.as_ref().unwrap().is_empty());
    }

    #[test]
    fn theorem_applications_reuse_expansion_only_with_sufficient_depth() {
        let mut replay = Replay::new(&[]);
        replay.levels.push(Some(ExportLevel::Succ(0)));
        for expression in [
            Expression::Sort(1),
            Expression::Sort(0),
            Expression::Apply {
                function: 0,
                argument: 1,
            },
            Expression::Apply {
                function: 2,
                argument: 1,
            },
        ] {
            replay.push_expression(expression);
        }
        let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
        let mut expand = |id, depth| {
            replay.expression(id, &[], &mut Vec::new(), depth, &mut expansion)
        };
        let (Expr::Apply(first, _), Expr::Apply(reused, _)) =
            (expand(2, 6).unwrap(), expand(2, 4).unwrap())
        else {
            panic!("expected two expansions of the same application");
        };
        assert!(Arc::ptr_eq(&first, &reused));
        assert!(expand(2, 3).unwrap_err().contains("depth limit"));
        expand(3, 5).unwrap();
        assert!(expand(3, 4).unwrap_err().contains("depth limit"));
    }

    #[test]
    fn theorem_proof_universe_visits_have_a_separate_bound() {
        let mut replay = Replay::new(&[]);
        for previous in 0..15 {
            replay.levels.push(Some(ExportLevel::Max(previous, previous)));
        }
        let mut body = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
        assert_eq!(replay.level(14, &[], MAX_DEPTH, &mut body).unwrap(), Level::number(0));
        assert_eq!(body.universe_nodes, 1);
        assert_eq!(body.universe_normalizations, 15);

        for (id, mut expansion) in [
            (15, Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES)),
            (14, Expansion::theorem_type()),
        ] {
            assert_eq!(
                replay.expression_level(id, &[], MAX_DEPTH, &mut expansion).unwrap_err(),
                "Lean replay universe level expansion limit exceeded"
            );
        }
    }

    #[test]
    fn theorem_proof_reuses_a_whole_normalized_level_in_its_own_budget() {
        let mut replay = Replay::new(&[]);
        for previous in 0..4 {
            replay.levels.push(Some(ExportLevel::Max(previous, previous)));
        }
        let mut body = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
        body.universe_memo_uses_remaining = Some(2);
        assert_eq!(
            replay.expression_level(4, &[], MAX_DEPTH, &mut body).unwrap(),
            Level::number(0),
        );
        let remaining = body.universe_nodes;
        assert_eq!(remaining, MAX_THEOREM_BODY_UNIVERSE_NODES - 31);
        for _ in 0..2 {
            assert_eq!(
                replay.expression_level(4, &[], MAX_DEPTH, &mut body).unwrap(),
                Level::number(0),
            );
        }
        assert_eq!(body.universe_nodes, remaining);
        assert_eq!(body.universe_normalizations, 5);
        assert_eq!(
            replay.expression_level(4, &[], MAX_DEPTH, &mut body).unwrap_err(),
            UNIVERSE_LIMIT,
        );
    }

    #[test]
    fn expanded_universe_memo_checks_depth_and_parameter_scope() {
        let mut replay = Replay::new(&[]);
        replay.levels.push(Some(ExportLevel::Param(2)));
        replay.levels.push(Some(ExportLevel::Succ(1)));
        replay.push_expression(Expression::Sort(2));
        let mut body = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
        let fields = [JsonEntry {
            key: "value".into(),
            value: JsonValue::Number("0".into()),
        }];
        replay
            .expand_term(&fields, "value", &[2], &mut body)
            .unwrap();
        assert_eq!(
            replay.expression_level(2, &[2], 1, &mut body).unwrap_err(),
            "Lean replay expression depth limit exceeded"
        );
        assert_eq!(
            replay.expand_term(&fields, "value", &[3], &mut body).unwrap_err(),
            "undeclared universe parameter ID 2"
        );
        let wide_parameters = (2..514).rev().collect::<Vec<_>>();
        replay
            .expand_term(&fields, "value", &wide_parameters, &mut body)
            .unwrap();
        assert_eq!(body.universe_parameter_ids.as_ref().unwrap().len(), 512);
        let other_parameters = (3..515).collect::<Vec<_>>();
        assert_eq!(
            replay
                .expand_term(&fields, "value", &other_parameters, &mut body)
                .unwrap_err(),
            "undeclared universe parameter ID 2"
        );
        replay
            .expand_term(&fields, "value", &[2], &mut body)
            .unwrap();
        assert!(body.universe_parameter_ids.is_none());
    }

    #[test]
    fn deep_compact_ordinary_budget_requires_depth_and_sharing() {
        let budget = |depth, nodes, occurrences| {
            theorem_body_checking_budget(
                depth, nodes, MAX_THEOREM_BODY_MATERIALIZATIONS, false, Some(occurrences),
            )
        };
        assert!(matches!(
            budget(957, 30_835, 233_994_803),
            Some(LeanTheoremBudget::DeepCompactOrdinary)
        ));
        for (depth, nodes, occurrences) in [
            (767, 30_835, 233_994_803),
            (957, 24_575, 233_994_803),
            (957, 30_835, DEEP_SHARED_ORDINARY_THEOREM_BODY_OCCURRENCES - 1),
        ] {
            assert!(budget(depth, nodes, occurrences).is_none());
        }
        assert!(matches!(
            budget(957, 32_768, 233_994_803),
            Some(LeanTheoremBudget::DeepSharedOrdinary)
        ));
    }

    #[test]
    fn theorem_body_depth_budget_allows_longer_application_chains() {
        let deepest_spine = MAX_THEOREM_BODY_DEPTH as u32 - 2;
        for nest_argument in [false, true] {
            let mut replay = Replay::new(&[]);
            replay.push_expression(Expression::Sort(0));
            // The deepest sort and its universe use two visits after the chain.
            for previous in 0..=deepest_spine {
                let (function, argument) = if nest_argument {
                    (0, previous)
                } else {
                    (previous, 0)
                };
                replay.push_expression(Expression::Apply { function, argument });
            }
            let mut expand = |id: u32, mut expansion| {
                let fields = [JsonEntry {
                    key: "value".into(),
                    value: JsonValue::Number(id.to_string()),
                }];
                replay.expand_term(&fields, "value", &[], &mut expansion)
            };
            let body = || Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
            assert!(expand(deepest_spine, body()).is_ok());
            for error in [
                expand(deepest_spine + 1, body()).unwrap_err(),
                expand(deepest_spine, Expansion::theorem_type()).unwrap_err(),
            ] {
                assert_eq!(error, "Lean replay expression depth limit exceeded");
            }
        }
    }

    #[test]
    fn theorem_sharing_has_a_separate_bound_on_all_occurrences() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Bound(0));
        let last_fitting = MAX_UNSHARED_THEOREM_NODES.ilog2() - 1;
        for previous in 0..=last_fitting {
            replay.push_expression(Expression::Apply {
                function: previous,
                argument: previous,
            });
        }

        let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
        replay
            .expression(last_fitting, &[], &mut vec![99], MAX_DEPTH, &mut expansion)
            .unwrap();
        assert_eq!(
            MAX_UNSHARED_THEOREM_NODES - expansion.unshared_nodes,
            (1usize << (last_fitting + 1)) - 1,
        );
        assert!(expansion.term_visits <= 3 * last_fitting as usize + 1);

        let error = replay
            .expression(
                last_fitting + 1,
                &[],
                &mut vec![99],
                MAX_DEPTH,
                &mut Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES),
            )
            .unwrap_err();
        assert_eq!(
            error,
            "Lean replay expansion limit exceeded (expression occurrences)"
        );
        let mut explicit = Expansion::theorem_body(1_048_576);
        replay
            .expression(18, &[], &mut vec![99], MAX_DEPTH, &mut explicit)
            .unwrap();
        assert_eq!(1_048_576 - explicit.unshared_nodes, 524_287);
        assert_eq!(
            replay
                .expression(
                    20,
                    &[],
                    &mut vec![99],
                    MAX_DEPTH,
                    &mut Expansion::theorem_body(1_048_576),
                )
                .unwrap_err(),
            error
        );
    }

    #[test]
    fn wide_free_binders_preserve_live_bindings_across_shift_and_scope() {
        let mut replay = Replay::new(&[]);
        for expression in [
            Expression::Bound(176),
            Expression::Bound(0),
            Expression::Lambda(super::super::Binder {
                name: 0,
                ty: 1,
                body: 0,
                info: super::super::BinderInfo::Default,
            }),
            Expression::Bound(256),
        ] {
            replay.push_expression(expression);
        }
        let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
        expansion.wide_binders = Some(WideFreeBinderMemo::default());
        let mut binders = (0..180).collect::<Vec<_>>();
        assert!(matches!(
            replay.expansion_key(2, &binders, &mut expansion).unwrap(),
            Some(ExpansionKey::Imports(2, bindings)) if bindings == [179, 4]
        ));
        binders[8] = 999;
        assert!(matches!(
            replay.expansion_key(2, &binders, &mut expansion).unwrap(),
            Some(ExpansionKey::Imports(2, bindings)) if bindings == [179, 4]
        ));
        binders[4] = 1000;
        assert!(matches!(
            replay.expansion_key(2, &binders, &mut expansion).unwrap(),
            Some(ExpansionKey::Imports(2, bindings)) if bindings == [179, 1000]
        ));
        expansion.binder_scope = Some(42);
        assert!(matches!(
            replay.expansion_key(3, &binders, &mut expansion).unwrap(),
            Some(ExpansionKey::Scope(3, 42))
        ));
    }

    #[test]
    fn wide_import_shapes_encode_ordered_binding_positions_and_local_slots() {
        let mut replay = Replay::new(&[]);
        for position in [127, 128, 129, 0] {
            replay.push_expression(Expression::Bound(position));
        }
        replay.push_expression(Expression::Apply { function: 0, argument: 1 });
        replay.push_expression(Expression::Apply { function: 1, argument: 2 });
        replay.push_expression(Expression::Apply { function: 0, argument: 0 });
        replay.push_expression(Expression::Apply { function: 1, argument: 0 });
        let mut wide = WideFreeBinderMemo::default();
        let mut shapes = ImportShapes::default();
        let first = shapes.shape(&replay, 4, 16, Some(&mut wide)).unwrap();
        assert_eq!(shapes.shape(&replay, 5, 16, Some(&mut wide)), Some(first));
        assert_ne!(shapes.shape(&replay, 6, 16, Some(&mut wide)), Some(first));
        assert_ne!(shapes.shape(&replay, 7, 16, Some(&mut wide)), Some(first));

        let parent = [0, 1 << 63, 0, 0];
        let imports = [1, 0, 1, 0];
        assert_eq!(ImportShapes::exact_slots(parent, imports, true), Some((1 << 127) | 1));
        let overfull = [u64::MAX, u64::MAX, 1, 0];
        assert_eq!(ImportShapes::exact_slots(overfull, [0, 0, 1, 0], false), None);

        let mut expansion = Expansion::theorem_body_with_import_shapes(1_024);
        expansion.import_shapes.as_mut().unwrap().wide_slots = true;
        expansion.wide_binders = Some(WideFreeBinderMemo::default());
        let first_scope: Vec<_> = (0..130).collect();
        let second_scope: Vec<_> = (200..330).collect();
        let first_key = replay.expansion_key(4, &first_scope, &mut expansion).unwrap();
        let second_key = replay.expansion_key(4, &second_scope, &mut expansion).unwrap();
        assert!(matches!(
            (first_key, second_key),
            (Some(ExpansionKey::Shape(left, a)), Some(ExpansionKey::Shape(right, b)))
                if left == right && a == [2, 1] && b == [202, 201]
        ));
    }

    #[test]
    fn wide_free_binders_shift_exactly_and_stop_at_bounds() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        let bound_indices = [127u32, 128, 191, 192, 255, 256];
        for index in bound_indices {
            replay.push_expression(Expression::Bound(index));
        }
        for (position, _) in bound_indices.iter().enumerate() {
            replay.push_expression(Expression::Lambda(super::super::Binder {
                name: 0,
                ty: 0,
                body: position as u32 + 1,
                info: super::super::BinderInfo::Default,
            }));
        }
        let mut memo = WideFreeBinderMemo::default();
        for (position, index) in bound_indices[..5].iter().copied().enumerate() {
            let mut expected = [0; 4];
            expected[(index - 1) as usize / 64] = 1 << ((index - 1) % 64);
            assert_eq!(memo.exact(&replay, position as u32 + 7, 8), Some(expected));
        }
        assert_eq!(memo.exact(&replay, 12, 8), None);
        assert_eq!(WideFreeBinderMemo::default().exact(&replay, 7, 1), None);
        let mut at_capacity = WideFreeBinderMemo::with_limit(1);
        assert_eq!(at_capacity.exact(&replay, 7, 8), None);
        assert_eq!(at_capacity.masks.len(), 1);
        assert_eq!(at_capacity.exact(&replay, 0, 8), Some([0; 4]));
        let mut larger = WideFreeBinderMemo::with_limit(2);
        assert_eq!(larger.exact(&replay, 7, 8), Some([0, 1 << 62, 0, 0]));
    }

    #[test]
    fn atom_sharing_charges_both_occurrences_at_the_same_depth() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        replay.push_expression(Expression::Apply { function: 0, argument: 0 });
        let mut expansion = Expansion::theorem_body(MAX_UNSHARED_THEOREM_NODES);
        expansion.share_atoms = true;
        let term = replay.expression(1, &[], &mut vec![], MAX_THEOREM_BODY_DEPTH, &mut expansion)
            .unwrap();
        let Expr::Apply(function, argument) = term else {
            panic!("application");
        };
        assert!(Arc::ptr_eq(&function, &argument));
        assert_eq!(expansion.term_visits, 3);
        assert_eq!(MAX_THEOREM_BODY_MATERIALIZATIONS - expansion.term_nodes, 2);
        assert_eq!(MAX_UNSHARED_THEOREM_NODES - expansion.unshared_nodes, 3);
    }

    #[test]
    fn theorem_materialization_budget_allows_cached_visits() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        for previous in 0..7 {
            replay.push_expression(Expression::Apply {
                function: previous,
                argument: previous,
            });
        }
        let budget = || Expansion {
            term_nodes: 8,
            ..Expansion::theorem_body(255)
        };
        let mut expansion = budget();
        replay
            .expression(6, &[], &mut vec![], MAX_DEPTH, &mut expansion)
            .unwrap();
        assert_eq!(expansion.term_nodes, 0);
        assert_eq!(expansion.term_visits, 13);
        assert_eq!(255 - expansion.unshared_nodes, 127);

        assert_eq!(
            replay
                .expression(7, &[], &mut vec![], MAX_DEPTH, &mut budget())
                .unwrap_err(),
            "Lean replay expansion limit exceeded (term materializations)"
        );
    }

    #[test]
    fn declaration_type_expansion_shares_subterms_and_bounds_occurrences() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        for previous in 0..24 {
            replay.push_expression(Expression::Apply {
                function: previous,
                argument: previous,
            });
        }
        replay.push_expression(Expression::Apply {
            function: 24,
            argument: 0,
        });

        assert!(
            replay
                .expression(19, &[], &mut vec![], MAX_DEPTH, &mut Expansion::term())
                .is_err()
        );
        let mut expansion = Expansion::theorem_type();
        replay
            .expression(24, &[], &mut vec![], MAX_DEPTH, &mut expansion)
            .unwrap();
        assert_eq!(expansion.unshared_nodes, 1);
        assert!(MAX_EXPANDED_NODES - expansion.term_nodes < 100);

        let error = replay
            .expression(
                25,
                &[],
                &mut vec![],
                MAX_DEPTH,
                &mut Expansion::theorem_type(),
            )
            .unwrap_err();
        assert_eq!(
            error,
            "Lean replay expansion limit exceeded (expression occurrences)"
        );

        let mut definition = Expansion::definition_type();
        replay
            .expression(22, &[], &mut vec![], MAX_DEPTH, &mut definition)
            .unwrap();
        assert_eq!(definition.unshared_nodes, 1);
        assert!(MAX_DEFINITION_NODES - definition.term_nodes < 100);
        let error = replay
            .expression(
                23,
                &[],
                &mut vec![],
                MAX_DEPTH,
                &mut Expansion::definition_type(),
            )
            .unwrap_err();
        assert_eq!(
            error,
            "Lean replay expansion limit exceeded (expression occurrences)"
        );
    }

    #[test]
    fn transparent_body_expansion_bounds_occurrences() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        for previous in 0..24 {
            replay.push_expression(Expression::Apply {
                function: previous,
                argument: previous,
            });
        }
        let mut expand = |id, limit: &mut Expansion| {
            replay.expression(id, &[], &mut vec![], MAX_DEPTH, limit)
        };
        let mut body = Expansion::definition_body();
        expand(23, &mut body).unwrap();
        assert_eq!(body.unshared_nodes, MAX_UNSHARED_DEFINITION_BODY_NODES - ((1 << 24) - 1));
        assert_eq!(
            expand(24, &mut Expansion::definition_body()).unwrap_err(),
            "Lean replay expansion limit exceeded (expression occurrences)"
        );
    }

    #[test]
    fn compact_definition_retries_each_part_with_its_own_occurrence_bound() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        for previous in 0..28 {
            replay.push_expression(Expression::Apply {
                function: previous,
                argument: previous,
            });
        }
        let fields = |key: &str, root: usize| {
            [JsonEntry {
                key: key.into(),
                value: JsonValue::Number(root.to_string()),
            }]
        };
        for (part, key, root) in [
            (LeanDefinitionExpansionPart::Type, "type", 26),
            (LeanDefinitionExpansionPart::Body, "value", 27),
        ] {
            let (_, count) = replay.expand_definition_part(&fields(key, root), &[], part).unwrap();
            assert_eq!(count, (1 << (root + 1)) - 1);
            assert_eq!(
                replay.expand_definition_part(&fields(key, root + 1), &[], part).unwrap_err(),
                EXPRESSION_OCCURRENCE_LIMIT,
            );
        }
    }

    #[test]
    fn compact_definition_visit_retry_still_bounds_scoped_materializations() {
        let balanced = |replay: &mut Replay<'_>, mut roots: Vec<u32>| {
            while roots.len() > 1 {
                roots = roots
                    .chunks(2)
                    .map(|pair| {
                        let [left, right] = pair else {
                            return pair[0];
                        };
                        let id = replay.expressions.len() as u32;
                        replay.push_expression(Expression::Apply {
                            function: *left,
                            argument: *right,
                        });
                        id
                    })
                    .collect();
            }
            roots[0]
        };
        let fields = |root: u32| [JsonEntry {
            key: "value".into(),
            value: JsonValue::Number(root.to_string()),
        }];
        let part = LeanDefinitionExpansionPart::Body;
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        let root = balanced(&mut replay, vec![0; 16_384]);
        assert_eq!(
            replay.expand_term(&fields(root), "value", &[], &mut Expansion::definition_body())
                .unwrap_err(),
            TERM_VISIT_LIMIT,
        );
        let (_, occurrences) = replay
            .expand_definition_part(&fields(root), &[], part)
            .unwrap();
        assert_eq!(occurrences, 32_767);

        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        replay.push_expression(Expression::Bound(0));
        replay.push_expression(Expression::Apply { function: 1, argument: 0 });
        let roots = (3..5_003).collect::<Vec<_>>();
        for _ in &roots {
            replay.push_expression(Expression::Lambda(super::super::Binder {
                name: 0,
                ty: 0,
                body: 2,
                info: super::super::BinderInfo::Default,
            }));
        }
        let root = balanced(&mut replay, roots);
        let size = replay.raw_expression_size_bounded(root, MAX_DEFINITION_NODES).unwrap();
        assert!(size.distinct_nodes < MAX_DEFINITION_NODES);
        assert_eq!(
            replay.expand_definition_part(&fields(root), &[], part).unwrap_err(),
            TERM_MATERIALIZATION_LIMIT,
        );
    }

    #[test]
    fn canonical_builtin_paths_keep_name_components_distinct() {
        let mut replay = Replay::new(&[]);
        let names = [
            Name::String { prefix: 0, text: "Nat".into() },
            Name::String { prefix: 1, text: "pred".into() },
            Name::String { prefix: 0, text: "Nat.pred".into() },
            Name::String { prefix: 1, text: "7".into() },
            Name::Number { prefix: 1, digits: "7".into() },
        ];
        for (index, name) in names.into_iter().enumerate() {
            replay.consume(Record::Name(index as u32 + 1, name)).unwrap();
        }
        assert_eq!(replay.canonical_name_id("Nat.pred"), Some(2));
        assert_eq!(replay.canonical_name_id("Nat.7"), Some(5));
        assert_eq!(replay.canonical_name_id(r#""Nat.pred""#), None);
        assert_eq!(replay.canonical_name_id("Nat..pred"), None);
        assert_eq!(replay.canonical_name_id("Nat.succ"), None);
    }

    #[test]
    fn gap_scan_observes_the_implicit_nat_literal_dependency() {
        let mut replay = Replay::new(&[]);
        replay.consume(Record::Name(1, Name::String {
            prefix: 0,
            text: "Nat".into(),
        })).unwrap();
        let mut gaps = gaps::GapReplay::new(NonZeroUsize::MIN);
        gaps.origins.insert(1, gaps::GapOrigins::single(12));
        replay.gaps = Some(gaps);
        replay.push_expression(Expression::Natural("0".into()));
        let result = replay.expression(
            0, &[], &mut Vec::new(), MAX_DEPTH, &mut Expansion::term(),
        ).map(|_| ());
        let progress = replay.gaps.as_mut().unwrap().progress(13, "thm", &result, 0, Duration::ZERO);
        assert!(matches!(progress.outcome, LeanGapOutcome::Blocked { first_gap: 12, .. }));
    }

    #[test]
    fn inductive_type_import_visits_shared_application_graphs_once_per_scope() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        for previous in 0..16 {
            replay.push_expression(Expression::Apply {
                function: previous,
                argument: previous,
            });
        }
        for depth in [8u32, 12, 16] {
            let occurrences = (1 << (depth + 1)) - 1;
            let fields = [JsonEntry {
                key: "type".into(),
                value: JsonValue::Number(depth.to_string()),
            }];
            let mut expanded = Expansion {
                term_nodes: occurrences,
                universe_nodes: occurrences,
                unshared_nodes: occurrences,
                ..Expansion::term()
            };
            replay.expand_term(&fields, "type", &[], &mut expanded).unwrap();
            let mut shared = Expansion::inductive_term(occurrences);
            replay.expand_term(&fields, "type", &[], &mut shared).unwrap();
            assert_eq!(expanded.term_visits, occurrences);
            assert!(shared.term_visits <= 4 * (depth as usize + 1));
            assert_eq!(shared.unshared_nodes, 0);
        }
    }

    #[test]
    fn compact_inductive_type_retries_only_above_its_ordinary_limit() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        for previous in 0..17 {
            replay.push_expression(Expression::Apply {
                function: previous,
                argument: previous,
            });
        }
        replay.push_expression(Expression::Apply { function: 16, argument: 0 });
        replay.push_expression(Expression::Apply { function: 17, argument: 16 });
        replay.push_expression(Expression::Apply { function: 19, argument: 0 });
        let fields = |root: usize| {
            [JsonEntry {
                key: "type".into(),
                value: JsonValue::Number(root.to_string()),
            }]
        };
        let (_, count, limit) = replay
            .inductive_type(&fields(16), &[], MAX_UNSHARED_INDUCTIVE_NODES)
            .unwrap();
        assert_eq!((count, limit), (131_071, MAX_UNSHARED_INDUCTIVE_NODES));
        let (_, count, limit) = replay
            .inductive_type(&fields(18), &[], MAX_UNSHARED_INDUCTIVE_NODES)
            .unwrap();
        assert_eq!((count, limit), (131_073, MAX_COMPACT_INDUCTIVE_TYPE_NODES));
        let (_, count, limit) = replay
            .inductive_type(&fields(19), &[], MAX_UNSHARED_INDUCTIVE_NODES)
            .unwrap();
        assert_eq!((count, limit), (393_215, MAX_COMPACT_INDUCTIVE_TYPE_NODES));
        assert_eq!(
            replay.inductive_type(&fields(20), &[], MAX_UNSHARED_INDUCTIVE_NODES).unwrap_err(),
            EXPRESSION_OCCURRENCE_LIMIT,
        );
    }

    #[test]
    fn repeated_polymorphic_constants_share_each_universe_instance() {
        let mut replay = Replay::new(&[]);
        let level = Level::variable(universe(1));
        let ty = Expr::Sort(Sort::Lean(level));
        replay
            .declarations
            .insert(2, Declaration::new(vec![1], ty, None).unwrap());
        replay.levels.push(Some(ExportLevel::Succ(0)));
        for expression in [
            Expression::Constant {
                name: 2,
                levels: vec![0],
            },
            Expression::Constant {
                name: 2,
                levels: vec![1],
            },
        ] {
            replay.push_expression(expression);
        }
        let mut expansion = Expansion {
            term_nodes: 3,
            universe_nodes: 4,
            ..Expansion::term()
        };
        let mut instance = |id| {
            let Expr::Global(_, _, ty, _) = replay
                .expression(id, &[], &mut Vec::new(), MAX_DEPTH, &mut expansion)
                .unwrap()
            else {
                panic!("expected global reference")
            };
            ty
        };
        let zero = instance(0);
        assert!(Arc::ptr_eq(&zero, &instance(0)));
        assert!(!Arc::ptr_eq(&zero, &instance(1)));
        // The source terms and level records are still charged on every visit.
        assert_eq!(expansion.term_nodes, 0);
        assert_eq!(expansion.universe_nodes, 0);
    }

    #[test]
    fn shared_declarations_reuse_live_instances_and_recheck_universe_scope() {
        let mut replay = Replay::new(&[]);
        let ty = Expr::Sort(Sort::Lean(Level::variable(universe(1))));
        replay
            .declarations
            .insert(2, Declaration::new(vec![1], ty, None).unwrap());
        replay.levels.push(Some(ExportLevel::Param(3)));
        replay.push_expression(Expression::Constant {
            name: 2,
            levels: vec![1],
        });
        let mut expand = |parameters: &[u32]| {
            replay.expression(
                0,
                parameters,
                &mut vec![],
                MAX_DEPTH,
                &mut Expansion::theorem_type(),
            )
        };
        let Expr::Global(_, _, first, _) = expand(&[3]).unwrap() else {
            panic!("expected global reference");
        };
        let Expr::Global(_, _, next, _) = expand(&[3]).unwrap() else {
            panic!("expected global reference");
        };
        assert!(Arc::ptr_eq(&first, &next));
        assert_eq!(expand(&[]).unwrap_err(), "undeclared universe parameter ID 3");
        drop((first, next));
        assert!(replay.checked_instances.entries[&0].upgrade().is_none());
    }

    #[test]
    fn temporary_recursor_headers_do_not_enter_the_shared_instance_cache() {
        let mut replay = Replay::new(&[]);
        let ty = Expr::Sort(Sort::Lean(Level::variable(universe(1))));
        replay
            .declarations
            .insert(2, Declaration::new(vec![1], ty.clone(), None).unwrap());
        replay.push_expression(Expression::Constant {
            name: 2,
            levels: vec![0],
        });
        let header = replay
            .expression(0, &[], &mut vec![], MAX_DEPTH, &mut Expansion::term())
            .unwrap();
        replay.declarations.insert(
            2,
            Declaration::new(vec![1], ty.clone(), Some(ty)).unwrap(),
        );
        let published = replay
            .expression(
                0,
                &[],
                &mut vec![],
                MAX_DEPTH,
                &mut Expansion::theorem_type(),
            )
            .unwrap();
        assert!(matches!(header, Expr::Global(_, _, _, None)));
        assert!(matches!(published, Expr::Global(_, _, _, Some(_))));
    }

    #[test]
    fn stored_metadata_preserves_the_inner_expression_scope() {
        let mut replay = Replay::new(&[]);
        for expression in [
            Expression::Bound(0),
            Expression::Metadata {
                expression: 0,
                data: JsonValue::Object(Vec::new()),
            },
            Expression::Sort(0),
            Expression::Lambda(super::super::Binder {
                name: 0,
                ty: 2,
                body: 1,
                info: super::super::BinderInfo::Default,
            }),
        ] {
            replay.push_expression(expression);
        }
        assert_eq!(
            [0, 1, 2, 3].map(|id| replay.free_binders.get(id)),
            [1, 1, 0, 0],
        );
        let term = replay
            .expression(3, &[], &mut vec![], MAX_DEPTH, &mut Expansion::theorem_type())
            .unwrap();
        assert!(matches!(term, Expr::Lambda(id, _, body)
            if matches!(*body, Expr::Var(bound) if bound == id)));
    }

    #[test]
    fn shared_shape_charges_occurrences_and_preserves_the_first_limit() {
        let shared = (0..3).fold(Arc::new(Expr::Var(0)), |term, _| {
            Arc::new(Expr::Apply(term.clone(), term))
        });
        let term = Expr::Apply(
            shared.clone(),
            Arc::new(Expr::Apply(shared, Arc::new(Expr::Var(0)))),
        );
        let mut remaining = 33;
        let mut checker = ShapeCharge::default();
        assert_eq!(checker.term(&term, 6, &mut remaining), Ok(6));
        assert_eq!(remaining, 0);
        assert_eq!(checker.checked.len(), 3);

        for (depth, budget, expected) in [
            (6, 32, "Lean replay expansion limit exceeded"),
            (5, 20, "Lean replay expression depth limit exceeded"),
            (5, 19, "Lean replay expansion limit exceeded"),
        ] {
            let mut remaining = budget;
            let result = ShapeCharge::default().term(&term, depth, &mut remaining);
            assert_eq!(result.unwrap_err(), expected);
            assert_eq!(remaining, 0);
        }
    }

    #[test]
    fn packed_binder_masks_preserve_all_wide_bits() {
        let mut masks = BinderMasks::default();
        let values = [0, (1 << 63) - 1, 1 << 63, 13 | UNREPRESENTED_BINDER, 21];
        for mask in values {
            masks.push(mask);
        }
        assert_eq!(masks.wide.len(), 2);
        assert_eq!([0, 1, 2, 3, 4].map(|id| masks.get(id)), values);
    }
}
