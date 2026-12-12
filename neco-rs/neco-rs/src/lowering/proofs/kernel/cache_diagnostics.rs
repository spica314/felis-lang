//! Optional accounting for operations that did not reuse a judgment.
use super::{
    Expr, KernelContext,
    canonical_shape::{CanonicalJudgments, Judgment, Scan},
};
use std::{
    collections::{HashMap, VecDeque, hash_map::Entry},
    sync::{Arc, Weak},
};

const MIN_TRACKED_COST: usize = 128;
const MISS_HISTORY_CAPACITY: usize = 8192;
const CONVERSION_PATTERN_CAPACITY: usize = 8;
const HEAD_WORK_CAPACITY: usize = 8192;
const HEAD_WORK_SAMPLES: usize = 4;

/// Lookup, admission, and traversal activity for one substitution cache.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanSubstitutionAbsenceActivity {
    /// Queries for either a whole substitution or one shared child.
    pub lookups: usize,
    /// Queries that skipped the entire substitution using either cache.
    pub root_hits: usize,
    /// Queries resolved by a completed footprint after an exact-pair miss.
    pub footprint_hits: usize,
    /// Completed negative traversals entered in the table.
    pub admissions: usize,
    /// Admissions that displaced a different, still live key.
    pub live_displacements: usize,
    /// Whole substitutions that entered a traversal after the root lookup.
    pub traversals: usize,
    /// Outer substitution visitor calls, including any capture-aware restart.
    /// Separate footprint, free-variable, and freshening scans are excluded.
    pub traversal_visits: usize,
    /// Largest outer visitor count for one substitution.
    pub largest_traversal: usize,
    /// Traversals restarted after the first pass detected possible capture.
    pub capture_restarts: usize,
    /// Reused results in which the substitution changed the input term.
    pub changed_hits: usize,
    /// Completed changed substitutions entered in the table.
    pub changed_admissions: usize,
    /// Visitor calls measured when the reused results were constructed.
    pub changed_skipped_visits: usize,
}

impl LeanSubstitutionAbsenceActivity {
    pub(super) fn record_traversal(&mut self, visits: usize, restarted: bool) {
        self.traversals = self.traversals.saturating_add(1);
        self.traversal_visits = self.traversal_visits.saturating_add(visits);
        self.largest_traversal = self.largest_traversal.max(visits);
        self.capture_restarts = self.capture_restarts.saturating_add(usize::from(restarted));
    }

    fn add(&mut self, other: Self) {
        self.lookups = self.lookups.saturating_add(other.lookups);
        self.root_hits = self.root_hits.saturating_add(other.root_hits);
        self.footprint_hits = self.footprint_hits.saturating_add(other.footprint_hits);
        self.admissions = self.admissions.saturating_add(other.admissions);
        self.live_displacements = self.live_displacements.saturating_add(other.live_displacements);
        self.traversals = self.traversals.saturating_add(other.traversals);
        self.traversal_visits = self.traversal_visits.saturating_add(other.traversal_visits);
        self.largest_traversal = self.largest_traversal.max(other.largest_traversal);
        self.capture_restarts = self.capture_restarts.saturating_add(other.capture_restarts);
        self.changed_hits = self.changed_hits.saturating_add(other.changed_hits);
        self.changed_admissions = self.changed_admissions.saturating_add(other.changed_admissions);
        self.changed_skipped_visits =
            self.changed_skipped_visits.saturating_add(other.changed_skipped_visits);
    }
}

/// Reason a theorem checking attempt ended without accepting its proof.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum LeanCheckFailure {
    CheckingSteps,
    ConversionDepth,
    NormalizationDepth,
    Other,
}

impl LeanCheckFailure {
    pub(in crate::lowering::proofs) fn classify(error: &str) -> Self {
        match error {
            super::CHECKING_STEP_LIMIT => Self::CheckingSteps,
            super::CONVERSION_DEPTH_LIMIT => Self::ConversionDepth,
            super::WHNF_DEPTH_LIMIT => Self::NormalizationDepth,
            _ => Self::Other,
        }
    }
}

/// Cache activity during one Lean declaration record.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanReplayCacheStats {
    pub conversion: LeanCacheActivity,
    pub inference: LeanCacheActivity,
    pub checking: LeanCacheActivity,
    pub weak_head_normalization: LeanCacheActivity,
    pub normalization_storage: LeanNormalizationStorage,
    pub universe_specialization: LeanUniverseSpecializationStats,
    /// Reuses of an already specialized projection constructor telescope.
    pub projection_telescope_hits: usize,
    /// Successful projection telescope specializations computed from scratch.
    pub projection_telescope_instantiations: usize,
    /// Reuses of a cached template for a structure field type.
    pub projection_field_template_hits: usize,
    /// Preceding arguments omitted when instantiating those field types.
    pub projection_field_substitutions_skipped: usize,
    pub natural_comparisons: LeanNaturalComparisonStats,
    /// WHNF hits requiring the same retained local judgment scope.
    pub scoped_normalization_hits: usize,
    /// Normalization lookups after an application exposes an exact fixpoint head.
    pub fix_normalization_queries: usize,
    /// Completed recursive normalizations reused from that table.
    pub fix_normalization_hits: usize,
    /// Peak number of exact syntax nodes indexed in the recursive table.
    pub fix_normalization_shapes: usize,
    /// Peak number of retained recursive results.
    pub fix_normalization_entries: usize,
    /// The largest sampled repeat after a successful normalization of the
    /// same operands in the same local judgment scope, by exclusive steps.
    pub largest_normalization_repeat_after_success: Option<LeanRepeatedNormalization>,
    pub conversion_keys: LeanJudgmentKeyStats,
    pub checking_keys: LeanJudgmentKeyStats,
    pub shared_syntax: LeanSharedSyntaxStats,
    /// Independent canonical sample of checks blocked by checking memo capacity.
    pub checking_admission_sample: LeanCheckingAdmissionSample,
    /// Independent sample of successful checks inserted into the recent memo.
    pub recent_checking_admission_sample: LeanCheckingAdmissionSample,
    /// Shared expression and variable pairs that skipped a repeated substitution.
    pub substitution_absence_hits: usize,
    /// Shared beta bodies and subexpressions whose known absence skipped a walk.
    pub beta_substitution_absence_hits: usize,
    /// Negative substitution cache lookups while constructing application result types.
    pub substitution_absence_activity: LeanSubstitutionAbsenceActivity,
    /// Negative substitution cache lookups during beta reduction.
    pub beta_substitution_absence_activity: LeanSubstitutionAbsenceActivity,
    /// Inferences served by a numeral type checked for a symbolic index.
    pub certified_numeral_type_hits: usize,
    pub conversion_probes: LeanConversionProbes,
    /// Conversion calls that ran out of recursive depth.
    pub conversion_depth: LeanConversionDepthStats,
    /// Calls that exhausted recursive weak-head normalization depth.
    pub normalization_depth_exhaustions: usize,
    /// The last recursive weak-head depth exhaustion and its propagating callers.
    pub last_normalization_depth_trace: Option<LeanNormalizationDepthTrace>,
    /// A sampled call path from the last attempt that reached the checking step limit.
    pub last_checking_fuel_trace: Option<LeanCheckingFuelTrace>,
    /// Application comparisons that skipped a previously verified argument prefix.
    pub argument_prefix_hits: usize,
    /// Total verified argument comparisons skipped through those prefixes.
    pub arguments_reused: usize,
    /// Binder opening checks that reused the result for the local context.
    pub binder_context_cache_hits: usize,
    /// Binder opening checks that reused the result for an extended parent context.
    pub binder_parent_cache_hits: usize,
    /// Local types and definitions scanned during binder opening checks.
    pub binder_context_terms_scanned: usize,
    /// Logical steps charged to rechecking a proof with valued local definitions.
    pub proof_let_retry_steps: usize,
    /// Logical steps in the extended attempt using composed judgment keys.
    pub composed_proof_retry_steps: usize,
    /// Evaluator transitions for checked closed natural-number programs.
    pub natural_program_steps: usize,
    /// Previously evaluated closed calls reused during checking.
    pub natural_program_hits: usize,
    /// Structural recursion guards checked against a recursive body.
    pub structural_guard_checks: usize,
    /// Successful structural guards reused for the same body and binder.
    pub structural_guard_reuses: usize,
    /// Reused capture-avoiding fixpoint body substitutions.
    pub fix_substitution_hits: usize,
    /// Sum of first-observed lexical visit weights of the reused results.
    pub fix_substitution_skipped_visits: usize,
    /// Fixpoint substitutions admitted to the bounded cache.
    pub fix_substitution_admitted: usize,
    /// Completed fixpoint substitutions over the cache's syntax admission limit.
    pub fix_substitution_oversize: usize,
    /// Highest number of exact conversion judgments retained in one attempt.
    pub exact_conversion_entries: usize,
    pub exact_conversion: LeanExactConversionStats,
    /// Work attributed to input heads in the profiled declaration.
    pub head_work: LeanHeadWorkStats,
    /// Steps in observed conversion misses, excluding nested comparisons.
    pub conversion_miss_exclusive_steps: usize,
    /// Steps in repeated conversion misses whose keys remain in history,
    /// excluding nested comparisons.
    pub conversion_repeat_exclusive_steps: usize,
    /// Subset of repeated steps with a prior success for the same key.
    pub conversion_repeat_after_success_exclusive_steps: usize,
    /// Most expensive repeated conversion with a key in the diagnostics history.
    pub largest_conversion_repeat: Option<LeanRepeatedConversion>,
    /// Most expensive such conversion with an earlier success for the same key.
    pub largest_conversion_repeat_after_success: Option<LeanRepeatedConversion>,
    /// Distinct patterns with the largest cumulative recomputation cost.
    pub repeated_conversion_patterns:
        [Option<LeanRepeatedConversionPattern>; CONVERSION_PATTERN_CAPACITY],
    /// Distinct patterns ranked by repeated work outside nested comparisons.
    pub exclusive_repeated_conversion_patterns:
        [Option<LeanRepeatedConversionPattern>; CONVERSION_PATTERN_CAPACITY],
    attempts: usize,
}

/// Storage pressure in the ordinary weak-head normalization caches.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanNormalizationStorage {
    /// Peak entries and configured capacity of the application identity cache.
    pub application_entries: usize,
    pub application_capacity: usize,
    /// Application entries displaced to admit a new result.
    pub application_evictions: usize,
    /// Peak number of nodes in the shape index used for normalization.
    pub shape_nodes: usize,
    /// Whether that index reached its shape limit.
    pub shape_limit_reached: bool,
    /// Peak weak-head results keyed by a shape.
    pub shape_results: usize,
    /// Previously seen heads whose application could not be encoded at lookup.
    pub shape_lookup_rejections: usize,
    /// Previously seen heads for which lookup-only mode found no exact shape ID.
    pub shape_lookup_misses: usize,
}

impl LeanNormalizationStorage {
    fn add(&mut self, other: Self) {
        self.application_entries = self.application_entries.max(other.application_entries);
        self.application_capacity = self.application_capacity.max(other.application_capacity);
        self.application_evictions = self.application_evictions.saturating_add(other.application_evictions);
        self.shape_nodes = self.shape_nodes.max(other.shape_nodes);
        self.shape_limit_reached |= other.shape_limit_reached;
        self.shape_results = self.shape_results.max(other.shape_results);
        self.shape_lookup_rejections = self.shape_lookup_rejections.saturating_add(other.shape_lookup_rejections);
        self.shape_lookup_misses = self.shape_lookup_misses.saturating_add(other.shape_lookup_misses);
    }
}

/// Reuse of definite shared subexpression comparisons across syntax passes.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanSharedSyntaxStats {
    pub lookups: usize,
    pub hits: usize,
    /// Cached syntactic mismatches included in hits.
    pub mismatch_hits: usize,
    /// Largest number of retained pairs during one attempt.
    pub peak_entries: usize,
    /// Sweeps run after reaching the entry limit.
    pub reclaim_sweeps: usize,
    /// Pairs removed because at least one expression no longer had an owner.
    pub reclaimed_pairs: usize,
}

/// A weak-head normalization recomputed after an earlier successful
/// normalization remained in the bounded diagnostics history.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanRepeatedNormalization {
    pub steps: usize,
    /// Steps outside nested weak-head normalization cache misses.
    pub exclusive_steps: usize,
    pub first_success_steps: usize,
    pub local_bindings: usize,
    pub term: LeanConversionOperand,
    pub structurally_keyed: bool,
    pub succeeded: bool,
}

impl LeanRepeatedNormalization {
    fn rank(self) -> (usize, usize) {
        (self.exclusive_steps, self.steps)
    }

    fn retain_largest(dst: &mut Option<Self>, candidate: Self) {
        if dst.is_none_or(|prior| prior.rank() < candidate.rank()) {
            *dst = Some(candidate);
        }
    }
}

/// Exhausted conversion calls and their first operand sample in each route.
/// A caller may recover from an exhaustion and continue checking.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanConversionDepthStats {
    pub in_worklist: usize,
    pub outside_worklist: usize,
    pub first_in_worklist: Option<LeanConversionDepthSample>,
    pub first_outside_worklist: Option<LeanConversionDepthSample>,
    /// The last exhaustion outside the worklist and its propagating callers.
    pub last_outside_worklist_trace: Option<LeanConversionDepthTrace>,
}

/// Operands and local context size when a conversion call exhausted depth.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanConversionDepthSample {
    /// Checking steps spent so far in the current attempt.
    pub steps: usize,
    pub local_bindings: usize,
    pub operands: [LeanConversionOperand; 2],
}

/// Sparse samples from the callers through which a depth error propagated.
/// Other probes can still recover from the error.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanConversionDepthTrace {
    pub leaf: LeanConversionDepthSample,
    pub propagated_calls: usize,
    /// Entry i describes the caller 2^i frames above the exhausted call.
    pub callers: [Option<LeanConversionDepthSample>; 9],
}

impl LeanConversionDepthSample {
    fn of(steps: usize, context: &KernelContext, operands: [&Expr; 2]) -> Self {
        Self {
            steps,
            local_bindings: context.len(),
            operands: operands.map(LeanConversionOperand::of),
        }
    }
}

impl LeanConversionDepthStats {
    fn record(
        &mut self,
        in_worklist: bool,
        steps: usize,
        context: &KernelContext,
        operands: [&Expr; 2],
    ) {
        if in_worklist {
            self.in_worklist = self.in_worklist.saturating_add(1);
            self.first_in_worklist
                .get_or_insert_with(|| LeanConversionDepthSample::of(steps, context, operands));
        } else {
            self.outside_worklist = self.outside_worklist.saturating_add(1);
            let leaf = LeanConversionDepthSample::of(steps, context, operands);
            self.first_outside_worklist.get_or_insert(leaf);
            self.last_outside_worklist_trace = Some(LeanConversionDepthTrace {
                leaf,
                propagated_calls: 0,
                callers: [None; 9],
            });
        }
    }

    fn add(&mut self, other: Self) {
        self.in_worklist = self.in_worklist.saturating_add(other.in_worklist);
        self.outside_worklist = self.outside_worklist.saturating_add(other.outside_worklist);
        self.first_in_worklist = self.first_in_worklist.or(other.first_in_worklist);
        self.first_outside_worklist = self.first_outside_worklist.or(other.first_outside_worklist);
        self.last_outside_worklist_trace =
            other.last_outside_worklist_trace.or(self.last_outside_worklist_trace);
    }
}

/// Sparse samples along an uninterrupted weak-head normalization depth error.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanNormalizationDepthTrace {
    pub steps: usize,
    pub leaf: LeanNormalizationDepthFrame,
    pub propagated_calls: usize,
    /// Count of each kind of call among the propagating frames.
    pub calls_by_kind: LeanNormalizationDepthCalls,
    /// Entry i describes the caller 2^i frames above the exhausted call.
    pub callers: [Option<LeanNormalizationDepthFrame>; 10],
}

/// The checking operation observed on return from a checking step limit.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum LeanCheckingFuelCall {
    Check,
    Infer,
    Compare,
    Normalize(LeanNormalizationCall),
}

/// Expression heads and context size at one sampled checking call.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanCheckingFuelFrame {
    pub call: LeanCheckingFuelCall,
    pub local_bindings: usize,
    pub operands: [Option<LeanConversionOperand>; 2],
}

/// A bounded call path sampled as a checking step error returns.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanCheckingFuelTrace {
    /// One-based index within the declaration's checking attempts.
    pub attempt: usize,
    /// Logical steps charged to the ordinary budget when the error was observed.
    pub steps: usize,
    pub checking_step_limit: usize,
    pub leaf: LeanCheckingFuelFrame,
    pub propagated_calls: usize,
    /// Entry i describes the recorded caller 2^i frames above the leaf.
    pub callers: [Option<LeanCheckingFuelFrame>; 9],
}

/// Why weak-head normalization was invoked at a sampled frame.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum LeanNormalizationCall {
    Other,
    ApplicationFunction,
    ProjectionReceiver,
    EliminatorMajor,
    EliminatorBranch,
    NaturalOperand,
    /// The binder is a kernel variable ID and the argument is zero-based.
    FixGuard { binder: u64, argument: usize },
    UnfoldedFix,
}

/// Counts of frames that propagated the same normalization depth error.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanNormalizationDepthCalls {
    pub other: usize,
    pub application_function: usize,
    pub projection_receiver: usize,
    pub eliminator_major: usize,
    pub eliminator_branch: usize,
    pub natural_operand: usize,
    pub fix_guard: usize,
    pub unfolded_fix: usize,
}

impl LeanNormalizationDepthCalls {
    fn record(&mut self, call: LeanNormalizationCall) {
        let count = match call {
            LeanNormalizationCall::Other => &mut self.other,
            LeanNormalizationCall::ApplicationFunction => &mut self.application_function,
            LeanNormalizationCall::ProjectionReceiver => &mut self.projection_receiver,
            LeanNormalizationCall::EliminatorMajor => &mut self.eliminator_major,
            LeanNormalizationCall::EliminatorBranch => &mut self.eliminator_branch,
            LeanNormalizationCall::NaturalOperand => &mut self.natural_operand,
            LeanNormalizationCall::FixGuard { .. } => &mut self.fix_guard,
            LeanNormalizationCall::UnfoldedFix => &mut self.unfolded_fix,
        };
        *count += 1;
    }
}

/// Expression and local context size at a sampled normalization call.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanNormalizationDepthFrame {
    pub call: LeanNormalizationCall,
    pub local_bindings: usize,
    pub term: LeanConversionOperand,
}

impl LeanNormalizationDepthFrame {
    fn of(context: &KernelContext, term: &Expr, call: LeanNormalizationCall) -> Self {
        Self {
            call,
            local_bindings: context.len(),
            term: LeanConversionOperand::of(term),
        }
    }
}

/// Stable signature sampling of successful checks when the composed checking
/// memo is at capacity. Separate from the raw operand miss history.
///
/// It observes all reached candidates for selected signatures (about one in
/// 32 for blocked admissions and one in 128 for recent insertions). Signature
/// frequencies can be uneven and collection is bounded per attempt. These
/// counts describe only the observed sample.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanCheckingAdmissionSample {
    pub sampled: usize,
    pub omitted_at_sampling_limit: usize,
    pub unknown_scope: usize,
    pub encoding_rejections: usize,
    pub encoding_visits: usize,
    pub encoded: usize,
    pub distinct_judgments: usize,
    /// Encoded events whose canonical key, weak scope identity and ordered
    /// original free variables were all already observed in this attempt.
    pub same_origin_repeats: usize,
    /// Inclusive work can count nested checking more than once.
    pub inclusive_same_origin_repeat_steps: usize,
    /// First observations of a new scope or original free-variable tuple
    /// for a canonical judgment already present in the sample.
    pub other_origins: usize,
    pub largest_same_origin_repeat: Option<LeanCheckingAdmissionRepeat>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanCheckingAdmissionRepeat {
    pub steps: usize,
    pub local_bindings: usize,
    pub term: LeanConversionOperand,
    pub expected_type: LeanConversionOperand,
}

impl LeanCheckingAdmissionSample {
    fn add(&mut self, other: Self) {
        self.sampled = self.sampled.saturating_add(other.sampled);
        self.omitted_at_sampling_limit = self.omitted_at_sampling_limit
            .saturating_add(other.omitted_at_sampling_limit);
        self.unknown_scope = self.unknown_scope.saturating_add(other.unknown_scope);
        self.encoding_rejections = self.encoding_rejections.saturating_add(other.encoding_rejections);
        self.encoding_visits = self.encoding_visits.saturating_add(other.encoding_visits);
        self.encoded = self.encoded.saturating_add(other.encoded);
        self.distinct_judgments = self.distinct_judgments.saturating_add(other.distinct_judgments);
        self.same_origin_repeats = self.same_origin_repeats.saturating_add(other.same_origin_repeats);
        self.inclusive_same_origin_repeat_steps = self.inclusive_same_origin_repeat_steps
            .saturating_add(other.inclusive_same_origin_repeat_steps);
        self.other_origins = self.other_origins.saturating_add(other.other_origins);
        if let Some(candidate) = other.largest_same_origin_repeat
            && self.largest_same_origin_repeat.is_none_or(|previous| previous.steps < candidate.steps)
        {
            self.largest_same_origin_repeat = Some(candidate);
        }
    }
}

#[derive(Hash, PartialEq, Eq)]
struct CheckingOriginKey {
    scope: Option<*const u8>,
    imports: Vec<u64>,
}

#[derive(Default)]
struct CheckingAdmissionShadow {
    // A separate encoder keeps discovery and its limits independent of
    // the table that can authorize checking reuse.
    canonical: CanonicalJudgments,
    seen: HashMap<Judgment, HashMap<CheckingOriginKey, Option<Weak<u8>>>>,
}

/// Recomputations of one equality while its key stayed in the
/// bounded diagnostic history. A key includes the operation, exact local
/// scope and either interned syntax or operand allocation identities.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanRepeatedConversionPattern {
    /// One-based kernel attempt within the declaration record.
    pub attempt: usize,
    /// Scope label within the attempt. Matching labels denote the same scope.
    /// A scope can receive a new label after its retained samples expire.
    pub scope: usize,
    /// History entry label within the attempt.
    pub pattern: usize,
    pub repeats: usize,
    pub successful_repeats: usize,
    pub repeats_after_success: usize,
    pub inclusive_steps_after_success: usize,
    /// Inclusive work. Steps in nested comparisons can count more than once.
    pub inclusive_steps: usize,
    /// Work performed outside nested conversions.
    pub exclusive_steps: usize,
    /// Exclusive work spent on repeats that followed a successful comparison.
    pub exclusive_steps_after_success: usize,
    pub largest_steps: usize,
    pub first_repeat_finished_at: usize,
    pub last_repeat_finished_at: usize,
    pub first_success_steps: Option<usize>,
    pub by_type: bool,
    pub structurally_keyed: bool,
    pub local_bindings: usize,
    pub operands: [LeanConversionOperand; 2],
}

#[derive(Clone, Copy)]
enum PatternCost {
    Inclusive,
    Exclusive,
}

impl PatternCost {
    fn steps(self, sample: &LeanRepeatedConversionPattern) -> usize {
        match self {
            Self::Inclusive => sample.inclusive_steps,
            Self::Exclusive => sample.exclusive_steps,
        }
    }

    fn rank(
        self,
        sample: &LeanRepeatedConversionPattern,
    ) -> (usize, std::cmp::Reverse<usize>, std::cmp::Reverse<usize>) {
        (
            self.steps(sample),
            std::cmp::Reverse(sample.attempt),
            std::cmp::Reverse(sample.pattern),
        )
    }
}

#[derive(Default)]
struct PatternProgress {
    repeats: usize,
    successful_repeats: usize,
    repeats_after_success: usize,
    inclusive_steps_after_success: usize,
    inclusive_steps: usize,
    exclusive_steps: usize,
    exclusive_steps_after_success: usize,
    largest_steps: usize,
    first_repeat_finished_at: usize,
}

struct RetainedPattern {
    sample: LeanRepeatedConversionPattern,
    // Keeps the scope identity unique without retaining local types or values.
    scope_identity: Weak<u8>,
}

/// Reuse and capacity pressure for successful comparisons of exact operands.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanExactConversionStats {
    /// Comparisons resolved by a lookup using the exact operands and scope.
    pub hits: usize,
    /// Successful comparisons retained under the exact operand key.
    pub admitted: usize,
    /// Otherwise eligible successful comparisons skipped at the entry limit.
    pub rejected_at_capacity: usize,
    /// Inclusive work spent on those successful comparisons.
    /// Nested work can contribute to more than one comparison.
    pub inclusive_rejected_steps: usize,
    pub largest_rejected_steps: usize,
    /// Overflow entries displaced by a more costly successful comparison.
    pub priority_evictions: usize,
}

impl LeanExactConversionStats {
    pub(super) fn record_admission(&mut self, steps: usize, admitted: bool) {
        if admitted {
            self.admitted += 1;
        } else {
            self.rejected_at_capacity += 1;
            self.inclusive_rejected_steps = self.inclusive_rejected_steps.saturating_add(steps);
            self.largest_rejected_steps = self.largest_rejected_steps.max(steps);
        }
    }

    fn add(&mut self, other: Self) {
        self.hits = self.hits.saturating_add(other.hits);
        self.priority_evictions = self
            .priority_evictions
            .saturating_add(other.priority_evictions);
        self.admitted = self.admitted.saturating_add(other.admitted);
        self.rejected_at_capacity = self
            .rejected_at_capacity
            .saturating_add(other.rejected_at_capacity);
        self.inclusive_rejected_steps = self
            .inclusive_rejected_steps
            .saturating_add(other.inclusive_rejected_steps);
        self.largest_rejected_steps = self
            .largest_rejected_steps
            .max(other.largest_rejected_steps);
    }
}

/// One repeated conversion observed within a declaration record.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanRepeatedConversion {
    /// Inclusive logical checking steps, including nested conversion work.
    pub steps: usize,
    /// Logical steps spent by the time this operation completes.
    /// The count starts at the beginning of the current kernel attempt.
    pub finished_at: usize,
    /// Exact conversion cache entries present at this completion.
    pub exact_entries: usize,
    pub previously_succeeded: bool,
    /// Inclusive cost of the first success still present in the bounded history.
    pub first_success_steps: Option<usize>,
    /// The history matched interned syntax instead of exact input allocations.
    pub structurally_keyed: bool,
    pub succeeded: bool,
    /// True for the comparison using proof irrelevance or a fieldless type.
    pub by_type: bool,
    pub local_bindings: usize,
    pub operands: [LeanConversionOperand; 2],
}

impl LeanRepeatedConversion {
    fn retain_largest(slot: &mut Option<Self>, candidate: Self) {
        if slot.is_none_or(|previous| candidate.steps > previous.steps) {
            *slot = Some(candidate);
        }
    }
}

/// Bounded description of one operand in a repeated conversion.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanConversionOperand {
    pub head: LeanConversionHead,
    pub arguments: usize,
    /// True when the application spine was still incomplete at the scan limit.
    pub truncated: bool,
}

impl LeanConversionOperand {
    fn of(mut term: &Expr) -> Self {
        const MAX_ARGUMENTS: usize = 384;
        let mut arguments = 0;
        while arguments < MAX_ARGUMENTS {
            let Expr::Apply(function, _) = term else {
                break;
            };
            term = function;
            arguments += 1;
        }
        let head = match term {
            Expr::Global(name, _, _, body) => LeanConversionHead::Global {
                name_id: name.strip_prefix("lean:").and_then(|id| id.parse().ok()),
                transparent: body.is_some(),
            },
            Expr::Var(_) => LeanConversionHead::Local,
            Expr::LeanProject(_, field, _) | Expr::Project(_, field) => {
                LeanConversionHead::Projection { field: *field }
            }
            Expr::Pi(..) => LeanConversionHead::Pi,
            Expr::Lambda(..) => LeanConversionHead::Lambda,
            Expr::Let(..) => LeanConversionHead::Let,
            Expr::Sort(_) => LeanConversionHead::Sort,
            _ => LeanConversionHead::Other,
        };
        Self {
            head,
            arguments,
            truncated: matches!(term, Expr::Apply(..)),
        }
    }
}

#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq, PartialOrd, Ord)]
#[non_exhaustive]
pub enum LeanConversionHead {
    /// IDs refer to the name table of the input export.
    Global {
        name_id: Option<u32>,
        transparent: bool,
    },
    Local,
    Projection {
        field: usize,
    },
    Pi,
    Lambda,
    Let,
    Sort,
    Other,
}

/// An operand head or head pair with concentrated checking work.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanHeadWorkSample {
    pub left: LeanConversionHead,
    pub right: Option<LeanConversionHead>,
    /// One-based kernel attempt within the declaration diagnostics.
    pub attempt: usize,
    pub calls: usize,
    pub steps: usize,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanHeadWorkSummary {
    /// Steps in calls large enough to attribute and whose key fit the table.
    pub tracked_steps: usize,
    /// Steps in eligible calls whose head pair did not fit the table.
    pub capacity_omitted_steps: usize,
    /// Steps in calls with fewer than eight steps.
    pub small_call_steps: usize,
    /// Largest per-attempt head totals across the declaration.
    pub samples: [Option<LeanHeadWorkSample>; HEAD_WORK_SAMPLES],
}

impl LeanHeadWorkSummary {
    fn retain(&mut self, sample: LeanHeadWorkSample) {
        let rank = |sample: &LeanHeadWorkSample| {
            (sample.steps, sample.calls, sample.left, sample.right)
        };
        let index = self.samples.partition_point(|previous| {
            previous.is_some_and(|previous| rank(&previous) >= rank(&sample))
        });
        if index < self.samples.len() {
            self.samples[index..].rotate_right(1);
            self.samples[index] = Some(sample);
        }
    }

    fn add(&mut self, other: Self, previous_attempts: usize) {
        self.tracked_steps = self.tracked_steps.saturating_add(other.tracked_steps);
        self.capacity_omitted_steps = self.capacity_omitted_steps.saturating_add(other.capacity_omitted_steps);
        self.small_call_steps = self.small_call_steps.saturating_add(other.small_call_steps);
        for mut sample in other.samples.into_iter().flatten() {
            sample.attempt += previous_attempts;
            self.retain(sample);
        }
    }
}

/// Attribution by operation. Normalization and conversion exclude their own
/// nested calls independently, so their reported steps can overlap.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanHeadWorkStats {
    pub normalization: LeanHeadWorkSummary,
    pub conversion: LeanHeadWorkSummary,
    pub conversion_by_type: LeanHeadWorkSummary,
    pub syntax_success: LeanHeadWorkSummary,
}

#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq)]
pub(super) enum HeadWorkKind {
    Normalization,
    Conversion,
    ConversionByType,
    SyntaxSuccess,
}

impl LeanHeadWorkStats {
    fn get_mut(&mut self, kind: HeadWorkKind) -> &mut LeanHeadWorkSummary {
        match kind {
            HeadWorkKind::Normalization => &mut self.normalization,
            HeadWorkKind::Conversion => &mut self.conversion,
            HeadWorkKind::ConversionByType => &mut self.conversion_by_type,
            HeadWorkKind::SyntaxSuccess => &mut self.syntax_success,
        }
    }

    fn add(&mut self, other: Self, previous_attempts: usize) {
        self.normalization.add(other.normalization, previous_attempts);
        self.conversion.add(other.conversion, previous_attempts);
        self.conversion_by_type.add(other.conversion_by_type, previous_attempts);
        self.syntax_success.add(other.syntax_success, previous_attempts);
    }
}

#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq)]
struct HeadWorkKey {
    kind: HeadWorkKind,
    left: LeanConversionHead,
    right: Option<LeanConversionHead>,
}

#[derive(Default)]
struct HeadWorkTotal {
    calls: usize,
    steps: usize,
}

/// Activity for one group of judgment caches.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanCacheActivity {
    /// Operations resolved by a cache lookup, including interned term identity.
    pub hits: usize,
    /// Subset of hits that matched structurally interned operands.
    pub structural_hits: usize,
    /// Cache-eligible operations that proceeded to compute a result.
    pub misses: usize,
    /// Steps spent inside those misses, including failed attempts and nested work.
    /// The same step can contribute to several misses.
    pub inclusive_miss_steps: usize,
    /// Misses of at least 128 steps with an available scoped operand key.
    pub keyed_misses: usize,
    /// Misses of at least 128 steps with no stable local scope identity.
    pub expensive_misses_without_scope: usize,
    /// Inclusive cost of the expensive misses counted by [Self::expensive_misses_without_scope].
    /// Nested work may contribute to more than one miss.
    pub inclusive_miss_steps_without_scope: usize,
    /// Misses of at least 128 steps with a scope but no reusable operand key.
    pub expensive_misses_without_operands: usize,
    /// Inclusive cost of the expensive misses counted by [Self::expensive_misses_without_operands].
    /// Nested work may contribute to more than one miss.
    pub inclusive_miss_steps_without_operands: usize,
    /// Scoped keys of this operation group dropped from the shared diagnostics history.
    pub history_evictions: usize,
    /// Evicted history entries that recorded at least one successful computation.
    pub successful_history_evictions: usize,
    /// Keyed misses whose key was already present in the bounded diagnostics history.
    pub repeated_misses: usize,
    /// Inclusive cost of the repeated computations.
    pub inclusive_repeated_miss_steps: usize,
    /// Repeated misses that produced a positive judgment or a normal form.
    pub successful_repeats: usize,
    /// Inclusive cost of the successful repeats.
    pub inclusive_successful_repeat_steps: usize,
    /// Recomputed operations with an earlier success in the bounded history.
    pub misses_after_success: usize,
    /// Inclusive cost of recomputing operations with an earlier success.
    pub inclusive_miss_steps_after_success: usize,
    /// Largest inclusive cost of one such recomputation.
    pub largest_miss_after_success: usize,
}

impl LeanCacheActivity {
    fn add(&mut self, other: Self) {
        self.hits = self.hits.saturating_add(other.hits);
        self.structural_hits = self.structural_hits.saturating_add(other.structural_hits);
        self.misses = self.misses.saturating_add(other.misses);
        self.keyed_misses = self.keyed_misses.saturating_add(other.keyed_misses);
        self.expensive_misses_without_scope = self
            .expensive_misses_without_scope
            .saturating_add(other.expensive_misses_without_scope);
        self.inclusive_miss_steps_without_scope = self
            .inclusive_miss_steps_without_scope
            .saturating_add(other.inclusive_miss_steps_without_scope);
        self.expensive_misses_without_operands = self
            .expensive_misses_without_operands
            .saturating_add(other.expensive_misses_without_operands);
        self.inclusive_miss_steps_without_operands = self
            .inclusive_miss_steps_without_operands
            .saturating_add(other.inclusive_miss_steps_without_operands);
        self.history_evictions = self.history_evictions.saturating_add(other.history_evictions);
        self.successful_history_evictions = self
            .successful_history_evictions
            .saturating_add(other.successful_history_evictions);
        self.successful_repeats = self
            .successful_repeats
            .saturating_add(other.successful_repeats);
        self.inclusive_successful_repeat_steps = self
            .inclusive_successful_repeat_steps
            .saturating_add(other.inclusive_successful_repeat_steps);
        self.repeated_misses = self.repeated_misses.saturating_add(other.repeated_misses);
        self.misses_after_success = self
            .misses_after_success
            .saturating_add(other.misses_after_success);
        self.inclusive_miss_steps_after_success = self
            .inclusive_miss_steps_after_success
            .saturating_add(other.inclusive_miss_steps_after_success);
        self.largest_miss_after_success = self
            .largest_miss_after_success
            .max(other.largest_miss_after_success);
        self.inclusive_repeated_miss_steps = self
            .inclusive_repeated_miss_steps
            .saturating_add(other.inclusive_repeated_miss_steps);
        self.inclusive_miss_steps = self
            .inclusive_miss_steps
            .saturating_add(other.inclusive_miss_steps);
    }
}

impl LeanReplayCacheStats {
    fn retain_pattern(&mut self, pattern: LeanRepeatedConversionPattern, cost: PatternCost) {
        let samples = match cost {
            PatternCost::Inclusive => &mut self.repeated_conversion_patterns,
            PatternCost::Exclusive => &mut self.exclusive_repeated_conversion_patterns,
        };
        // Keep samples in descending rank, with unused slots at the end.
        let index = samples.partition_point(|sample| {
            sample.is_some_and(|sample| cost.rank(&sample) >= cost.rank(&pattern))
        });
        if index < CONVERSION_PATTERN_CAPACITY {
            samples[index..].rotate_right(1);
            samples[index] = Some(pattern);
        }
    }

    pub(in crate::lowering::proofs) fn add(&mut self, other: Self) {
        let attempts = self.attempts;
        self.attempts += other.attempts;
        self.head_work.add(other.head_work, attempts);
        for (samples, cost) in [
            (other.repeated_conversion_patterns, PatternCost::Inclusive),
            (
                other.exclusive_repeated_conversion_patterns,
                PatternCost::Exclusive,
            ),
        ] {
            for mut pattern in samples.into_iter().flatten() {
                pattern.attempt += attempts;
                self.retain_pattern(pattern, cost);
            }
        }
        self.conversion.add(other.conversion);
        self.inference.add(other.inference);
        self.checking.add(other.checking);
        self.weak_head_normalization
            .add(other.weak_head_normalization);
        self.normalization_storage.add(other.normalization_storage);
        self.universe_specialization.add(other.universe_specialization);
        self.projection_telescope_hits = self.projection_telescope_hits
            .saturating_add(other.projection_telescope_hits);
        self.projection_telescope_instantiations = self.projection_telescope_instantiations
            .saturating_add(other.projection_telescope_instantiations);
        self.projection_field_template_hits = self.projection_field_template_hits
            .saturating_add(other.projection_field_template_hits);
        self.projection_field_substitutions_skipped = self.projection_field_substitutions_skipped
            .saturating_add(other.projection_field_substitutions_skipped);
        self.natural_comparisons.add(other.natural_comparisons);
        if other.last_checking_fuel_trace.is_some() {
            self.last_checking_fuel_trace = other.last_checking_fuel_trace;
        }
        self.scoped_normalization_hits = self.scoped_normalization_hits
            .saturating_add(other.scoped_normalization_hits);
        if let Some(sample) = other.largest_normalization_repeat_after_success {
            LeanRepeatedNormalization::retain_largest(
                &mut self.largest_normalization_repeat_after_success, sample,
            );
        }
        self.conversion_keys.add(other.conversion_keys);
        self.checking_keys.add(other.checking_keys);
        self.shared_syntax.lookups = self.shared_syntax.lookups.saturating_add(other.shared_syntax.lookups);
        self.shared_syntax.hits = self.shared_syntax.hits.saturating_add(other.shared_syntax.hits);
        self.shared_syntax.mismatch_hits = self
            .shared_syntax
            .mismatch_hits
            .saturating_add(other.shared_syntax.mismatch_hits);
        self.shared_syntax.peak_entries = self.shared_syntax.peak_entries.max(other.shared_syntax.peak_entries);
        self.shared_syntax.reclaim_sweeps = self
            .shared_syntax
            .reclaim_sweeps
            .saturating_add(other.shared_syntax.reclaim_sweeps);
        self.shared_syntax.reclaimed_pairs = self
            .shared_syntax
            .reclaimed_pairs
            .saturating_add(other.shared_syntax.reclaimed_pairs);
        self.checking_admission_sample.add(other.checking_admission_sample);
        self.recent_checking_admission_sample.add(other.recent_checking_admission_sample);
        self.substitution_absence_hits = self
            .substitution_absence_hits
            .saturating_add(other.substitution_absence_hits);
        self.beta_substitution_absence_hits = self
            .beta_substitution_absence_hits
            .saturating_add(other.beta_substitution_absence_hits);
        self.substitution_absence_activity.add(other.substitution_absence_activity);
        self.beta_substitution_absence_activity.add(other.beta_substitution_absence_activity);
        self.certified_numeral_type_hits = self
            .certified_numeral_type_hits
            .saturating_add(other.certified_numeral_type_hits);
        self.conversion_probes.add(other.conversion_probes);
        self.conversion_depth.add(other.conversion_depth);
        self.normalization_depth_exhaustions = self
            .normalization_depth_exhaustions
            .saturating_add(other.normalization_depth_exhaustions);
        self.last_normalization_depth_trace = other
            .last_normalization_depth_trace
            .or(self.last_normalization_depth_trace);
        self.fix_normalization_queries =
            self.fix_normalization_queries.saturating_add(other.fix_normalization_queries);
        self.fix_normalization_hits =
            self.fix_normalization_hits.saturating_add(other.fix_normalization_hits);
        self.fix_normalization_shapes =
            self.fix_normalization_shapes.max(other.fix_normalization_shapes);
        self.fix_normalization_entries =
            self.fix_normalization_entries.max(other.fix_normalization_entries);
        self.exact_conversion.add(other.exact_conversion);
        self.conversion_miss_exclusive_steps = self
            .conversion_miss_exclusive_steps
            .saturating_add(other.conversion_miss_exclusive_steps);
        self.conversion_repeat_exclusive_steps = self
            .conversion_repeat_exclusive_steps
            .saturating_add(other.conversion_repeat_exclusive_steps);
        self.conversion_repeat_after_success_exclusive_steps = self
            .conversion_repeat_after_success_exclusive_steps
            .saturating_add(other.conversion_repeat_after_success_exclusive_steps);
        self.argument_prefix_hits += other.argument_prefix_hits;
        self.arguments_reused += other.arguments_reused;
        self.binder_context_cache_hits = self
            .binder_context_cache_hits
            .saturating_add(other.binder_context_cache_hits);
        self.binder_parent_cache_hits = self
            .binder_parent_cache_hits
            .saturating_add(other.binder_parent_cache_hits);
        self.binder_context_terms_scanned = self
            .binder_context_terms_scanned
            .saturating_add(other.binder_context_terms_scanned);
        self.natural_program_steps = self.natural_program_steps.saturating_add(other.natural_program_steps);
        self.natural_program_hits = self.natural_program_hits.saturating_add(other.natural_program_hits);
        self.structural_guard_checks = self.structural_guard_checks.saturating_add(other.structural_guard_checks);
        self.structural_guard_reuses = self.structural_guard_reuses.saturating_add(other.structural_guard_reuses);
        self.fix_substitution_hits = self.fix_substitution_hits.saturating_add(other.fix_substitution_hits);
        self.fix_substitution_skipped_visits = self.fix_substitution_skipped_visits.saturating_add(other.fix_substitution_skipped_visits);
        self.fix_substitution_admitted = self.fix_substitution_admitted.saturating_add(other.fix_substitution_admitted);
        self.fix_substitution_oversize = self.fix_substitution_oversize.saturating_add(other.fix_substitution_oversize);
        self.exact_conversion_entries = self
            .exact_conversion_entries
            .max(other.exact_conversion_entries);
        self.proof_let_retry_steps = self
            .proof_let_retry_steps
            .saturating_add(other.proof_let_retry_steps);
        self.composed_proof_retry_steps = self
            .composed_proof_retry_steps
            .saturating_add(other.composed_proof_retry_steps);
        if let Some(sample) = other.largest_conversion_repeat {
            LeanRepeatedConversion::retain_largest(&mut self.largest_conversion_repeat, sample);
        }
        if let Some(sample) = other.largest_conversion_repeat_after_success {
            LeanRepeatedConversion::retain_largest(
                &mut self.largest_conversion_repeat_after_success,
                sample,
            );
        }
    }
}

/// Work done when resolving delayed universe substitutions.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanUniverseSpecializationStats {
    pub hits: usize,
    pub misses: usize,
    /// Lookups keyed by the exact instance allocation instead of its levels.
    pub identity_lookups: usize,
    /// Checking steps spent traversing templates on cache misses.
    pub instantiation_steps: usize,
    /// Instantiations stopped by an error or a resource limit.
    pub instantiation_failures: usize,
    pub peak_entries: usize,
    /// Peak sum of instantiation steps for the retained results.
    pub peak_cached_steps: usize,
}

impl LeanUniverseSpecializationStats {
    pub(super) fn observe_cache(&mut self, entries: usize, steps: usize) {
        self.peak_entries = self.peak_entries.max(entries);
        self.peak_cached_steps = self.peak_cached_steps.max(steps);
    }

    fn add(&mut self, other: Self) {
        self.hits = self.hits.saturating_add(other.hits);
        self.misses = self.misses.saturating_add(other.misses);
        self.identity_lookups = self.identity_lookups.saturating_add(other.identity_lookups);
        self.instantiation_steps = self.instantiation_steps.saturating_add(other.instantiation_steps);
        self.instantiation_failures = self.instantiation_failures.saturating_add(other.instantiation_failures);
        self.observe_cache(other.peak_entries, other.peak_cached_steps);
    }
}

/// Work done by extended probes for checked natural-number comparisons.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanNaturalComparisonStats {
    pub extended_probes: usize,
    pub completed_probes: usize,
    /// Extensions that started with the left operand already in numeral form.
    pub reused_left_operands: usize,
    /// Steps charged to the extensions, including operand normalization.
    pub extension_steps: usize,
}

impl LeanNaturalComparisonStats {
    pub(super) fn record_extension(&mut self, completed: bool, reused_left: bool, steps: usize) {
        self.extended_probes += 1;
        self.completed_probes += usize::from(completed);
        self.reused_left_operands += usize::from(reused_left);
        self.extension_steps += steps;
    }

    fn add(&mut self, other: Self) {
        self.extended_probes = self.extended_probes.saturating_add(other.extended_probes);
        self.completed_probes = self.completed_probes.saturating_add(other.completed_probes);
        self.reused_left_operands = self.reused_left_operands.saturating_add(other.reused_left_operands);
        self.extension_steps = self.extension_steps.saturating_add(other.extension_steps);
    }
}

/// Why a composed judgment could not be encoded within its supported syntax
/// and resource limits. Visit exhaustion is reported separately.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanComposedKeyRejections {
    pub depth: usize,
    pub fixpoints: usize,
    pub eliminations: usize,
    pub other_syntax: usize,
    pub imports: usize,
    pub capacity: usize,
    pub shape_nodes: usize,
    pub shape_slots: usize,
    pub fixpoint_shapes: usize,
    pub quotient_types: usize,
    pub local_dependency_graphs: usize,
    pub local_dependency_slots: usize,
    pub missing_local: usize,
}

impl LeanComposedKeyRejections {
    fn add(&mut self, other: Self) {
        self.depth = self.depth.saturating_add(other.depth);
        self.fixpoints = self.fixpoints.saturating_add(other.fixpoints);
        self.eliminations = self.eliminations.saturating_add(other.eliminations);
        self.other_syntax = self.other_syntax.saturating_add(other.other_syntax);
        self.imports = self.imports.saturating_add(other.imports);
        self.capacity = self.capacity.saturating_add(other.capacity);
        self.shape_nodes = self.shape_nodes.saturating_add(other.shape_nodes);
        self.shape_slots = self.shape_slots.saturating_add(other.shape_slots);
        self.fixpoint_shapes = self.fixpoint_shapes.saturating_add(other.fixpoint_shapes);
        self.quotient_types = self.quotient_types.saturating_add(other.quotient_types);
        self.local_dependency_graphs =
            self.local_dependency_graphs.saturating_add(other.local_dependency_graphs);
        self.local_dependency_slots =
            self.local_dependency_slots.saturating_add(other.local_dependency_slots);
        self.missing_local = self.missing_local.saturating_add(other.missing_local);
    }
}

/// Construction and reuse of keys that encode syntax and referenced local types.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanJudgmentKeyStats {
    pub attempts: usize,
    pub encoded: usize,
    /// Attempts that stopped at the syntax-visit limit.
    pub exhausted: usize,
    /// Syntax visits during key construction, separate from checking steps.
    pub visits: usize,
    /// Construction visits to the operands, before following local dependencies.
    pub operand_visits: usize,
    /// Attempts that ran out of visits in transitive local types or definitions.
    pub local_type_exhaustions: usize,
    /// Scans aborted because the same term exhausted an equal or larger allowance.
    pub reused_exhaustions: usize,
    /// Construction visits avoided by the cached exhaustion bounds.
    pub skipped_visits: usize,
    /// Lookups skipped because no stored key had the same syntax signature.
    pub filtered: usize,
    /// Stored keys compared directly against a conversion query.
    pub candidate_checks: usize,
    /// Syntax visits during direct comparison with stored keys.
    pub candidate_visits: usize,
    /// Composed scans that reused the shape and imports of an application.
    pub composed_application_hits: usize,
    /// Reuses of a function type or lambda with the same binder and children.
    pub composed_binder_hits: usize,
    /// Reused transitive local types and values for an unchanged scope.
    pub composed_dependency_hits: usize,
    /// Hits with a different known local scope identity or binding count
    /// from the context in which the stored judgment was proved.
    pub composed_hits_across_scopes: usize,
    /// Nodes in the composed shape table, shared by conversion and typing
    /// and reported with the conversion counters.
    pub composed_nodes: usize,
    /// Highest retained shape node count of any attempt.
    pub composed_peak_shape_nodes: usize,
    /// Capacity of that attempt's shape node table.
    pub composed_shape_node_limit_at_peak: usize,
    /// Peak number of explicit import slots retained by the shared shape table.
    pub composed_peak_shape_slots: usize,
    /// Capacity in the same attempt as the peak number of retained slots.
    pub composed_shape_slot_limit_at_peak: usize,
    /// Highest occupancy of the application shape memo across attempts.
    pub composed_peak_application_entries: usize,
    /// Application memo capacity in the attempt with that occupancy.
    pub composed_application_limit_at_peak: usize,
    /// Full sweeps to reclaim expired application identities.
    pub composed_application_memo_sweeps: usize,
    /// Highest retained entry count of this kind in a single check attempt.
    pub composed_entries: usize,
    /// Entry limit of the attempt with the most retained judgments.
    pub composed_entry_limit_at_peak: usize,
    /// Maximum final entry count of the recent checking memo across attempts.
    pub composed_recent_entries: usize,
    pub composed_recent_hits: usize,
    pub composed_recent_evictions: usize,
    /// Admission requests after the composed judgment memo reached a limit.
    pub composed_admission_limited: usize,
    pub composed_rejections: LeanComposedKeyRejections,
    pub hits: usize,
}

impl LeanJudgmentKeyStats {
    fn add(&mut self, other: Self) {
        self.attempts = self.attempts.saturating_add(other.attempts);
        self.encoded = self.encoded.saturating_add(other.encoded);
        self.exhausted = self.exhausted.saturating_add(other.exhausted);
        self.visits = self.visits.saturating_add(other.visits);
        self.operand_visits = self.operand_visits.saturating_add(other.operand_visits);
        self.local_type_exhaustions = self
            .local_type_exhaustions
            .saturating_add(other.local_type_exhaustions);
        self.reused_exhaustions = self.reused_exhaustions.saturating_add(other.reused_exhaustions);
        self.skipped_visits = self.skipped_visits.saturating_add(other.skipped_visits);
        self.filtered = self.filtered.saturating_add(other.filtered);
        self.candidate_checks = self.candidate_checks.saturating_add(other.candidate_checks);
        self.candidate_visits = self.candidate_visits.saturating_add(other.candidate_visits);
        self.composed_dependency_hits = self.composed_dependency_hits.saturating_add(other.composed_dependency_hits);
        self.composed_hits_across_scopes = self
            .composed_hits_across_scopes
            .saturating_add(other.composed_hits_across_scopes);
        self.composed_application_hits = self
            .composed_application_hits
            .saturating_add(other.composed_application_hits);
        self.composed_binder_hits = self
            .composed_binder_hits
            .saturating_add(other.composed_binder_hits);
        self.composed_nodes = self.composed_nodes.saturating_add(other.composed_nodes);
        (self.composed_peak_shape_nodes, self.composed_shape_node_limit_at_peak) =
            (self.composed_peak_shape_nodes, self.composed_shape_node_limit_at_peak)
                .max((other.composed_peak_shape_nodes, other.composed_shape_node_limit_at_peak));
        (self.composed_peak_shape_slots, self.composed_shape_slot_limit_at_peak) =
            (self.composed_peak_shape_slots, self.composed_shape_slot_limit_at_peak)
                .max((other.composed_peak_shape_slots, other.composed_shape_slot_limit_at_peak));
        (self.composed_peak_application_entries, self.composed_application_limit_at_peak) =
            (self.composed_peak_application_entries, self.composed_application_limit_at_peak)
                .max((other.composed_peak_application_entries, other.composed_application_limit_at_peak));
        self.composed_application_memo_sweeps = self
            .composed_application_memo_sweeps
            .saturating_add(other.composed_application_memo_sweeps);
        (self.composed_entries, self.composed_entry_limit_at_peak) =
            (self.composed_entries, self.composed_entry_limit_at_peak)
                .max((other.composed_entries, other.composed_entry_limit_at_peak));
        self.composed_recent_entries = self.composed_recent_entries.max(other.composed_recent_entries);
        self.composed_recent_hits = self.composed_recent_hits.saturating_add(other.composed_recent_hits);
        self.composed_recent_evictions = self
            .composed_recent_evictions
            .saturating_add(other.composed_recent_evictions);
        self.composed_admission_limited = self
            .composed_admission_limited
            .saturating_add(other.composed_admission_limited);
        self.composed_rejections.add(other.composed_rejections);
        self.hits = self.hits.saturating_add(other.hits);
    }
}

/// Probe outcomes and logical checking work. Inclusive costs contain the
/// work in nested probes. Exclusive costs assign each step to the innermost
/// recorded probe that spent it.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanConversionProbeStats {
    pub attempts: usize,
    pub successes: usize,
    pub inclusive_success_steps: usize,
    pub inclusive_inconclusive_steps: usize,
    pub exclusive_success_steps: usize,
    pub exclusive_inconclusive_steps: usize,
}

impl LeanConversionProbeStats {
    fn record(&mut self, steps: usize, exclusive: usize, success: bool) {
        self.attempts += 1;
        if success {
            self.successes += 1;
            self.inclusive_success_steps = self.inclusive_success_steps.saturating_add(steps);
            self.exclusive_success_steps = self.exclusive_success_steps.saturating_add(exclusive);
        } else {
            self.inclusive_inconclusive_steps =
                self.inclusive_inconclusive_steps.saturating_add(steps);
            self.exclusive_inconclusive_steps = self.exclusive_inconclusive_steps.saturating_add(exclusive);
        }
    }

    fn add(&mut self, other: Self) {
        self.attempts = self.attempts.saturating_add(other.attempts);
        self.successes = self.successes.saturating_add(other.successes);
        self.inclusive_success_steps = self
            .inclusive_success_steps
            .saturating_add(other.inclusive_success_steps);
        self.inclusive_inconclusive_steps = self
            .inclusive_inconclusive_steps
            .saturating_add(other.inclusive_inconclusive_steps);
        self.exclusive_success_steps = self.exclusive_success_steps
            .saturating_add(other.exclusive_success_steps);
        self.exclusive_inconclusive_steps = self.exclusive_inconclusive_steps
            .saturating_add(other.exclusive_inconclusive_steps);
    }
}

/// Activity of the specialized equality algorithms used during Lean replay.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct LeanConversionProbes {
    pub global_congruence: LeanConversionProbeStats,
    pub projections: LeanConversionProbeStats,
    /// Argument congruence for matching projections of the same checked recursor.
    pub projected_recursors: LeanConversionProbeStats,
    /// Attempts to align a recursive head with a projected natural operation.
    pub projected_natural_heads: LeanConversionProbeStats,
    pub aliases: LeanConversionProbeStats,
    pub priority_delta_successes: usize,
    pub deep_applications: LeanConversionProbeStats,
    /// Comparisons after one beta reduction on each operand.
    pub paired_beta: LeanConversionProbeStats,
    pub by_type: LeanConversionProbeStats,
    /// Speculative proof irrelevance between checked Lean theorem applications.
    pub known_proofs: LeanConversionProbeStats,
}

impl LeanConversionProbes {
    fn add(&mut self, other: Self) {
        self.global_congruence.add(other.global_congruence);
        self.projections.add(other.projections);
        self.projected_recursors.add(other.projected_recursors);
        self.projected_natural_heads.add(other.projected_natural_heads);
        self.aliases.add(other.aliases);
        self.priority_delta_successes += other.priority_delta_successes;
        self.deep_applications.add(other.deep_applications);
        self.paired_beta.add(other.paired_beta);
        self.by_type.add(other.by_type);
        self.known_proofs.add(other.known_proofs);
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum CacheKind {
    Conversion,
    ConversionByType,
    Checking,
    Inference,
    Normalization,
}

impl CacheKind {
    fn activity(self, stats: &mut LeanReplayCacheStats) -> &mut LeanCacheActivity {
        match self {
            Self::Conversion | Self::ConversionByType => &mut stats.conversion,
            Self::Checking => &mut stats.checking,
            Self::Inference => &mut stats.inference,
            Self::Normalization => &mut stats.weak_head_normalization,
        }
    }
}

pub(super) enum MissOperands<'a> {
    Shapes([u32; 2]),
    Application([&'a Arc<Expr>; 2]),
    Pair([&'a Arc<Expr>; 4]),
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum OperandKey {
    Shapes([u32; 2]),
    Application([*const Expr; 2]),
    Pair([*const Expr; 4]),
}

impl MissOperands<'_> {
    fn key(&self) -> OperandKey {
        match self {
            Self::Shapes(ids) => OperandKey::Shapes(*ids),
            Self::Application(terms) => OperandKey::Application(terms.map(Arc::as_ptr)),
            Self::Pair(terms) => OperandKey::Pair(terms.map(Arc::as_ptr)),
        }
    }

    fn history(
        self,
        id: usize,
        scope: &Arc<u8>,
        first_success_steps: Option<usize>,
    ) -> MissHistory {
        let operands: &[&Arc<Expr>] = match &self {
            Self::Shapes(_) => &[],
            Self::Application(terms) => terms,
            Self::Pair(terms) => terms,
        };
        // Keep allocation identities valid without extending the life of
        // any term or changing its strong count.
        MissHistory {
            id,
            first_success_steps,
            pattern: PatternProgress::default(),
            _scope: Arc::downgrade(scope),
            _operands: operands.iter().map(|term| Arc::downgrade(term)).collect(),
        }
    }
}

type MissKey = (CacheKind, *const u8, OperandKey);

struct MissHistory {
    id: usize,
    first_success_steps: Option<usize>,
    pattern: PatternProgress,
    _scope: Weak<u8>,
    _operands: Vec<Weak<Expr>>,
}

#[derive(Clone, Copy)]
pub(super) struct ConversionWork {
    pub(super) steps: usize,
    pub(super) exclusive_steps: usize,
    pub(super) finished_at: usize,
    pub(super) exact_entries: usize,
}

pub(super) enum MissOutcome {
    Unmatched,
    Repeated {
        key: MissKey,
        first_success_steps: Option<usize>,
        structurally_keyed: bool,
    },
}

pub(super) enum CheckingAdmission {
    Blocked,
    Recent,
}

#[derive(Default)]
pub(super) struct CacheTracker {
    head_work: HashMap<HeadWorkKey, HeadWorkTotal>,
    exclusive_conversion_probe_steps: usize,
    nested_normalization_miss_steps: usize,
    next_outside_depth_caller: Option<usize>,
    next_normalization_depth_caller: Option<usize>,
    pending_checking_fuel_trace: Option<LeanCheckingFuelTrace>,
    checking_admission_shadow: Option<Box<CheckingAdmissionShadow>>,
    recent_checking_admission_shadow: Option<Box<CheckingAdmissionShadow>>,
    pub(super) stats: LeanReplayCacheStats,
    misses: HashMap<MissKey, MissHistory>,
    miss_order: VecDeque<MissKey>,
    next_history_id: usize,
    next_scope_id: usize,
    patterns: Vec<RetainedPattern>,
    exclusive_patterns: Vec<RetainedPattern>,
}

impl CacheTracker {
    pub(super) fn record_head_work(
        &mut self,
        kind: HeadWorkKind,
        steps: usize,
        left: &Expr,
        right: Option<&Expr>,
    ) {
        let summary = self.stats.head_work.get_mut(kind);
        if steps < 8 {
            summary.small_call_steps = summary.small_call_steps.saturating_add(steps);
            return;
        }
        let key = HeadWorkKey {
            kind,
            left: LeanConversionOperand::of(left).head,
            right: right.map(|term| LeanConversionOperand::of(term).head),
        };
        let at_capacity = self.head_work.len() >= HEAD_WORK_CAPACITY;
        let total = match self.head_work.entry(key) {
            Entry::Occupied(entry) => entry.into_mut(),
            Entry::Vacant(entry) if !at_capacity => entry.insert(HeadWorkTotal::default()),
            Entry::Vacant(_) => {
                summary.capacity_omitted_steps = summary.capacity_omitted_steps.saturating_add(steps);
                return;
            }
        };
        total.steps = total.steps.saturating_add(steps);
        total.calls += 1;
        summary.tracked_steps = summary.tracked_steps.saturating_add(steps);
    }

    pub(super) fn checking_fuel_returned(
        &mut self,
        call: LeanCheckingFuelCall,
        steps: usize,
        checking_step_limit: usize,
        context: &KernelContext,
        operands: &[&Expr],
    ) {
        let frame = || {
            let mut heads = [None; 2];
            for (head, term) in heads.iter_mut().zip(operands) {
                *head = Some(LeanConversionOperand::of(term));
            }
            LeanCheckingFuelFrame {
                call,
                local_bindings: context.len(),
                operands: heads,
            }
        };
        if let Some(trace) = &mut self.pending_checking_fuel_trace
            && trace.steps == steps
            && trace.checking_step_limit == checking_step_limit
        {
            trace.propagated_calls += 1;
            if trace.propagated_calls.is_power_of_two()
                && let Some(sample) =
                    trace.callers.get_mut(trace.propagated_calls.trailing_zeros() as usize)
            {
                *sample = Some(frame());
            }
        } else {
            self.pending_checking_fuel_trace = Some(LeanCheckingFuelTrace {
                attempt: 0,
                steps,
                checking_step_limit,
                leaf: frame(),
                propagated_calls: 0,
                callers: [None; 9],
            });
        }
    }

    pub(super) fn finish_checking_attempt(&mut self, attempt: usize, exhausted: bool) {
        let trace = self.pending_checking_fuel_trace.take();
        if exhausted && let Some(mut trace) = trace {
            trace.attempt = attempt;
            self.stats.last_checking_fuel_trace = Some(trace);
        }
    }

    pub(super) fn conversion_probe_steps(&self) -> usize {
        self.exclusive_conversion_probe_steps
    }

    pub(super) fn conversion_probe_finished(
        &mut self,
        started: usize,
        select: impl FnOnce(&mut LeanConversionProbes) -> &mut LeanConversionProbeStats,
        steps: usize,
        success: bool,
    ) {
        let nested = self.exclusive_conversion_probe_steps - started;
        let exclusive = steps.saturating_sub(nested);
        self.exclusive_conversion_probe_steps =
            self.exclusive_conversion_probe_steps.saturating_add(exclusive);
        select(&mut self.stats.conversion_probes).record(steps, exclusive, success);
    }

    pub(super) fn begin_normalization_miss(&mut self) -> usize {
        std::mem::take(&mut self.nested_normalization_miss_steps)
    }

    pub(super) fn normalization_miss<'a>(
        &mut self,
        steps: usize,
        enclosing_nested_steps: usize,
        succeeded: bool,
        context: &KernelContext,
        term: &Expr,
        operands: impl FnOnce() -> Option<MissOperands<'a>>,
    ) {
        let exclusive_steps = steps.saturating_sub(self.nested_normalization_miss_steps);
        self.nested_normalization_miss_steps = enclosing_nested_steps.saturating_add(steps);
        self.record_head_work(HeadWorkKind::Normalization, exclusive_steps, term, None);
        let MissOutcome::Repeated {
            first_success_steps: Some(first_success_steps),
            structurally_keyed,
            ..
        } = self.miss(
            CacheKind::Normalization, steps, succeeded, context.judgment_scope.as_ref(), operands,
        ) else {
            return;
        };
        let retained = &mut self.stats.largest_normalization_repeat_after_success;
        if retained.is_none_or(|prior| prior.rank() < (exclusive_steps, steps)) {
            *retained = Some(LeanRepeatedNormalization {
                steps,
                exclusive_steps,
                first_success_steps,
                local_bindings: context.len(),
                term: LeanConversionOperand::of(term),
                structurally_keyed,
                succeeded,
            });
        }
    }

    pub(super) fn conversion_depth_exhausted(
        &mut self,
        in_worklist: bool,
        steps: usize,
        context: &KernelContext,
        operands: [&Expr; 2],
    ) {
        self.stats.conversion_depth.record(in_worklist, steps, context, operands);
        self.next_outside_depth_caller = (!in_worklist).then_some(1);
    }

    pub(super) fn conversion_depth_propagated(
        &mut self,
        depth: usize,
        steps: usize,
        context: &KernelContext,
        operands: [&Expr; 2],
    ) {
        if self.next_outside_depth_caller != Some(depth) {
            return;
        }
        let trace = self.stats.conversion_depth.last_outside_worklist_trace.as_mut()
            .expect("outside-worklist depth exhaustion");
        trace.propagated_calls = depth;
        self.next_outside_depth_caller = depth.checked_add(1);
        if depth.is_power_of_two()
            && let Some(sample) = trace.callers.get_mut(depth.trailing_zeros() as usize)
        {
            *sample = Some(LeanConversionDepthSample::of(steps, context, operands));
        }
    }

    pub(super) fn normalization_depth_exhausted(
        &mut self,
        steps: usize,
        context: &KernelContext,
        term: &Expr,
        call: LeanNormalizationCall,
    ) {
        self.stats.normalization_depth_exhaustions =
            self.stats.normalization_depth_exhaustions.saturating_add(1);
        self.stats.last_normalization_depth_trace = Some(LeanNormalizationDepthTrace {
            steps,
            leaf: LeanNormalizationDepthFrame::of(context, term, call),
            propagated_calls: 0,
            calls_by_kind: LeanNormalizationDepthCalls::default(),
            callers: [None; 10],
        });
        self.next_normalization_depth_caller = Some(1);
    }

    pub(super) fn normalization_depth_pending(&self, depth: usize) -> bool {
        self.next_normalization_depth_caller == Some(depth)
    }

    pub(super) fn normalization_depth_returned(
        &mut self,
        depth: usize,
        steps: usize,
        failed: bool,
        context: &KernelContext,
        term: &Expr,
        call: LeanNormalizationCall,
    ) {
        let trace = self.stats.last_normalization_depth_trace.as_mut()
            .expect("normalization depth exhaustion");
        if !failed || trace.steps != steps {
            self.next_normalization_depth_caller = None;
            return;
        }
        trace.propagated_calls = depth;
        trace.calls_by_kind.record(call);
        self.next_normalization_depth_caller = depth.checked_add(1);
        if depth.is_power_of_two()
            && let Some(sample) = trace.callers.get_mut(depth.trailing_zeros() as usize)
        {
            *sample = Some(LeanNormalizationDepthFrame::of(context, term, call));
        }
    }

    pub(super) fn sample_checking_admission(
        &mut self,
        admission: CheckingAdmission,
        signature: u64,
        term: &Expr,
        ty: &Expr,
        context: &KernelContext,
        steps: usize,
    ) {
        const MAX_SAMPLES: usize = 8192;
        const MAX_SHADOW_NODES: usize = 32_768;
        const MAX_VISITS: usize = 262_144;
        const MAX_VISITS_PER_SAMPLE: usize = 768;

        let signature_mask = match admission {
            CheckingAdmission::Blocked => 31,
            CheckingAdmission::Recent => 127,
        };
        if signature & signature_mask != 0 {
            return;
        }
        let (stats, shadow) = match admission {
            CheckingAdmission::Blocked => (
                &mut self.stats.checking_admission_sample,
                &mut self.checking_admission_shadow,
            ),
            CheckingAdmission::Recent => (
                &mut self.stats.recent_checking_admission_sample,
                &mut self.recent_checking_admission_shadow,
            ),
        };
        let shadow = shadow.get_or_insert_with(Box::default);
        let allowance = MAX_VISITS_PER_SAMPLE
            .min(MAX_VISITS.saturating_sub(stats.encoding_visits))
            .min(MAX_SHADOW_NODES.saturating_sub(shadow.canonical.shape_nodes().0));
        if stats.sampled == MAX_SAMPLES || allowance == 0 {
            stats.omitted_at_sampling_limit += 1;
            return;
        }

        stats.sampled += 1;
        let scope = context.judgment_scope.as_ref();
        if scope.is_none() && !context.is_empty() {
            stats.unknown_scope += 1;
            return;
        }

        let mut scan = Scan::new(allowance);
        let mut imports = Vec::new();
        let key = shadow.canonical.encode_with_imports(term, ty, context, &mut scan, &mut imports);
        stats.encoding_visits += allowance - scan.remaining;
        let Some(key) = key else {
            stats.encoding_rejections += 1;
            return;
        };

        stats.encoded += 1;
        let origins = shadow.seen.entry(key).or_default();
        let first = origins.is_empty();
        let origin = CheckingOriginKey {
            scope: scope.map(Arc::as_ptr),
            imports,
        };
        match origins.entry(origin) {
            Entry::Occupied(_) => {
                stats.same_origin_repeats += 1;
                stats.inclusive_same_origin_repeat_steps =
                    stats.inclusive_same_origin_repeat_steps.saturating_add(steps);
                if stats.largest_same_origin_repeat.is_none_or(|previous| previous.steps < steps) {
                    stats.largest_same_origin_repeat = Some(LeanCheckingAdmissionRepeat {
                        steps,
                        local_bindings: context.len(),
                        term: LeanConversionOperand::of(term),
                        expected_type: LeanConversionOperand::of(ty),
                    });
                }
            }
            Entry::Vacant(entry) => {
                entry.insert(scope.map(Arc::downgrade));
                stats.distinct_judgments += usize::from(first);
                stats.other_origins += usize::from(!first);
            }
        }
    }

    pub(super) fn snapshot(&self) -> LeanReplayCacheStats {
        let mut stats = self.stats;
        stats.attempts = 1;
        for (key, total) in &self.head_work {
            stats.head_work.get_mut(key.kind).retain(LeanHeadWorkSample {
                left: key.left,
                right: key.right,
                attempt: 1,
                calls: total.calls,
                steps: total.steps,
            });
        }
        for retained in &self.patterns {
            stats.retain_pattern(retained.sample, PatternCost::Inclusive);
        }
        for retained in &self.exclusive_patterns {
            stats.retain_pattern(retained.sample, PatternCost::Exclusive);
        }
        stats
    }

    fn sample_slot(
        patterns: &[RetainedPattern],
        id: usize,
        total: usize,
        cost: PatternCost,
    ) -> Option<usize> {
        if total == 0 {
            return None;
        }
        if let Some(index) = patterns.iter().position(|entry| entry.sample.pattern == id) {
            return Some(index);
        }
        if patterns.len() < CONVERSION_PATTERN_CAPACITY {
            return Some(patterns.len());
        }
        let (index, lowest) = patterns
            .iter()
            .enumerate()
            .min_by_key(|(_, entry)| cost.rank(&entry.sample))
            .expect("full conversion sample list");
        (total > cost.steps(&lowest.sample)).then_some(index)
    }

    fn record_pattern(
        &mut self,
        key: MissKey,
        work: ConversionWork,
        succeeded: bool,
        previously_succeeded: bool,
        describe: impl FnOnce() -> (usize, [LeanConversionOperand; 2]),
    ) {
        let ConversionWork {
            steps,
            exclusive_steps,
            finished_at,
            ..
        } = work;
        let history = self
            .misses
            .get_mut(&key)
            .expect("observed conversion history");
        let progress = &mut history.pattern;
        if progress.repeats == 0 {
            progress.first_repeat_finished_at = finished_at;
        }
        progress.repeats += 1;
        progress.successful_repeats += usize::from(succeeded);
        if previously_succeeded {
            progress.repeats_after_success += 1;
            progress.inclusive_steps_after_success =
                progress.inclusive_steps_after_success.saturating_add(steps);
            progress.exclusive_steps_after_success = progress
                .exclusive_steps_after_success
                .saturating_add(exclusive_steps);
        }
        progress.inclusive_steps = progress.inclusive_steps.saturating_add(steps);
        progress.exclusive_steps = progress.exclusive_steps.saturating_add(exclusive_steps);
        progress.largest_steps = progress.largest_steps.max(steps);
        let update = |sample: &mut LeanRepeatedConversionPattern| {
            sample.repeats = progress.repeats;
            sample.successful_repeats = progress.successful_repeats;
            sample.repeats_after_success = progress.repeats_after_success;
            sample.inclusive_steps_after_success = progress.inclusive_steps_after_success;
            sample.first_success_steps = history.first_success_steps;
            sample.inclusive_steps = progress.inclusive_steps;
            sample.exclusive_steps = progress.exclusive_steps;
            sample.exclusive_steps_after_success = progress.exclusive_steps_after_success;
            sample.largest_steps = progress.largest_steps;
            sample.last_repeat_finished_at = finished_at;
        };
        let inclusive = Self::sample_slot(
            &self.patterns,
            history.id,
            progress.inclusive_steps,
            PatternCost::Inclusive,
        );
        let exclusive = Self::sample_slot(
            &self.exclusive_patterns,
            history.id,
            progress.exclusive_steps,
            PatternCost::Exclusive,
        );
        if inclusive.is_none() && exclusive.is_none() {
            return;
        }
        let mut retained = self.patterns.iter().chain(&self.exclusive_patterns);
        let mut sample = if let Some(existing) = retained
            .clone()
            .find(|entry| entry.sample.pattern == history.id)
        {
            existing.sample
        } else {
            let scope = retained
                .find(|entry| entry.scope_identity.ptr_eq(&history._scope))
                .map(|entry| entry.sample.scope)
                .unwrap_or_else(|| {
                    self.next_scope_id += 1;
                    self.next_scope_id
                });
            let (local_bindings, operands) = describe();
            LeanRepeatedConversionPattern {
                attempt: 1,
                scope,
                pattern: history.id,
                repeats: 0,
                successful_repeats: 0,
                repeats_after_success: 0,
                inclusive_steps_after_success: 0,
                inclusive_steps: 0,
                exclusive_steps: 0,
                exclusive_steps_after_success: 0,
                largest_steps: 0,
                first_repeat_finished_at: progress.first_repeat_finished_at,
                last_repeat_finished_at: 0,
                first_success_steps: None,
                by_type: key.0 == CacheKind::ConversionByType,
                structurally_keyed: matches!(key.2, OperandKey::Shapes(_)),
                local_bindings,
                operands,
            }
        };
        update(&mut sample);
        for (patterns, index) in [
            (&mut self.patterns, inclusive),
            (&mut self.exclusive_patterns, exclusive),
        ] {
            if let Some(index) = index {
                let retained = RetainedPattern {
                    sample,
                    scope_identity: history._scope.clone(),
                };
                if index == patterns.len() {
                    patterns.push(retained);
                } else {
                    patterns[index] = retained;
                }
            }
        }
    }

    pub(super) fn hit(&mut self, kind: CacheKind, structural: bool) {
        let activity = kind.activity(&mut self.stats);
        activity.hits += 1;
        activity.structural_hits += usize::from(structural);
    }

    pub(super) fn miss<'a>(
        &mut self,
        kind: CacheKind,
        steps: usize,
        successful: bool,
        scope: Option<&Arc<u8>>,
        operands: impl FnOnce() -> Option<MissOperands<'a>>,
    ) -> MissOutcome {
        let activity = kind.activity(&mut self.stats);
        activity.misses += 1;
        activity.inclusive_miss_steps = activity.inclusive_miss_steps.saturating_add(steps);
        if steps < MIN_TRACKED_COST {
            return MissOutcome::Unmatched;
        }
        let Some(scope) = scope else {
            activity.expensive_misses_without_scope += 1;
            activity.inclusive_miss_steps_without_scope = activity
                .inclusive_miss_steps_without_scope
                .saturating_add(steps);
            return MissOutcome::Unmatched;
        };
        let Some(operands) = operands() else {
            activity.expensive_misses_without_operands += 1;
            activity.inclusive_miss_steps_without_operands = activity
                .inclusive_miss_steps_without_operands
                .saturating_add(steps);
            return MissOutcome::Unmatched;
        };
        let key = (kind, Arc::as_ptr(scope), operands.key());
        activity.keyed_misses += 1;
        if let Some(previous) = self.misses.get_mut(&key) {
            let first_success_steps = previous.first_success_steps;
            let previously_succeeded = first_success_steps.is_some();
            if previously_succeeded {
                activity.misses_after_success += 1;
                activity.inclusive_miss_steps_after_success = activity
                    .inclusive_miss_steps_after_success
                    .saturating_add(steps);
                activity.largest_miss_after_success =
                    activity.largest_miss_after_success.max(steps);
            }
            if successful {
                previous.first_success_steps.get_or_insert(steps);
            }
            activity.repeated_misses += 1;
            activity.inclusive_repeated_miss_steps =
                activity.inclusive_repeated_miss_steps.saturating_add(steps);
            if successful {
                activity.successful_repeats += 1;
                activity.inclusive_successful_repeat_steps = activity
                    .inclusive_successful_repeat_steps
                    .saturating_add(steps);
            }
            return MissOutcome::Repeated {
                key,
                first_success_steps,
                structurally_keyed: matches!(key.2, OperandKey::Shapes(_)),
            };
        }
        if self.misses.len() == MISS_HISTORY_CAPACITY {
            let oldest = self
                .miss_order
                .pop_front()
                .expect("full cache miss history");
            let evicted = self.misses.remove(&oldest).expect("queued miss history entry");
            let activity = oldest.0.activity(&mut self.stats);
            activity.history_evictions += 1;
            activity.successful_history_evictions +=
                usize::from(evicted.first_success_steps.is_some());
        }
        self.miss_order.push_back(key);
        self.next_history_id += 1;
        self.misses.insert(
            key,
            operands.history(self.next_history_id, scope, successful.then_some(steps)),
        );
        MissOutcome::Unmatched
    }

    pub(super) fn conversion_miss<'a>(
        &mut self,
        kind: CacheKind,
        work: ConversionWork,
        succeeded: bool,
        context: &KernelContext,
        terms: [&Expr; 2],
        operands: impl FnOnce() -> Option<MissOperands<'a>>,
    ) {
        let ConversionWork {
            steps,
            exclusive_steps,
            finished_at,
            exact_entries,
        } = work;
        let work_kind = if matches!(kind, CacheKind::ConversionByType) {
            HeadWorkKind::ConversionByType
        } else {
            HeadWorkKind::Conversion
        };
        self.record_head_work(work_kind, exclusive_steps, terms[0], Some(terms[1]));
        self.stats.conversion_miss_exclusive_steps = self
            .stats
            .conversion_miss_exclusive_steps
            .saturating_add(exclusive_steps);
        let MissOutcome::Repeated {
            key,
            first_success_steps,
            structurally_keyed,
        } = self.miss(
            kind,
            steps,
            succeeded,
            context.judgment_scope.as_ref(),
            operands,
        )
        else {
            return;
        };
        let previously_succeeded = first_success_steps.is_some();
        self.stats.conversion_repeat_exclusive_steps = self
            .stats
            .conversion_repeat_exclusive_steps
            .saturating_add(exclusive_steps);
        if previously_succeeded {
            self.stats.conversion_repeat_after_success_exclusive_steps = self
                .stats
                .conversion_repeat_after_success_exclusive_steps
                .saturating_add(exclusive_steps);
        }
        self.record_pattern(key, work, succeeded, previously_succeeded, || {
            (context.len(), terms.map(LeanConversionOperand::of))
        });
        if self
            .stats
            .largest_conversion_repeat
            .is_some_and(|sample| sample.steps >= steps)
            && (!previously_succeeded
                || self
                    .stats
                    .largest_conversion_repeat_after_success
                    .is_some_and(|sample| sample.steps >= steps))
        {
            return;
        }
        let sample = LeanRepeatedConversion {
            steps,
            finished_at,
            previously_succeeded,
            exact_entries,
            first_success_steps,
            structurally_keyed,
            succeeded,
            by_type: kind == CacheKind::ConversionByType,
            local_bindings: context.len(),
            operands: terms.map(LeanConversionOperand::of),
        };
        LeanRepeatedConversion::retain_largest(&mut self.stats.largest_conversion_repeat, sample);
        if previously_succeeded {
            LeanRepeatedConversion::retain_largest(
                &mut self.stats.largest_conversion_repeat_after_success,
                sample,
            );
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn head_work_attributes_cost_and_keeps_attempts_separate() {
        let mut first = CacheTracker::default();
        let left = Expr::Var(1);
        let right = |field| Expr::Project(Box::new(Expr::Var(2)), field);
        for field in 0..HEAD_WORK_CAPACITY {
            first.record_head_work(HeadWorkKind::Conversion, 8, &left, Some(&right(field)));
        }
        first.record_head_work(HeadWorkKind::Conversion, 9, &left, Some(&right(0)));
        first.record_head_work(HeadWorkKind::Conversion, 10, &left, Some(&right(HEAD_WORK_CAPACITY)));
        first.record_head_work(HeadWorkKind::Conversion, 7, &left, Some(&right(0)));

        let mut second = CacheTracker::default();
        second.record_head_work(HeadWorkKind::Conversion, 21, &left, Some(&right(0)));
        second.record_head_work(HeadWorkKind::SyntaxSuccess, 24, &left, Some(&right(0)));

        let mut stats = first.snapshot();
        stats.add(second.snapshot());
        let conversion = stats.head_work.conversion;
        assert_eq!(conversion.tracked_steps, HEAD_WORK_CAPACITY * 8 + 9 + 21);
        assert_eq!(conversion.capacity_omitted_steps, 10);
        assert_eq!(conversion.small_call_steps, 7);
        assert_eq!(
            [conversion.samples[0], conversion.samples[1]].map(|sample| {
                let sample = sample.unwrap();
                assert_eq!(sample.left, LeanConversionHead::Local);
                assert_eq!(sample.right, Some(LeanConversionHead::Projection { field: 0 }));
                (sample.attempt, sample.calls, sample.steps)
            }),
            [(2, 1, 21), (1, 2, 17)],
        );
        assert_eq!(stats.head_work.syntax_success.tracked_steps, 24);
        assert_eq!(stats.head_work.syntax_success.samples[0].unwrap().attempt, 2);
    }

    #[test]
    fn conversion_probe_cost_counts_nested_work_only_once() {
        let mut tracker = CacheTracker::default();
        let outer = tracker.conversion_probe_steps();
        let middle = tracker.conversion_probe_steps();
        let inner = tracker.conversion_probe_steps();
        tracker.conversion_probe_finished(inner, |probes| &mut probes.by_type, 30, true);
        tracker.conversion_probe_finished(
            middle, |probes| &mut probes.global_congruence, 80, false,
        );
        tracker.conversion_probe_finished(outer, |probes| &mut probes.paired_beta, 120, true);

        let probes = tracker.stats.conversion_probes;
        assert_eq!(probes.by_type.inclusive_success_steps, 30);
        assert_eq!(probes.by_type.exclusive_success_steps, 30);
        assert_eq!(probes.global_congruence.inclusive_inconclusive_steps, 80);
        assert_eq!(probes.global_congruence.exclusive_inconclusive_steps, 50);
        assert_eq!(probes.paired_beta.inclusive_success_steps, 120);
        assert_eq!(probes.paired_beta.exclusive_success_steps, 40);
        assert_eq!(tracker.conversion_probe_steps(), 120);
    }

    #[test]
    fn miss_history_evictions_are_counted_for_the_evicted_operation() {
        let mut tracker = CacheTracker::default();
        let scope = Arc::new(0);
        let miss = |tracker: &mut CacheTracker, kind, shape, success| {
            tracker.miss(kind, MIN_TRACKED_COST, success, Some(&scope), || {
                Some(MissOperands::Shapes([shape, 0]))
            })
        };
        miss(&mut tracker, CacheKind::Conversion, 0, true);
        miss(&mut tracker, CacheKind::Inference, 0, false);
        for shape in 0..(MISS_HISTORY_CAPACITY - 2) as u32 {
            miss(&mut tracker, CacheKind::Checking, shape, true);
        }
        assert_eq!(tracker.snapshot().conversion.history_evictions, 0);

        miss(&mut tracker, CacheKind::Normalization, 0, true);
        assert!(matches!(
            miss(&mut tracker, CacheKind::Conversion, 0, true),
            MissOutcome::Unmatched
        ));

        let mut stats = tracker.snapshot();
        assert_eq!(stats.conversion.history_evictions, 1);
        assert_eq!(stats.conversion.successful_history_evictions, 1);
        assert_eq!(stats.inference.history_evictions, 1);
        assert_eq!(stats.inference.successful_history_evictions, 0);
        assert_eq!(stats.weak_head_normalization.history_evictions, 0);
        stats.add(tracker.snapshot());
        assert_eq!(stats.conversion.history_evictions, 2);
        assert_eq!(stats.conversion.successful_history_evictions, 2);
    }

    #[test]
    fn normalization_sample_excludes_nested_misses_and_requires_the_same_scope() {
        use crate::lowering::proofs::kernel::{Sort, apply};
        let sort = Expr::Sort(Sort::Prop);
        let term = apply(sort.clone(), sort);
        let mut tracker = CacheTracker::default();
        let mut first = KernelContext::new();
        first.judgment_scope = Some(Arc::new(0));
        let mut other = KernelContext::new();
        other.judgment_scope = Some(Arc::new(0));
        let observe = |tracker: &mut CacheTracker, context, steps, child_steps| {
            let enclosing = tracker.begin_normalization_miss();
            if child_steps > 0 {
                let enclosing = tracker.begin_normalization_miss();
                tracker.normalization_miss(child_steps, enclosing, false, context, &term, || None);
            }
            tracker.normalization_miss(steps, enclosing, true, context, &term,
                || Some(MissOperands::Shapes([7, 0])));
        };
        observe(&mut tracker, &first, 200, 0);
        observe(&mut tracker, &other, 400, 0);
        assert!(tracker.snapshot().largest_normalization_repeat_after_success.is_none());
        observe(&mut tracker, &first, 300, 80);
        let sample = tracker.snapshot().largest_normalization_repeat_after_success.unwrap();
        assert_eq!((sample.steps, sample.exclusive_steps, sample.first_success_steps), (300, 220, 200));
    }

    #[test]
    fn checking_admission_samples_use_exact_scope_and_original_imports() {
        use crate::lowering::proofs::kernel::{Level, Sort, apply};
        let ty = Expr::Sort(Sort::Lean(Level::number(1)));
        let function = Expr::Global("f".into(), vec![], Arc::new(ty.clone()), None);
        let term = |id| apply(function.clone(), Expr::Var(id));
        let mut first = KernelContext::from([(1, ty.clone()), (2, ty.clone())]);
        let mut second = first.clone();
        let unknown = first.clone();
        first.judgment_scope = Some(Arc::new(0));
        second.judgment_scope = Some(Arc::new(0));

        let mut tracker = CacheTracker::default();
        tracker.sample_checking_admission(CheckingAdmission::Blocked, 1, &term(1), &ty, &first, 128);
        tracker.sample_checking_admission(CheckingAdmission::Blocked, 32, &term(1), &ty, &first, 128);
        tracker.sample_checking_admission(CheckingAdmission::Blocked, 32, &term(1), &ty, &first, 256);
        tracker.sample_checking_admission(CheckingAdmission::Blocked, 32, &term(2), &ty, &first, 512);
        tracker.sample_checking_admission(CheckingAdmission::Blocked, 32, &term(1), &ty, &second, 128);
        tracker.sample_checking_admission(CheckingAdmission::Blocked, 32, &term(1), &ty, &unknown, 128);

        let sample = tracker.snapshot().checking_admission_sample;
        assert_eq!(sample.sampled, 5);
        assert_eq!(sample.encoded, 4);
        assert_eq!(sample.distinct_judgments, 1);
        assert_eq!(sample.same_origin_repeats, 1);
        assert_eq!(sample.inclusive_same_origin_repeat_steps, 256);
        assert_eq!(sample.other_origins, 2);
        assert_eq!(sample.unknown_scope, 1);
        tracker.sample_checking_admission(CheckingAdmission::Recent, 128, &term(1), &ty, &first, 128);
        tracker.sample_checking_admission(CheckingAdmission::Recent, 128, &term(1), &ty, &first, 512);
        let mut another_let = first.clone();
        another_let.let_scope = 1;
        tracker.sample_checking_admission(CheckingAdmission::Recent, 128, &term(1), &ty, &another_let, 256);
        let snapshot = tracker.snapshot();
        assert_eq!(snapshot.checking_admission_sample, sample);
        assert_eq!(snapshot.recent_checking_admission_sample.sampled, 3);
        assert_eq!(snapshot.recent_checking_admission_sample.same_origin_repeats, 1);
        assert_eq!(snapshot.recent_checking_admission_sample.distinct_judgments, 2);
        assert_eq!(snapshot.recent_checking_admission_sample.other_origins, 0);
        assert_eq!(snapshot.recent_checking_admission_sample.inclusive_same_origin_repeat_steps, 512);
    }

    #[test]
    fn repeated_conversion_patterns_keep_scope_history_and_attempts_separate() {
        let mut tracker = CacheTracker::default();
        let mut first = KernelContext::new();
        first.judgment_scope = Some(Arc::new(0));
        let mut second = KernelContext::new();
        second.judgment_scope = Some(Arc::new(0));
        let term = Expr::Var(1);
        let mut record = |context: &KernelContext, key, steps, finished_at, succeeded| {
            tracker.conversion_miss(
                CacheKind::Conversion,
                ConversionWork {
                    steps,
                    exclusive_steps: if key == 1 { 1 } else { steps / 2 },
                    finished_at,
                    exact_entries: 2,
                },
                succeeded,
                context,
                [&term, &term],
                || Some(MissOperands::Shapes([0, key])),
            );
        };
        record(&first, 1, 300, 300, false);
        record(&first, 1, 600, 900, true);
        record(&first, 1, 450, 1350, false);
        record(&first, 2, 300, 1650, true);
        record(&first, 2, 800, 2450, true);
        record(&second, 1, 300, 2750, true);
        record(&second, 1, 700, 3450, true);
        let patterns = tracker.snapshot().repeated_conversion_patterns;
        let [Some(a), Some(b), Some(c), ..] = patterns else {
            panic!("expected three distinct patterns");
        };
        assert_eq!(a.scope, b.scope);
        assert_ne!(a.scope, c.scope);
        assert_ne!(a.pattern, b.pattern);
        assert_eq!(a.repeats, 2);
        assert_eq!(a.successful_repeats, 1);
        assert_eq!(a.inclusive_steps, 1050);
        assert_eq!(a.largest_steps, 600);
        assert_eq!(a.first_repeat_finished_at, 900);
        assert_eq!(a.last_repeat_finished_at, 1350);
        assert_eq!(a.first_success_steps, Some(600));
        assert_eq!(a.repeats_after_success, 1);
        assert_eq!(a.inclusive_steps_after_success, 450);
        assert_eq!(a.exclusive_steps, 2);
        assert_eq!(a.exclusive_steps_after_success, 1);

        let one = tracker.snapshot();
        let most_exclusive = one.exclusive_repeated_conversion_patterns[0].unwrap();
        assert_eq!(most_exclusive.pattern, b.pattern);
        assert_eq!(most_exclusive.scope, b.scope);
        assert_eq!(most_exclusive.exclusive_steps, 400);
        let mut merged = LeanReplayCacheStats::default();
        merged.add(one);
        merged.add(one);
        for patterns in [
            merged.repeated_conversion_patterns,
            merged.exclusive_repeated_conversion_patterns,
        ] {
            assert_eq!(
                patterns[..2]
                    .iter()
                    .flatten()
                    .map(|sample| sample.attempt)
                    .collect::<Vec<_>>(),
                [1, 2]
            );
        }
    }

    #[test]
    fn repeated_cache_misses_require_the_same_scope_and_operation() {
        let mut tracker = CacheTracker::default();
        let scope = Arc::new(0);
        let other_scope = Arc::new(0);
        let operands = || Some(MissOperands::Shapes([42, 57]));
        for (kind, scope, steps) in [
            (CacheKind::Conversion, Some(&scope), 512),
            (CacheKind::Conversion, Some(&scope), 600),
            (CacheKind::Conversion, Some(&other_scope), 800),
            (CacheKind::ConversionByType, Some(&scope), 900),
            (CacheKind::Conversion, None, 1000),
            (CacheKind::Conversion, Some(&scope), 12),
        ] {
            tracker.miss(kind, steps, steps != 600, scope, operands);
        }
        tracker.miss(CacheKind::Conversion, 1024, false, Some(&scope), || None);
        let activity = tracker.stats.conversion;
        assert_eq!(activity.misses, 7);
        assert_eq!(activity.keyed_misses, 4);
        assert_eq!(activity.expensive_misses_without_scope, 1);
        assert_eq!(activity.inclusive_miss_steps_without_scope, 1000);
        assert_eq!(activity.expensive_misses_without_operands, 1);
        assert_eq!(activity.inclusive_miss_steps_without_operands, 1024);
        assert_eq!(activity.repeated_misses, 1);
        assert_eq!(activity.inclusive_repeated_miss_steps, 600);
        assert_eq!(activity.successful_repeats, 0);
        assert_eq!(activity.misses_after_success, 1);
        assert_eq!(activity.inclusive_miss_steps_after_success, 600);

        tracker.miss(CacheKind::Conversion, 700, true, Some(&scope), operands);
        let activity = tracker.stats.conversion;
        assert_eq!(activity.successful_repeats, 1);
        assert_eq!(activity.inclusive_successful_repeat_steps, 700);
        assert_eq!(activity.inclusive_repeated_miss_steps, 1300);
        assert_eq!(activity.misses_after_success, 2);
        assert_eq!(activity.inclusive_miss_steps_after_success, 1300);
        assert_eq!(activity.largest_miss_after_success, 700);

        let mut combined = LeanCacheActivity::default();
        combined.add(activity);
        combined.add(activity);
        assert_eq!(combined.expensive_misses_without_scope, 2);
        assert_eq!(combined.expensive_misses_without_operands, 2);
        assert_eq!(combined.inclusive_miss_steps_without_scope, 2000);
        assert_eq!(combined.inclusive_miss_steps_without_operands, 2048);
    }

    #[test]
    fn largest_repeat_keeps_the_operand_signature_and_previous_result() {
        use std::sync::Arc;

        let mut tracker = CacheTracker::default();
        let mut context = KernelContext::new();
        context.judgment_scope = Some(Arc::new(0));
        let head = Expr::Global("lean:42".into(), Vec::new(), Arc::new(Expr::Var(7)), None);
        let left = Expr::Apply(Arc::new(head), Arc::new(Expr::Var(7)));
        let right = Expr::Var(7);
        let operands = || Some(MissOperands::Shapes([1, 2]));

        for (steps, succeeded) in [(200, false), (750, true), (530, false)] {
            tracker.conversion_miss(
                CacheKind::Conversion,
                ConversionWork {
                    steps,
                    exclusive_steps: steps / 2,
                    finished_at: 1000 + steps,
                    exact_entries: 7,
                },
                succeeded,
                &context,
                [&left, &right],
                operands,
            );
        }
        let highest = tracker.stats.largest_conversion_repeat.unwrap();
        let after_success = tracker
            .stats
            .largest_conversion_repeat_after_success
            .unwrap();
        assert_eq!(highest.steps, 750);
        assert_eq!(highest.finished_at, 1750);
        assert_eq!(highest.exact_entries, 7);
        assert!(!highest.previously_succeeded);
        assert_eq!(highest.first_success_steps, None);
        assert!(highest.structurally_keyed);
        assert!(highest.succeeded);
        assert_eq!(after_success.steps, 530);
        assert!(after_success.previously_succeeded);
        assert_eq!(after_success.first_success_steps, Some(750));
        assert!(!after_success.succeeded);
        assert_eq!(highest.operands[0].arguments, 1);
        assert_eq!(
            highest.operands[0].head,
            LeanConversionHead::Global {
                name_id: Some(42),
                transparent: false
            },
        );
        assert_eq!(highest.operands[1].head, LeanConversionHead::Local);
        assert_eq!(tracker.stats.conversion_miss_exclusive_steps, 740);
        assert_eq!(tracker.stats.conversion_repeat_exclusive_steps, 640);
        assert_eq!(
            tracker.stats.conversion_repeat_after_success_exclusive_steps,
            265
        );

        let mut collected = LeanReplayCacheStats::default();
        collected.add(tracker.stats);
        assert_eq!(collected.largest_conversion_repeat, Some(highest));
        assert_eq!(
            collected.largest_conversion_repeat_after_success,
            Some(after_success)
        );
        collected.add(tracker.stats);
        assert_eq!(collected.conversion_miss_exclusive_steps, 1480);
        assert_eq!(collected.conversion_repeat_exclusive_steps, 1280);
        assert_eq!(collected.conversion_repeat_after_success_exclusive_steps, 530);
    }

    #[test]
    fn retry_after_failure_is_counted_only_after_a_positive_result() {
        let mut tracker = CacheTracker::default();
        let scope = Arc::new(0);
        let operands = || Some(MissOperands::Shapes([1, 2]));

        tracker.miss(CacheKind::Conversion, 300, false, Some(&scope), operands);
        tracker.miss(CacheKind::Conversion, 500, true, Some(&scope), operands);
        let before = tracker.stats.conversion;
        assert_eq!(before.successful_repeats, 1);
        assert_eq!(before.misses_after_success, 0);

        tracker.miss(CacheKind::Conversion, 400, false, Some(&scope), operands);
        let after = tracker.stats.conversion;
        assert_eq!(after.successful_repeats, 1);
        assert_eq!(after.misses_after_success, 1);
        assert_eq!(after.inclusive_miss_steps_after_success, 400);
        assert_eq!(after.largest_miss_after_success, 400);
    }
}
