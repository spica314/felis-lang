//! Diagnostic replay with a separate environment for provisional theorem types.
use super::{
    Declaration, Expr, KResult, KernelContext, LeanAxiom, LeanCheckFailure,
    LeanDefinitionExpansionLimit, LeanReplayOptions, LeanTheoremCheckAttempt, LeanTheoremCheckMode,
    LeanTheoremReplayStats, Level, MAX_THEOREM_CHECK_ATTEMPTS, NonZeroUsize, ReadError, Record,
    Reader, Replay, Sort, array, global_name, object, replay_export, replay_records,
};
use std::{
    cell::{Cell, RefCell},
    collections::{BTreeSet, HashMap, HashSet},
    io::{self, BufRead},
    sync::{Arc, mpsc},
    thread,
    time::{Duration, Instant},
};

#[derive(Debug, PartialEq, Eq)]
pub enum LeanGapOutcome<'a> {
    Checked,
    Conditional {
        first_gap: usize,
    },
    Failed {
        message: &'a str,
        provisional_theorem: bool,
        conditional_on: Option<usize>,
    },
    Blocked {
        message: &'a str,
        first_gap: usize,
        provisional_theorem: bool,
    },
}

/// Checking work performed by a worker before the driver retried the theorem.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LeanGapWorkerCheckCost {
    pub checking_steps: usize,
    pub checking_elapsed: Duration,
}

/// Work spent independently checking the type before dispatching a theorem.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LeanGapTypePreparation {
    pub checking_steps: usize,
    pub checking_elapsed: Duration,
    pub staged: bool,
}

#[derive(Debug)]
pub struct LeanGapProgress<'a> {
    pub line: usize,
    pub kind: &'a str,
    pub names: &'a [String],
    pub checking_steps: usize,
    pub elapsed: Duration,
    pub outcome: LeanGapOutcome<'a>,
    /// Original gap lines reached through declarations with provisional dependencies.
    pub observed_conditional_gaps: &'a [usize],
    /// Original gap lines reached through declarations unavailable to replay.
    pub observed_blocking_gaps: &'a [usize],
    /// Additional observed origins fell outside the bounded lists.
    pub observed_gaps_truncated: bool,
    /// Detailed theorem expansion, collected without judgment-cache profiling.
    pub theorem: Option<LeanTheoremReplayStats>,
    pub definition_expansion_limit: Option<LeanDefinitionExpansionLimit>,
    /// Attempts to check a definition, opaque constant or theorem.
    /// A provisional theorem's separate type check is included in the total
    /// but is not an attempt to check its proof.
    pub checking_attempts: [Option<LeanTheoremCheckAttempt>; MAX_THEOREM_CHECK_ATTEMPTS],
    /// Separate sort check run when the failed proof attempt did not establish
    /// that the declared type is a proposition.
    pub provisional_type_check: Option<LeanTheoremCheckAttempt>,
    /// Extra work preceding an ordered retry, separate from the reported
    /// declaration's checking steps and attempts.
    pub worker_check_before_retry: Option<LeanGapWorkerCheckCost>,
    pub theorem_type_preparation: Option<LeanGapTypePreparation>,
}

/// Surveys declaration failures in source order. A failed theorem can supply
/// its independently checked proposition to later declarations. Failed
/// transparent definitions and inductives supply no declarations.
/// Dependencies reported here reflect references observed during replay.
/// Malformed stream records and errors reading the input or reporting a
/// result terminate the scan.
pub fn scan_export_gaps(
    input: impl BufRead,
    allowed_axioms: &[LeanAxiom],
    budget_multiplier: NonZeroUsize,
    mut report: impl FnMut(LeanGapProgress<'_>) -> io::Result<()>,
) -> Result<(), ReadError> {
    scan_gaps(input, allowed_axioms, budget_multiplier, None, |gap, _| report(gap))
}

/// Surveys declaration failures and collects kernel diagnostics for selected
/// raw declaration lines. The selector is called before each declaration.
/// Unselected declarations report no diagnostics. Profiling can add work
/// without changing the configured checking limits.
pub fn scan_export_gaps_with_diagnostics(
    input: impl BufRead,
    allowed_axioms: &[LeanAxiom],
    budget_multiplier: NonZeroUsize,
    mut profile_line: impl FnMut(usize) -> bool,
    report: impl FnMut(LeanGapProgress<'_>, Option<super::LeanReplayDiagnostics>) -> io::Result<()>,
) -> Result<(), ReadError> {
    scan_gaps(input, allowed_axioms, budget_multiplier, Some(&mut profile_line), report)
}

/// Surveys declaration failures while parsing and validating input records ahead
/// of the checker. Declaration checking and callbacks stay in source order.
/// Intended for files or other inputs that can be read independently of callbacks.
pub fn scan_export_gaps_with_pipelined_input(
    input: impl BufRead + Send,
    allowed_axioms: &[LeanAxiom],
    budget_multiplier: NonZeroUsize,
    mut profile_line: impl FnMut(usize) -> bool,
    mut report: impl FnMut(LeanGapProgress<'_>, Option<super::LeanReplayDiagnostics>) -> io::Result<()>,
) -> Result<(), ReadError> {
    let reader = Reader::new(input)?;
    thread::scope(|scope| {
        let receive = spawn_input_reader(scope, reader)?;
        replay_records(
            receive.into_iter().flatten(),
            allowed_axioms,
            LeanReplayOptions::default(),
            Some(&mut profile_line),
            Some(budget_multiplier),
            |_, diagnostics, gap| report_gap(&mut report, gap, diagnostics),
        )?;
        Ok(())
    })
}

pub(super) fn spawn_input_reader<'scope, 'env: 'scope, R: BufRead + Send + 'scope>(
    scope: &'scope thread::Scope<'scope, 'env>,
    mut reader: Reader<R>,
) -> Result<mpsc::Receiver<Vec<Result<Record, ReadError>>>, ReadError> {
    const BATCH_SIZE: usize = 512;
    let (send, receive) = mpsc::sync_channel(2);
    thread::Builder::new()
        .name("lean-export-reader".into())
        .spawn_scoped(scope, move || loop {
            let batch: Vec<_> = reader.by_ref().take(BATCH_SIZE).collect();
            let done = batch.len() < BATCH_SIZE;
            if batch.is_empty() || send.send(batch).is_err() || done {
                break;
            }
        })
        .map_err(|error| ReadError {
            line: 1,
            message: format!("could not start Lean export reader: {error}"),
        })?;
    Ok(receive)
}

fn scan_gaps(
    input: impl BufRead,
    allowed_axioms: &[LeanAxiom],
    budget_multiplier: NonZeroUsize,
    profile_line: Option<&mut dyn FnMut(usize) -> bool>,
    mut report: impl FnMut(LeanGapProgress<'_>, Option<super::LeanReplayDiagnostics>) -> io::Result<()>,
) -> Result<(), ReadError> {
    replay_export(
        input,
        allowed_axioms,
        LeanReplayOptions::default(),
        profile_line,
        Some(budget_multiplier),
        |_, diagnostics, gap| report_gap(&mut report, gap, diagnostics),
    )?;
    Ok(())
}

fn report_gap(
    report: &mut impl FnMut(LeanGapProgress<'_>, Option<super::LeanReplayDiagnostics>) -> io::Result<()>,
    gap: Option<LeanGapProgress<'_>>,
    diagnostics: Option<super::LeanReplayDiagnostics>,
) -> Result<(), ReadError> {
    let gap = gap.expect("gap survey progress");
    let line = gap.line;
    report(gap, diagnostics).map_err(|error| ReadError {
        line,
        message: format!("could not report Lean gap survey result: {error}"),
    })
}

#[derive(Clone, Default)]
pub(super) struct GapOrigins {
    lines: Vec<usize>,
    truncated: bool,
}

impl GapOrigins {
    // Keep the first origin stable and bound diagnostic memory for declarations
    // that transitively depend on many gaps.
    const LIMIT: usize = 32;

    pub(super) fn single(line: usize) -> Self {
        Self {
            lines: vec![line],
            truncated: false,
        }
    }

    fn first(&self) -> Option<usize> {
        self.lines.first().copied()
    }

    fn include(&mut self, other: &Self) {
        self.truncated |= other.truncated;
        for &line in &other.lines {
            if let Err(index) = self.lines.binary_search(&line) {
                if self.lines.len() == Self::LIMIT {
                    self.truncated = true;
                    if index == Self::LIMIT {
                        break;
                    }
                    self.lines.pop();
                }
                self.lines.insert(index, line);
            }
        }
    }

    fn clear(&mut self) {
        self.lines.clear();
        self.truncated = false;
    }
}

pub(super) struct GapObservations {
    conditional: GapOrigins,
    blocked: GapOrigins,
    staged_dependencies: BTreeSet<u32>,
}

impl GapObservations {
    pub(super) fn resolve_staged_dependencies(&mut self, replay: &Replay<'_>) -> bool {
        let gaps = replay.gaps.as_ref().expect("gap replay");
        for name in &self.staged_dependencies {
            if !replay.declarations.contains_key(name) {
                return false;
            }
            if let Some(origins) = gaps.origins.get(name) {
                self.conditional.include(origins);
            }
        }
        true
    }
}

pub(super) struct GapReplay {
    pub(super) budget_multiplier: NonZeroUsize,
    pub(super) origins: HashMap<u32, GapOrigins>,
    pub(super) staged_theorem_types: HashSet<u32>,
    pub(super) theorem_type_checked: Cell<bool>,
    pub(super) checking_attempts: [Option<LeanTheoremCheckAttempt>; MAX_THEOREM_CHECK_ATTEMPTS],
    candidate: Option<Declaration>,
    provisional_type_check: Option<LeanTheoremCheckAttempt>,
    type_origins: GapOrigins,
    conditional: RefCell<GapOrigins>,
    blocked: RefCell<GapOrigins>,
    staged_dependencies: RefCell<BTreeSet<u32>>,
    provisional: bool,
    names: Vec<String>,
}

impl GapReplay {
    pub(super) fn new(budget_multiplier: NonZeroUsize) -> Self {
        Self {
            budget_multiplier,
            origins: HashMap::new(),
            staged_theorem_types: HashSet::new(),
            theorem_type_checked: Cell::new(false),
            checking_attempts: [None; MAX_THEOREM_CHECK_ATTEMPTS],
            candidate: None,
            provisional_type_check: None,
            type_origins: GapOrigins::default(),
            conditional: RefCell::default(),
            blocked: RefCell::default(),
            staged_dependencies: RefCell::default(),
            provisional: false,
            names: Vec::new(),
        }
    }

    pub(super) fn reset_declaration(&mut self) {
        self.names.clear();
        self.conditional.get_mut().clear();
        self.blocked.get_mut().clear();
        self.staged_dependencies.get_mut().clear();
        self.theorem_type_checked.set(false);
        self.checking_attempts = [None; MAX_THEOREM_CHECK_ATTEMPTS];
        self.provisional_type_check = None;
        self.type_origins.clear();
        self.provisional = false;
        self.candidate = None;
    }

    pub(super) fn take_observations(&mut self) -> GapObservations {
        self.candidate = None;
        GapObservations {
            conditional: std::mem::take(self.conditional.get_mut()),
            blocked: std::mem::take(self.blocked.get_mut()),
            staged_dependencies: std::mem::take(self.staged_dependencies.get_mut()),
        }
    }

    pub(super) fn register_parallel_theorem(
        &mut self,
        name: u32,
        displayed_name: String,
        observed: GapObservations,
        attempts: [Option<LeanTheoremCheckAttempt>; MAX_THEOREM_CHECK_ATTEMPTS],
    ) {
        self.reset_declaration();
        if observed.conditional.first().is_some() {
            self.origins.insert(name, observed.conditional.clone());
        }
        *self.conditional.get_mut() = observed.conditional;
        *self.blocked.get_mut() = observed.blocked;
        self.names.push(displayed_name);
        self.checking_attempts = attempts;
    }

    pub(super) fn remember_theorem_type(&mut self, parameters: &[u32], ty: &Expr) {
        self.candidate = Some(Declaration {
            parameters: parameters.to_vec(),
            ty: Arc::new(ty.clone()),
            body: None,
        });
        self.type_origins.clone_from(self.conditional.get_mut());
    }

    pub(super) fn progress<'a>(
        &'a mut self,
        line: usize,
        kind: &'a str,
        result: &'a KResult<()>,
        checking_steps: usize,
        elapsed: Duration,
    ) -> LeanGapProgress<'a> {
        let conditional = self.conditional.get_mut();
        let blocked = self.blocked.get_mut();
        let outcome = match (result, blocked.first(), conditional.first()) {
            (Ok(()), _, Some(first_gap)) => LeanGapOutcome::Conditional { first_gap },
            (Ok(()), _, None) => LeanGapOutcome::Checked,
            (Err(message), Some(first_gap), _) => LeanGapOutcome::Blocked {
                message,
                first_gap,
                provisional_theorem: self.provisional,
            },
            (Err(message), None, conditional_on) => LeanGapOutcome::Failed {
                message,
                conditional_on,
                provisional_theorem: self.provisional,
            },
        };
        LeanGapProgress {
            line,
            kind,
            names: &self.names,
            checking_steps,
            elapsed,
            outcome,
            observed_conditional_gaps: &conditional.lines,
            observed_blocking_gaps: &blocked.lines,
            observed_gaps_truncated: conditional.truncated || blocked.truncated,
            theorem: None,
            definition_expansion_limit: None,
            checking_attempts: self.checking_attempts,
            provisional_type_check: self.provisional_type_check,
            worker_check_before_retry: None,
            theorem_type_preparation: None,
        }
    }
}

impl Replay<'_> {
    pub(super) fn observe_gap_reference(&self, name: u32) {
        let Some(gap) = &self.gaps else { return };
        if gap.staged_theorem_types.contains(&name) {
            gap.staged_dependencies.borrow_mut().insert(name);
        }
        if let Some(origins) = gap.origins.get(&name) {
            let slot = if self.declarations.contains_key(&name) {
                &gap.conditional
            } else {
                &gap.blocked
            };
            slot.borrow_mut().include(origins);
        }
    }

    fn check_provisional_theorem_type(&mut self, ty: &Expr) -> bool {
        const PROVISIONAL_TYPE_CHECKING_STEPS: usize = 16_000_000;
        let start = Instant::now();
        let mut kernel = self.kernel();
        // The type can contain the same shared dependent terms as an ordinary
        // theorem check. Use its occurrence count to select the same bounded
        // normalization and judgment caches.
        let occurrences = self
            .theorem_stats
            .as_ref()
            .map(|stats| stats.type_occurrences);
        kernel.configure_lean_declaration(occurrences, true);
        // A successful sort check lets the survey reach dependent records.
        // Give that independent check headroom even for a small type.
        kernel.extend_lean_checking_budget(PROVISIONAL_TYPE_CHECKING_STEPS);
        kernel.configure_lean_theorem_normalization(occurrences, ty);
        let checked = kernel.sort(ty, &mut KernelContext::new()).and_then(|sort| {
            if sort == Sort::Lean(Level::number(0)) {
                Ok(())
            } else {
                Err("Lean theorem must prove a proposition".into())
            }
        });
        let [conversion_memo_full, checking_memo_full] = kernel.full_lean_canonical_memos();
        let attempt = LeanTheoremCheckAttempt {
            mode: LeanTheoremCheckMode::ProvisionalTheoremType,
            checking_step_limit: kernel.checking_step_limit(),
            checking_steps: kernel.replay_checking_steps_used(),
            type_checking_steps: Some(kernel.replay_checking_steps_used()),
            conversion_memo_full,
            checking_memo_full,
            elapsed: start.elapsed(),
            failure: checked
                .as_ref()
                .err()
                .map(|error| LeanCheckFailure::classify(error)),
        };
        self.gaps.as_mut().unwrap().provisional_type_check = Some(attempt);
        checked.is_ok()
    }

    pub(super) fn consume_gap_record(&mut self, record: Record, line: usize) -> KResult<()> {
        let gap = self.gaps.as_mut().expect("gap replay");
        gap.reset_declaration();

        let Record::Declaration { kind, payload } = &record else {
            unreachable!("declaration worker only receives declarations");
        };
        let fields = object(payload)?;
        let grouped = kind == "inductive";
        let names = if grouped {
            let mut names = Vec::new();
            for key in ["types", "ctors", "recs"] {
                for item in array(fields, key)? {
                    names.push(self.name_id(object(item)?, "name")?);
                }
            }
            names
        } else {
            vec![self.name_id(fields, "name")?]
        };
        let displayed = names.iter().map(|&name| self.display_name(name)).collect();
        self.gaps.as_mut().unwrap().names = displayed;
        let mut distinct = BTreeSet::new();
        for &name in &names {
            self.require_fresh_name(name)?;
            if grouped && !distinct.insert(name) {
                return Err(format!(
                    "duplicate declaration name ID {name} within inductive group"
                ));
            }
        }

        let checked_before = self.checked.len();
        let result = self.consume(record);
        let gap = self.gaps.as_mut().unwrap();
        let candidate = gap.candidate.take();
        let mut origins = if result.is_ok() {
            gap.conditional.get_mut().clone()
        } else if gap.blocked.get_mut().first().is_some() {
            gap.blocked.get_mut().clone()
        } else {
            GapOrigins::single(line)
        };
        if result.is_err() {
            if grouped {
                let mut published = false;
                for name in &names {
                    published |= self.declarations.remove(name).is_some();
                }
                self.checked.truncate(checked_before);
                if published {
                    self.checked_instances = Default::default();
                    self.specialized_universes = Arc::default();
                }
            }
            if let Some(candidate) = candidate {
                let type_checked = gap.theorem_type_checked.get()
                    || self.check_provisional_theorem_type(&candidate.ty);
                if type_checked {
                    self.declarations.insert(names[0], candidate);
                    // A diagnostic assumption with a checked proposition
                    // can use proof irrelevance. The conversion heuristic
                    // still checks its applications before comparing types.
                    Arc::make_mut(&mut self.checked_theorems).insert(global_name(names[0]));
                    let gap = self.gaps.as_mut().unwrap();
                    gap.provisional = true;
                }
            }
        }
        let gap = self.gaps.as_mut().unwrap();
        if gap.provisional {
            origins.include(&gap.type_origins);
        }
        if origins.first().is_some() {
            gap.origins
                .extend(names.into_iter().map(|name| (name, origins.clone())));
        }
        result
    }
}


#[cfg(test)]
mod tests {
    use super::GapOrigins;

    #[test]
    fn origin_sets_keep_the_earliest_distinct_lines_and_propagate_truncation() {
        let mut lines = GapOrigins::default();
        for line in (3..40).rev() {
            lines.include(&GapOrigins::single(line));
        }
        assert_eq!(lines.lines, (3..35).collect::<Vec<_>>());
        assert!(lines.truncated);

        let mut accumulated = GapOrigins::single(1);
        accumulated.include(&lines);
        accumulated.include(&GapOrigins::single(3));
        assert_eq!(accumulated.first(), Some(1));
        assert_eq!(
            accumulated.lines,
            std::iter::once(1).chain(3..34).collect::<Vec<_>>()
        );
        assert!(accumulated.truncated);
    }
}
