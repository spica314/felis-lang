//! Capture-avoiding substitution and memoization for shared expressions.
use super::*;

pub(in super::super) fn substitute(term: &Expr, variable: u64, value: &Expr) -> Expr {
    substitute_if_changed(term, variable, value, false).unwrap_or_else(|| term.clone())
}

fn substitute_if_changed(
    term: &Expr,
    variable: u64,
    value: &Expr,
    check_capture_first: bool,
) -> Option<Expr> {
    Substitution::<false>::new(variable, value, check_capture_first, None).run(term)
}

/// Negative results for repeated substitutions into shared expressions.
struct ChangedSubstitution {
    term: Weak<Expr>,
    variable: u64,
    value: Weak<Expr>,
    batch_captures: bool,
    result: Expr,
    visits: usize,
}

#[derive(Default)]
pub(super) struct AbsentVariables {
    slots: Vec<Option<(Weak<Expr>, u64)>>,
    changed: Option<Vec<Option<ChangedSubstitution>>>,
    pub(super) reused_changed: bool,
    pub(super) hits: usize,
    pub(super) activity: Option<LeanSubstitutionAbsenceActivity>,
    pub(super) capture_footprints: CaptureFootprints,
}

impl AbsentVariables {
    pub(super) const CAPACITY: usize = 65_536;
    pub(super) const MIN_VISITS: usize = 16;
    const CHANGED_CAPACITY: usize = 4096;
    const CHANGED_VISITS: std::ops::RangeInclusive<usize> = 32..=1024;

    pub(super) fn new(collect_activity: bool) -> Self {
        Self {
            activity: collect_activity.then(LeanSubstitutionAbsenceActivity::default),
            ..Self::default()
        }
    }

    pub(super) fn disable_changed_cache(&mut self) {
        self.changed = None;
    }

    pub(super) fn for_large_lean_proof(collect_activity: bool) -> Self {
        Self {
            changed: Some(Vec::new()),
            ..Self::new(collect_activity)
        }
    }

    fn index(term: &Arc<Expr>, variable: u64) -> usize {
        let address = Arc::as_ptr(term) as usize;
        let mixed = (address >> 4).wrapping_mul(0x9e37_79b1).rotate_left(11)
            ^ (variable as usize).wrapping_mul(0x85eb_ca77);
        mixed & (Self::CAPACITY - 1)
    }

    pub(super) fn contains(&mut self, term: &Arc<Expr>, variable: u64) -> bool {
        let exact_hit = self
            .slots
            .get(Self::index(term, variable))
            .and_then(Option::as_ref)
            .is_some_and(|(owner, id)| *id == variable && owner.as_ptr() == Arc::as_ptr(term));
        let footprint_hit = !exact_hit && self.capture_footprints.known_absent(term, variable);
        if let Some(activity) = &mut self.activity {
            activity.lookups = activity.lookups.saturating_add(1);
            activity.footprint_hits = activity
                .footprint_hits
                .saturating_add(usize::from(footprint_hit));
            self.hits = self.hits.saturating_add(usize::from(exact_hit));
        }
        exact_hit || footprint_hit
    }

    pub(super) fn substitute(
        &mut self,
        result: Arc<Expr>,
        variable: u64,
        value: &Arc<Expr>,
        batch_captures: bool,
    ) -> Expr {
        if self.contains(&result, variable) {
            if let Some(activity) = &mut self.activity {
                activity.root_hits = activity.root_hits.saturating_add(1);
            }
            return Arc::unwrap_or_clone(result);
        }
        let changed_slot = self.changed.as_ref().map(|_| {
            let value_address = Arc::as_ptr(value) as usize >> 4;
            (Self::index(&result, variable) ^ value_address.wrapping_mul(0xcc9e_2d51))
                & (Self::CHANGED_CAPACITY - 1)
        });
        if let Some(entry) = self
            .changed
            .as_ref()
            .zip(changed_slot)
            .and_then(|(slots, index)| slots.get(index))
            .and_then(Option::as_ref)
            && entry.term.as_ptr() == Arc::as_ptr(&result)
            && entry.value.as_ptr() == Arc::as_ptr(value)
            && entry.variable == variable
            && entry.batch_captures == batch_captures
        {
            self.reused_changed = true;
            if let Some(activity) = &mut self.activity {
                activity.changed_hits += 1;
                activity.changed_skipped_visits =
                    activity.changed_skipped_visits.saturating_add(entry.visits);
            }
            return entry.result.clone();
        }
        let mut substitution = Substitution::<true>::new_shared(variable, value, false, Some(self))
            .batch_captures(batch_captures);
        let changed = substitution.run(&result);
        let visits = substitution.visits;
        let restarted = substitution.check_capture_first;
        if let Some(activity) = &mut self.activity {
            activity.record_traversal(visits, restarted);
        }
        if changed.is_none()
            && visits >= AbsentVariables::MIN_VISITS
            && Arc::strong_count(&result) > 1
        {
            self.remember(&result, variable);
        }
        if let Some((slots, index)) = self.changed.as_mut().zip(changed_slot)
            && let Some(updated) = &changed
            && Self::CHANGED_VISITS.contains(&visits)
            && Arc::strong_count(&result) > 1
        {
            if slots.is_empty() {
                slots.resize_with(Self::CHANGED_CAPACITY, || None);
            }
            // Substitution uses these immutable operands independently of
            // the typing context. The weak owners keep addresses unique.
            slots[index] = Some(ChangedSubstitution {
                term: Arc::downgrade(&result),
                variable,
                value: Arc::downgrade(value),
                batch_captures,
                result: updated.clone(),
                visits,
            });
            if let Some(activity) = &mut self.activity {
                activity.changed_admissions += 1;
            }
        }
        changed.unwrap_or_else(|| Arc::unwrap_or_clone(result))
    }

    pub(super) fn remember(&mut self, term: &Arc<Expr>, variable: u64) {
        if self.slots.is_empty() {
            self.slots.resize_with(Self::CAPACITY, || None);
        }
        // Keep the allocation address unique while the entry is live,
        // without retaining the expression graph.
        let slot = &mut self.slots[Self::index(term, variable)];
        if let Some(activity) = &mut self.activity {
            activity.admissions = activity.admissions.saturating_add(1);
            if slot.as_ref().is_some_and(|(owner, id)| {
                owner.strong_count() != 0
                    && (*id != variable || owner.as_ptr() != Arc::as_ptr(term))
            }) {
                activity.live_displacements = activity.live_displacements.saturating_add(1);
            }
        }
        *slot = Some((Arc::downgrade(term), variable));
    }
}

struct DeferredCapture {
    immediate: u8,
    pending: Vec<u64>,
}

pub(super) struct Substitution<'a, const CACHE_ABSENCES: bool> {
    variable: u64,
    value: &'a Expr,
    shared_value: Option<Arc<Expr>>,
    borrowed_value: Option<&'a Arc<Expr>>,
    shared_terms: AddressMap<Option<Arc<Expr>>>,
    absent: Option<&'a mut AbsentVariables>,
    pub(super) capture_footprints: Option<&'a CaptureFootprints>,
    pub(super) visits: usize,
    capture_probes_left: u8,
    capture_candidates: Option<HashSet<u64>>,
    check_capture_first: bool,
    capture_seen: bool,
    deferred_capture: Option<DeferredCapture>,
}

impl<'a, const CACHE_ABSENCES: bool> Substitution<'a, CACHE_ABSENCES> {
    pub(super) fn new(
        variable: u64,
        value: &'a Expr,
        check_capture_first: bool,
        absent: Option<&'a mut AbsentVariables>,
    ) -> Self {
        Self {
            variable,
            value,
            shared_value: None,
            borrowed_value: None,
            shared_terms: AddressMap::default(),
            absent,
            capture_footprints: None,
            visits: 0,
            capture_probes_left: if value.has_scoped_children() { 8 } else { 0 },
            capture_candidates: None,
            check_capture_first,
            capture_seen: false,
            deferred_capture: None,
        }
    }

    #[cfg(test)]
    pub(super) fn shared_cache_is_empty(&self) -> bool {
        self.shared_terms.is_empty()
    }

    pub(super) fn new_shared(
        variable: u64,
        value: &'a Arc<Expr>,
        check_capture_first: bool,
        absent: Option<&'a mut AbsentVariables>,
    ) -> Self {
        let mut substitution = Self::new(variable, value, check_capture_first, absent);
        // Borrow the argument until a shared replacement is actually used.
        substitution.borrowed_value = Some(value);
        substitution
    }

    pub(super) fn batch_captures(mut self, enabled: bool) -> Self {
        if enabled && !self.check_capture_first && self.value.has_scoped_children() {
            self.deferred_capture = Some(DeferredCapture {
                immediate: 2,
                pending: Vec::new(),
            });
        }
        self
    }

    pub(super) fn run(&mut self, term: &Expr) -> Option<Expr> {
        let result = self.expression(term);
        if !self.capture_seen {
            self.capture_seen = self.finish_deferred_capture();
        }
        if !self.capture_seen {
            return result;
        }
        drop(result);
        // Restart once, checking capture before substituting under binders.
        self.check_capture_first = true;
        self.capture_seen = false;
        self.deferred_capture = None;
        self.shared_terms.clear();
        self.expression(term)
    }

    fn could_capture(&mut self, binder: u64) -> bool {
        if self.capture_probes_left > 0 {
            self.capture_probes_left -= 1;
            if self.capture_probes_left == 0 {
                self.capture_candidates = variable_candidates(self.value);
            }
        }
        if self
            .capture_candidates
            .as_ref()
            .is_some_and(|ids| !ids.contains(&binder))
        {
            return false;
        }
        if CACHE_ABSENCES
            && let Some(value) = self.borrowed_value
            && value.has_scoped_children()
            && let Some(cache) = &mut self.absent
            && cache.capture_footprints.absent(value, binder)
        {
            return false;
        }
        let footprints = self
            .capture_footprints
            .or_else(|| self.absent.as_ref().map(|cache| &cache.capture_footprints));
        free_with_footprints(self.value, binder, footprints)
    }

    fn finish_deferred_capture(&mut self) -> bool {
        let Some(DeferredCapture { mut pending, .. }) = self.deferred_capture.take() else {
            return false;
        };
        if pending.len() >= 3
            && let Some(captures) = projected_free::any_free(self.value, &mut pending)
        {
            return captures;
        }
        pending.into_iter().any(|binder| self.could_capture(binder))
    }

    fn optimistic_capture(&mut self, binder: u64) -> bool {
        if let Some(batch) = &mut self.deferred_capture {
            if batch.immediate != 0 {
                batch.immediate -= 1;
                return self.could_capture(binder);
            }
            if batch.pending.contains(&binder) {
                return false;
            }
            if batch.pending.len() < 64 {
                batch.pending.push(binder);
                return false;
            }
            // The bounded batch is full. Complete its checks before
            // switching back to individual queries for this substitution.
            if self.finish_deferred_capture() {
                return true;
            }
        }
        self.could_capture(binder)
    }

    fn under<T: From<Expr>>(
        &mut self,
        term: &Expr,
        binder: u64,
        body: &Expr,
        update: impl FnOnce(&mut Self) -> Option<T>,
    ) -> (u64, Option<T>) {
        if binder == self.variable {
            return (binder, None);
        }
        if self.check_capture_first {
            if !self.could_capture(binder) {
                return (binder, update(self));
            }
            if !free(body, self.variable) {
                return (binder, None);
            }
        } else {
            let Some(updated) = update(self) else {
                return (binder, None);
            };
            if !self.optimistic_capture(binder) {
                return (binder, Some(updated));
            }
            self.capture_seen = true;
            return (binder, None);
        }
        let fresh = maximum_id(term)
            .max(maximum_id(self.value))
            .max(self.variable)
            + 1;
        let renamed = substitute(body, binder, &Expr::Var(fresh));
        let mut substitution = Substitution::<false>::new(self.variable, self.value, true, None);
        substitution.borrowed_value = self.borrowed_value;
        (
            fresh,
            Some(substitution.run(&renamed).unwrap_or(renamed).into()),
        )
    }

    fn shared(&mut self, term: &Arc<Expr>) -> Option<Arc<Expr>> {
        if matches!(term.as_ref(), Expr::Var(v) if *v == self.variable) {
            if let Some(value) = self.borrowed_value {
                return Some(value.clone());
            }
            return Some(
                self.shared_value
                    .get_or_insert_with(|| Arc::new(self.value.clone()))
                    .clone(),
            );
        }
        if !term.has_scoped_children() || Arc::strong_count(term) == 1 {
            return self.expression(term).map(Arc::new);
        }
        // All keys refer to nodes in the original input graph. A substitution
        // with a different variable or value uses its own table.
        let key = Arc::as_ptr(term);
        if let Some(saved) = self.shared_terms.get(&key) {
            return saved.clone();
        }
        if CACHE_ABSENCES
            && self
                .absent
                .as_mut()
                .is_some_and(|cache| cache.contains(term, self.variable))
        {
            return None;
        }
        // Plain reduction can reuse a footprint that was already computed
        // for capture avoidance, without admitting new entries.
        if !CACHE_ABSENCES
            && self
                .capture_footprints
                .is_some_and(|footprints| footprints.known_absent(term, self.variable))
        {
            return None;
        }
        let before = self.visits;
        let updated = self.expression(term).map(Arc::new);
        // An uninterrupted unchanged substitution proves the variable is
        // absent at this root, independently of the replacement value.
        if CACHE_ABSENCES
            && updated.is_none()
            && !self.capture_seen
            && self.visits - before >= AbsentVariables::MIN_VISITS
            && let Some(cache) = &mut self.absent
        {
            cache.remember(term, self.variable);
        }
        self.shared_terms.insert(key, updated.clone());
        updated
    }

    fn expression(&mut self, term: &Expr) -> Option<Expr> {
        if CACHE_ABSENCES {
            self.visits = self.visits.saturating_add(1);
        }
        if self.capture_seen {
            return None;
        }
        match term {
            Expr::Product(ts) | Expr::Tuple(ts) => {
                let mut changes = ts
                    .iter()
                    .enumerate()
                    .filter_map(|(i, t)| self.expression(t).map(|t| (i, t)));
                let (first, replacement) = changes.next()?;
                let mut terms = ts.clone();
                terms[first] = replacement;
                for (i, replacement) in changes {
                    terms[i] = replacement;
                }
                Some(if matches!(term, Expr::Product(_)) {
                    Expr::Product(terms)
                } else {
                    Expr::Tuple(terms)
                })
            }
            Expr::Project(t, i) => Some(Expr::Project(Box::new(self.expression(t)?), *i)),
            Expr::LeanProject(t, i, info) => Some(Expr::LeanProject(
                Box::new(self.expression(t)?),
                *i,
                info.clone(),
            )),
            Expr::Eliminate(e) => e
                .map_changed(|child| self.expression(child))
                .map(|updated| Expr::Eliminate(Box::new(updated))),
            Expr::Fix(binder, ty, body) => {
                let ty_changed = self.shared(ty);
                let (binder, body_changed) =
                    self.under(term, *binder, body, |subst| subst.shared(body));
                if ty_changed.is_none() && body_changed.is_none() {
                    return None;
                }
                Some(Expr::Fix(
                    binder,
                    ty_changed.unwrap_or_else(|| ty.clone()),
                    body_changed.unwrap_or_else(|| body.clone()),
                ))
            }
            Expr::Pi(binder, ty, body) | Expr::Lambda(binder, ty, body) => {
                let ty_changed = self.shared(ty);
                let (binder, body_changed) =
                    self.under(term, *binder, body, |subst| subst.shared(body));
                if ty_changed.is_none() && body_changed.is_none() {
                    return None;
                }
                let ty = ty_changed.unwrap_or_else(|| ty.clone());
                let body = body_changed.unwrap_or_else(|| body.clone());
                Some(match term {
                    Expr::Pi(..) => Expr::Pi(binder, ty, body),
                    _ => Expr::Lambda(binder, ty, body),
                })
            }
            Expr::Var(v) if *v == self.variable => Some(self.value.clone()),
            Expr::Apply(function, argument) => {
                let left = self.shared(function);
                let right = self.shared(argument);
                if left.is_none() && right.is_none() {
                    return None;
                }
                Some(Expr::Apply(
                    left.unwrap_or_else(|| function.clone()),
                    right.unwrap_or_else(|| argument.clone()),
                ))
            }
            Expr::Let(binder, ty, initial, body) => {
                let ty_changed = self.expression(ty);
                let initial_changed = self.expression(initial);
                let (binder, body_changed) = self.under(term, *binder, body, |subst| {
                    subst.expression(body).map(Box::new)
                });
                if ty_changed.is_none() && initial_changed.is_none() && body_changed.is_none() {
                    return None;
                }
                Some(Expr::Let(
                    binder,
                    ty_changed.map_or_else(|| ty.clone(), Box::new),
                    initial_changed.map_or_else(|| initial.clone(), Box::new),
                    body_changed.unwrap_or_else(|| body.clone()),
                ))
            }
            _ => None,
        }
    }
}
