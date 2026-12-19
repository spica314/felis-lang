//! Lean projection, alias and recursor comparisons before full unfolding.
use super::*;

impl Kernel {
    // The same checked recursor applied to convertible arguments has
    // convertible projections. Their applications also agree if the outer
    // arguments are convertible. Compare both spines without counting down.
    pub(super) fn compare_projected_recursors(
        &mut self,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> bool {
        if self.lean.lean_structures.is_none() || self.policy.comparing_projected_recursors {
            return false;
        }
        let (Expr::LeanProject(lr, i, lp), Expr::LeanProject(rr, j, rp)) =
            (application_head(left), application_head(right))
        else {
            return false;
        };
        if i != j || lp.family != rp.family || lp.proof_only || rp.proof_only {
            return false;
        }
        let (Expr::Fix(lv, lt, lb), Expr::Fix(rv, rt, rb)) =
            (application_head(lr), application_head(rr))
        else {
            return false;
        };
        if lv != rv || !Arc::ptr_eq(lt, rt) || !Arc::ptr_eq(lb, rb) {
            return false;
        }
        let allowance = (self.budget.remaining / 16).min(65_536);
        if allowance < 64 {
            return false;
        }
        let Ok(major) = self.checked_structural_index(*lv, lb) else {
            return false;
        };
        let (_, left_args) = spine(lr);
        let (_, right_args) = spine(rr);
        if left_args.len() != right_args.len()
            || !matches!((left_args.get(major), right_args.get(major)),
                (Some(Expr::LeanNat(left, ln)), Some(Expr::LeanNat(right, rn)))
                    if left.len() >= 4 && left == right && Arc::ptr_eq(ln, rn))
        {
            return false;
        }
        let (_, left_outer) = spine(left);
        let (_, right_outer) = spine(right);
        if left_outer.len() != right_outer.len() {
            return false;
        }

        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.policy.comparing_projected_recursors = true;
        let result = (|| -> KResult<bool> {
            self.tick()?;
            if !self.equal_argument_spines(left_args, right_args, None, context)? {
                return Ok(false);
            }
            if left_outer.is_empty() {
                return Ok(true);
            }
            self.equal_argument_spines(left_outer, right_outer, None, context)
        })();
        self.policy.comparing_projected_recursors = false;
        let equal = matches!(result, Ok(true));
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.projected_recursors,
            allowance - self.budget.remaining,
            equal,
        );
        self.release_checking_steps(reserved);
        equal
    }

    // A saturated projection wrapper can contain large, repeatedly compared
    // arguments. Keep its successful syntax comparisons within this checker.
    pub(super) fn share_projection_syntax(left: &Expr, right: &Expr) -> bool {
        let (mut head, mut available) = (left, 0_usize);
        while let Expr::Apply(function, _) = head {
            head = function;
            available += 1;
        }
        let (
            Expr::Global(left_name, left_levels, _, Some(body)),
            Expr::Global(right_name, right_levels, _, Some(_)),
        ) = (head, application_head(right))
        else {
            return false;
        };
        if left_name != right_name || left_levels != right_levels {
            return false;
        }

        let body = match body.as_ref() {
            Expr::LeanUniverseInstance(instance) => instance.template.as_ref(),
            body => body,
        };
        let mut result = body;
        while let Expr::Lambda(_, _, next) = result {
            let Some(remaining) = available.checked_sub(1) else {
                return false;
            };
            available = remaining;
            result = next;
        }
        let Expr::LeanProject(receiver, _, info) = result else {
            return false;
        };
        let Expr::Var(receiver) = receiver.as_ref() else {
            return false;
        };
        if info.proof_only {
            return false;
        }

        let mut parameter = body;
        while let Expr::Lambda(binder, _, next) = parameter {
            if binder == receiver {
                return true;
            }
            parameter = next;
        }
        false
    }

    pub(super) fn exposes_projection(term: &Expr) -> bool {
        let head = application_head(term);
        let mut term = match head {
            Expr::Global(_, _, _, Some(body)) => body.as_ref(),
            _ => head,
        };
        if let Expr::LeanUniverseInstance(instance) = term {
            term = &instance.template;
        }
        while let Expr::Lambda(_, _, body) = term {
            term = body;
        }
        matches!(term, Expr::LeanProject(..))
    }

    pub(super) fn compare_lean_projections(
        &mut self,
        a: &Expr,
        b: &Expr,
        ctx: &mut KernelContext,
    ) -> bool {
        if self.lean.lean_structures.is_none()
            || !self.policy.probe_lean_projections
            || self.policy.remaining_inconclusive_projection_steps == Some(0)
            || self.policy.comparing_lean_projections
            || !(Self::exposes_projection(a) || Self::exposes_projection(b))
        {
            return false;
        }
        let cap = if self.policy.shorten_dense_projection_probes {
            256
        } else if self.policy.shorten_lean_probes {
            2048
        } else {
            8192
        };
        let allowance = (self.budget.remaining / 8).min(cap).min(
            self.policy
                .remaining_inconclusive_projection_steps
                .unwrap_or(usize::MAX),
        );
        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.policy.comparing_lean_projections = true;
        let result: KResult<bool> = (|| {
            let mut left = ReductionCandidates::new(a);
            let mut right = ReductionCandidates::new(b);
            for _ in 0..32 {
                let next_left = self.lean_projection_step(left.last(), 24)?;
                let next_right = self.lean_projection_step(right.last(), 24)?;
                if next_left.is_none() && next_right.is_none() {
                    break;
                }
                if let Some(new) = next_left {
                    if self.compare_projection_candidates(&new, &right, ctx)? {
                        return Ok(true);
                    }
                    left.push(new);
                }
                if let Some(new) = next_right {
                    if self.compare_projection_candidates(&new, &left, ctx)? {
                        return Ok(true);
                    }
                    right.push(new);
                }
            }
            Ok(false)
        })();
        self.policy.comparing_lean_projections = false;
        let equal = matches!(result, Ok(true));
        let spent = allowance - self.budget.remaining;
        if !equal {
            self.policy.inconclusive_projection_steps = self
                .policy
                .inconclusive_projection_steps
                .saturating_add(spent);
            if let Some(remaining) = &mut self.policy.remaining_inconclusive_projection_steps {
                *remaining -= spent;
            }
        }
        self.record_conversion_probe(probe_start, |probes| &mut probes.projections, spent, equal);
        self.release_checking_steps(reserved);
        equal
    }

    pub(super) fn compare_projection_candidates(
        &mut self,
        term: &Expr,
        candidates: &ReductionCandidates,
        ctx: &mut KernelContext,
    ) -> KResult<bool> {
        self.compare_reduction_candidates(term, candidates, |kernel, other| {
            let mut syntax = SyntaxComparison::new(256, None);
            if syntax.equal(term, other) {
                kernel.budget.remaining = kernel
                    .budget
                    .remaining
                    .checked_sub(256 - syntax.remaining)
                    .ok_or(CHECKING_STEP_LIMIT)?;
                return Ok(true);
            }
            if kernel.equal_global_arguments(term, other, ctx) {
                return Ok(true);
            }
            if let (Expr::LeanProject(a, i, lhs), Expr::LeanProject(b, j, rhs)) = (term, other)
                && i == j
                && lhs.family == rhs.family
            {
                let allowance = (kernel.budget.remaining / 8).min(2048);
                let reserved = kernel.reserve_checking_steps(allowance);
                let result = kernel.equal_in(a, b, ctx);
                kernel.release_checking_steps(reserved);
                return Ok(matches!(result, Ok(true)));
            }
            Ok(false)
        })
    }

    pub(super) fn compare_reduction_candidates(
        &mut self,
        term: &Expr,
        candidates: &ReductionCandidates,
        mut compare: impl FnMut(&mut Self, &Expr) -> KResult<bool>,
    ) -> KResult<bool> {
        // Both callers require a compatible head and spine length.
        // Preserve newest-first order and the charge for skipped pairs.
        let mut end = candidates.terms.len();
        let mut matching = candidates
            .matching(term)
            .map(|indices| indices.iter().rev());
        while let Some(index) = match &mut matching {
            Some(indices) => indices.next().copied(),
            None => end.checked_sub(1),
        } {
            self.charge_reduction_candidates(end - index)?;
            end = index;
            if compare(self, &candidates.terms[index])? {
                return Ok(true);
            }
        }
        self.charge_reduction_candidates(end)?;
        Ok(false)
    }

    pub(super) fn charge_reduction_candidates(&mut self, candidates: usize) -> KResult<()> {
        if candidates > self.budget.remaining {
            self.budget.remaining = 0;
            return Err(CHECKING_STEP_LIMIT.into());
        }
        self.budget.remaining -= candidates;
        Ok(())
    }

    pub(super) fn lean_projection_step(
        &mut self,
        term: &Expr,
        depth: usize,
    ) -> KResult<Option<Expr>> {
        if depth == 0 {
            return Ok(None);
        }
        self.tick()?;
        Ok(match term {
            Expr::LeanUniverseInstance(instance) => {
                Some(self.specialize_lean_instance(instance)?.as_ref().clone())
            }
            Expr::Global(_, _, _, Some(body)) => Some(body.as_ref().clone()),
            Expr::Let(v, _, value, body) => {
                Some(self.substitute_with_capture_footprints(body, *v, value, false))
            }
            Expr::Apply(f, a) => match f.as_ref() {
                Expr::Lambda(v, _, body) => {
                    Some(self.substitute_with_capture_footprints(body, *v, a, false))
                }
                _ => self
                    .lean_projection_step(f, depth - 1)?
                    .map(|f| Expr::Apply(Arc::new(f), a.clone())),
            },
            Expr::LeanProject(term, field, info) if !info.proof_only => {
                let (head, args) = spine(term);
                if matches!(head, Expr::Global(name, _, _, None) if name == &info.constructor)
                    && args.len() == info.parameters + info.fields
                    && *field < info.fields
                {
                    Some(args[info.parameters + field].clone())
                } else {
                    self.lean_projection_step(term, depth - 1)?
                        .map(|t| Expr::LeanProject(Box::new(t), *field, info.clone()))
                }
            }
            Expr::Eliminate(e) => self.lean_structure_branch(e, &e.scrutinee),
            _ => None,
        })
    }

    pub(super) fn compare_lean_aliases(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> bool {
        if self.lean.lean_structures.is_none() || self.policy.comparing_lean_aliases {
            return false;
        }
        if !matches!((application_head(a), application_head(b)),
            (Expr::Global(a, ..), Expr::Global(b, ..)) if a != b)
        {
            return false;
        }
        // Allow a larger speculative check only when the checked alias
        // exposes a recursive definition. No symbol names participate.
        fn template(term: &Expr) -> &Expr {
            match term {
                Expr::LeanUniverseInstance(instance) => instance.template.as_ref(),
                other => other,
            }
        }
        fn recursive_alias(term: &Expr) -> bool {
            let Expr::Global(_, _, _, Some(body)) = application_head(term) else {
                return false;
            };
            let mut tail = template(body);
            while let Expr::Lambda(_, _, body) = tail {
                tail = body;
            }
            matches!(application_head(tail), Expr::Global(_, _, _, Some(body)) if matches!(template(body), Expr::Fix(..)))
        }
        let cap = if recursive_alias(a) || recursive_alias(b) {
            65_536
        } else {
            2048
        };
        let allowance = (self.budget.remaining / 8).min(cap);
        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.policy.comparing_lean_aliases = true;
        let result: KResult<bool> = (|| {
            if self.policy.prioritized_lean_delta
                && self.compare_by_lean_delta_priority(a, b, context)?
            {
                if let Some(stats) = &mut self.diagnostics.cache_stats {
                    stats.stats.conversion_probes.priority_delta_successes += 1;
                }
                return Ok(true);
            }
            for (from, target) in [(a, b), (b, a)] {
                let (Expr::Global(target_name, target_levels, _, _), target_args) = spine(target)
                else {
                    unreachable!("checked global head");
                };
                let mut current = from.clone();
                for _ in 0..4 {
                    let Some(next) = self.unfold_head_alias(&current)? else {
                        break;
                    };
                    let (head, args) = spine(&next);
                    if matches!(head, Expr::Global(name, levels, _, _) if name == target_name && levels == target_levels)
                        && args.len() == target_args.len()
                    {
                        let mut same = true;
                        for (left, right) in args.into_iter().zip(&target_args) {
                            if !self.equal_in(left, right, context)? {
                                same = false;
                                break;
                            }
                        }
                        if same {
                            return Ok(true);
                        }
                    }
                    // A checked recursor at the alias head can expose a
                    // matching operator before eager normalization.
                    if let Expr::Global(_, _, _, Some(body)) = head
                        && matches!(template(body), Expr::Fix(..))
                        && self.compare_exposed_recursor_head(next.clone(), target, context)?
                    {
                        return Ok(true);
                    }
                    current = next;
                }
            }
            Ok(false)
        })();
        self.policy.comparing_lean_aliases = false;
        self.record_conversion_probe(
            probe_start,
            |probes| &mut probes.aliases,
            allowance - self.budget.remaining,
            matches!(result, Ok(true)),
        );
        self.release_checking_steps(reserved);
        matches!(result, Ok(true))
    }

    pub(super) fn lean_delta_priority(&self, head: &Expr) -> Option<LeanDeltaPriority> {
        let Expr::Global(name, _, _, Some(_)) = head else {
            return None;
        };
        let id = name.strip_prefix("lean:")?.parse().ok()?;
        self.lean.lean_delta_priorities.as_ref()?.get(&id).copied()
    }

    pub(super) fn compare_by_lean_delta_priority(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        if self.lean_delta_priority(application_head(a)).is_none()
            || self.lean_delta_priority(application_head(b)).is_none()
        {
            return Ok(false);
        }
        let mut left = a.clone();
        let mut right = b.clone();
        for _ in 0..8 {
            let (left_head, left_args) = spine(&left);
            let (right_head, right_args) = spine(&right);
            if matches!((left_head, right_head),
                (Expr::Global(a, a_levels, ..), Expr::Global(b, b_levels, ..))
                    if a == b && a_levels == b_levels)
                && left_args.len() == right_args.len()
                && self.equal_argument_spines(left_args, right_args, None, context)?
            {
                return Ok(true);
            }
            let lhs = self.lean_delta_priority(left_head);
            let rhs = self.lean_delta_priority(right_head);
            if lhs.is_none() && rhs.is_none() {
                return self.equal_in(&left, &right, context);
            }
            if lhs >= rhs {
                let Some(next) = self.unfold_head_definition(&left, false)? else {
                    break;
                };
                left = next;
            }
            if rhs >= lhs {
                let Some(next) = self.unfold_head_definition(&right, false)? else {
                    break;
                };
                right = next;
            }
        }
        Ok(false)
    }

    // Follow one side until a head matches. Delta, beta, guarded fix and
    // constructor selection are the same reductions used by weak-head
    // normalization, but the children can remain unnormalized.
    pub(super) fn compare_exposed_recursor_head(
        &mut self,
        mut current: Expr,
        target: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        let (target_head, target_args) = spine(target);
        for _ in 0..8 {
            let (head, args) = spine(&current);
            if args.len() == target_args.len()
                && SyntaxComparison::new(128, None).equal(head, target_head)
            {
                return self.equal_argument_spines(args, target_args, None, context);
            }
            let Some(next) = self.step_exposed_recursor(head, args, context, 24, false)? else {
                return Ok(false);
            };
            current = next;
        }
        Ok(false)
    }

    // Advance a single checked head rule. In a projection or case split,
    // expose the receiver first and leave all other fields unnormalized.
    pub(super) fn step_exposed_recursor(
        &mut self,
        head: &Expr,
        args: Vec<&Expr>,
        context: &mut KernelContext,
        depth: usize,
        probe_nullary: bool,
    ) -> KResult<Option<Expr>> {
        let Some(depth) = depth.checked_sub(1) else {
            return Ok(None);
        };
        let mut reduced_major = None;
        let mut body = match head {
            Expr::Global(_, _, _, Some(body)) => match body.as_ref() {
                Expr::LeanUniverseInstance(instance) => {
                    self.specialize_lean_instance(instance)?.as_ref().clone()
                }
                body => body.clone(),
            },
            Expr::Fix(v, _, value) => {
                let index = self.checked_structural_index(*v, value)?;
                let Some(major) = args.get(index) else {
                    return Ok(None);
                };
                let mut major = Cow::Borrowed(*major);
                for _ in 0..8 {
                    if self.can_unfold_fix(index, value, &major) {
                        break;
                    }
                    let next = match major.as_ref() {
                        Expr::Var(id) => {
                            self.tick()?;
                            context
                                .local_definitions
                                .get(id)
                                .map(|value| value.as_ref().clone())
                        }
                        _ => self.lean_projection_step(&major, 24)?,
                    };
                    let Some(next) = next else {
                        return Ok(None);
                    };
                    major = Cow::Owned(next);
                }
                if !self.can_unfold_fix(index, value, &major) {
                    return Ok(None);
                }
                if let Cow::Owned(major) = major {
                    reduced_major = Some((index, major));
                }
                self.substitute_fix(head, false)
            }
            Expr::Eliminate(e) => {
                let (major_head, fields) = spine(&e.scrutinee);
                let branch = match major_head {
                    Expr::Global(name, _, _, None) => e
                        .constructors
                        .iter()
                        .position(|(candidate, _)| candidate == name)
                        .and_then(|index| e.branches.get(index)),
                    _ => None,
                };
                if let Some(branch) = branch {
                    let mut branch = branch.clone();
                    for field in fields.into_iter().skip(e.parameters) {
                        self.tick()?;
                        branch = if let Expr::Lambda(id, _, rest) = branch {
                            substitute(&rest, id, field)
                        } else {
                            apply(branch, field.clone())
                        };
                    }
                    branch
                } else {
                    let exposed = self.step_exposed_recursor(
                        major_head,
                        fields,
                        context,
                        depth,
                        probe_nullary,
                    )?;
                    let branch = if probe_nullary
                        && e.parameters == 0
                        && !e.equality
                        && e.lean_k.is_none()
                        && e.constructors.len() == 2
                        && e.constructors
                            .iter()
                            .all(|(_, ty)| same_lean_reference(ty, &e.family))
                        && !matches!(exposed.as_ref(), Some(Expr::Global(_, _, _, None)))
                    {
                        // A checked nullary decision can expose the arithmetic
                        // head without evaluating the branch arguments.
                        let target = exposed.as_ref().unwrap_or(&e.scrutinee);
                        self.with_limited_checking(256, |kernel| kernel.whnf_in(target, context))
                            .ok()
                            .and_then(|major| match major {
                                Expr::Global(name, _, _, None) => e
                                    .constructors
                                    .iter()
                                    .position(|(constructor, _)| *constructor == name)
                                    .and_then(|index| e.branches.get(index)),
                                _ => None,
                            })
                    } else {
                        None
                    };
                    if let Some(branch) = branch {
                        branch.clone()
                    } else {
                        let Some(major) = exposed else {
                            return Ok(None);
                        };
                        let mut e = (**e).clone();
                        e.scrutinee = Box::new(major);
                        Expr::Eliminate(Box::new(e))
                    }
                }
            }
            Expr::Lambda(..) if !args.is_empty() => head.clone(),
            Expr::Let(id, _, value, rest) => substitute(rest, *id, value),
            Expr::Var(id) => {
                let Some(value) = context.local_definitions.get(id) else {
                    return Ok(None);
                };
                value.as_ref().clone()
            }
            Expr::LeanProject(receiver, field, info) if !info.proof_only => {
                let (receiver_head, receiver_args) = spine(receiver);
                if matches!(receiver_head, Expr::Global(name, _, _, None) if name == &info.constructor)
                    && receiver_args.len() == info.parameters + info.fields
                    && *field < info.fields
                {
                    receiver_args[info.parameters + field].clone()
                } else {
                    let Some(receiver) = self.step_exposed_recursor(
                        receiver_head,
                        receiver_args,
                        context,
                        depth,
                        probe_nullary,
                    )?
                    else {
                        return Ok(None);
                    };
                    Expr::LeanProject(Box::new(receiver), *field, info.clone())
                }
            }
            _ => return Ok(None),
        };
        self.tick()?;
        for (index, arg) in args.into_iter().enumerate() {
            self.tick()?;
            let arg = reduced_major
                .as_ref()
                .filter(|(position, _)| *position == index)
                .map_or(arg, |(_, value)| value);
            body = if let Expr::Lambda(id, _, rest) = body {
                substitute(&rest, id, arg)
            } else {
                apply(body, arg.clone())
            };
        }
        Ok(Some(body))
    }

    // Different recursors can expose a common operator. Keep a bounded
    // set of earlier heads so that one side can reach it before the other.
    pub(super) fn compare_paired_recursive_heads(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> bool {
        fn starts_recursion(term: &Expr) -> bool {
            let mut head = application_head(term);
            for _ in 0..12 {
                head = match head {
                    Expr::Global(_, _, _, Some(body)) => body.as_ref(),
                    Expr::LeanUniverseInstance(instance) => instance.template.as_ref(),
                    Expr::Lambda(_, _, tail) => tail,
                    Expr::Apply(..) => application_head(head),
                    Expr::LeanProject(receiver, _, info) if !info.proof_only => receiver,
                    Expr::Fix(..) | Expr::Eliminate(_) => return true,
                    _ => break,
                };
                while let Expr::Lambda(_, _, tail) = head {
                    head = tail;
                }
                head = application_head(head);
            }
            false
        }

        if self.lean.lean_structures.is_none() {
            return false;
        }
        let mut projected = None;
        let compatible = match (application_head(a), application_head(b)) {
            (Expr::Global(left, ..), Expr::Global(right, ..)) if left != right => {
                let left_recursive = starts_recursion(a);
                if left_recursive && starts_recursion(b) {
                    true
                } else if self.policy.comparing_lean_aliases {
                    false
                } else if left_recursive && Self::exposes_projection(b) {
                    projected = Some(1);
                    true
                } else if !left_recursive && Self::exposes_projection(a) && starts_recursion(b) {
                    projected = Some(0);
                    true
                } else {
                    false
                }
            }
            (Expr::LeanProject(_, i, left), Expr::LeanProject(_, j, right)) => {
                self.policy.comparing_lean_aliases
                    && i == j
                    && left.family == right.family
                    && (starts_recursion(a) || starts_recursion(b))
            }
            _ => false,
        };
        if !compatible {
            return false;
        }
        let nested = self.policy.comparing_lean_aliases;
        let shared = nested || self.policy.comparing_lean_global_arguments;
        // A common head may still have nested dependent arguments. Give
        // that congruence a bounded allowance without partitioning it again
        // inside an existing congruence or alias probe.
        let allowance = if shared {
            self.budget.remaining
        } else {
            (self.budget.remaining / 8).min(262_144)
        };
        let probe_start = self.conversion_probe_start();
        let reserved = self.reserve_checking_steps(allowance);
        self.policy.comparing_lean_aliases = true;
        let result = (|| -> KResult<bool> {
            let mut candidates = [ReductionCandidates::new(a), ReductionCandidates::new(b)];
            let mut active = [true, true];
            if let Some(side) = projected {
                // A class field can forward to a checked Nat operation.
                // Keep the heads before that tag, since the recursive side
                // can reach the same operator without expanding its args.
                let preflight_reserve =
                    self.reserve_checking_steps(self.budget.remaining.min(8_192));
                let reached_natural = (|| -> KResult<bool> {
                    for _ in 0..8 {
                        let (head, args) = spine(candidates[side].last());
                        let Some(next) =
                            self.step_exposed_recursor(head, args, context, 24, false)?
                        else {
                            return Ok(false);
                        };
                        let (head, args) = spine(&next);
                        let natural = matches!(head, Expr::LeanNatOperation(..)) && args.len() == 2;
                        candidates[side].push(next);
                        if natural {
                            return Ok(true);
                        }
                    }
                    Ok(false)
                })();
                self.release_checking_steps(preflight_reserve);
                if !reached_natural? {
                    return Ok(false);
                }
                active[side] = false;
            }
            for _ in 0..24 {
                for i in 0..2 {
                    if !active[i] {
                        continue;
                    }
                    let (head, args) = spine(candidates[i].last());
                    let Some(next) = self.step_exposed_recursor(
                        head,
                        args,
                        context,
                        24,
                        self.policy.probe_nullary_recursor_heads,
                    )?
                    else {
                        active[i] = false;
                        continue;
                    };
                    let (next_head, next_args) = spine(&next);
                    let equal = self.compare_reduction_candidates(
                        &next,
                        &candidates[1 - i],
                        |kernel, other| {
                            let (other_head, other_args) = spine(other);
                            if next_args.len() != other_args.len()
                                || !SyntaxComparison::new(128, None).equal(next_head, other_head)
                            {
                                return Ok(false);
                            }
                            kernel.equal_argument_spines(
                                next_args.clone(),
                                other_args,
                                None,
                                context,
                            )
                        },
                    )?;
                    if equal {
                        return Ok(true);
                    }
                    candidates[i].push(next);
                }
                if active == [false, false] {
                    break;
                }
            }
            Ok(false)
        })();
        self.policy.comparing_lean_aliases = nested;
        self.record_conversion_probe(
            probe_start,
            |probes| {
                if projected.is_some() {
                    &mut probes.projected_natural_heads
                } else {
                    &mut probes.aliases
                }
            },
            allowance - self.budget.remaining,
            matches!(result, Ok(true)),
        );
        self.release_checking_steps(reserved);
        matches!(result, Ok(true))
    }

    pub(super) fn unfold_head_alias(&mut self, term: &Expr) -> KResult<Option<Expr>> {
        self.unfold_head_definition(term, true)
    }

    pub(super) fn unfold_head_definition(
        &mut self,
        term: &Expr,
        require_global_result: bool,
    ) -> KResult<Option<Expr>> {
        let (head, args) = spine(term);
        let Expr::Global(_, _, _, Some(body)) = head else {
            return Ok(None);
        };
        let instantiated;
        let body = if let Expr::LeanUniverseInstance(info) = body.as_ref() {
            instantiated = self.specialize_lean_instance(info)?;
            instantiated.as_ref()
        } else {
            body.as_ref()
        };
        let mut tail = body;
        for _ in 0..args.len() {
            if let Expr::Lambda(_, _, next) = tail {
                tail = next
            } else {
                break;
            }
        }
        if require_global_result && !matches!(application_head(tail), Expr::Global(..)) {
            return Ok(None);
        }
        self.tick()?;
        let mut result = body.clone();
        for arg in args {
            self.tick()?;
            result = if let Expr::Lambda(binder, _, body) = result {
                self.substitute_with_capture_footprints(&body, binder, arg, false)
            } else {
                apply(result, arg.clone())
            };
        }
        Ok(Some(result))
    }
}
