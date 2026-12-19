//! Weak-head normalization and checked reduction strategies.
use super::*;

impl Kernel {
    pub fn whnf(&mut self, term: &Expr) -> KResult<Expr> {
        self.whnf_in(term, &mut KernelContext::new())
    }
    pub(in crate::lowering::proofs) fn whnf_in(
        &mut self,
        term: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        self.whnf_from(term, context, LeanNormalizationCall::Other)
    }

    pub(super) fn whnf_from(
        &mut self,
        term: &Expr,
        context: &mut KernelContext,
        call: LeanNormalizationCall,
    ) -> KResult<Expr> {
        self.whnf_from_prefix(term, context, call, false)
    }

    pub(super) fn whnf_from_prefix(
        &mut self,
        term: &Expr,
        context: &mut KernelContext,
        call: LeanNormalizationCall,
        non_neutral_spine: bool,
    ) -> KResult<Expr> {
        let Some(depth) = self.normalization.whnf_depth.checked_sub(1) else {
            let steps = self.checking_steps_used();
            if let Some(tracker) = &mut self.diagnostics.cache_stats {
                tracker.normalization_depth_exhausted(steps, context, term, call);
            }
            return Err(WHNF_DEPTH_LIMIT.into());
        };
        self.normalization.whnf_depth = depth;
        let result = self.whnf_cached(term, context, non_neutral_spine);
        self.normalization.whnf_depth += 1;
        if matches!(call, LeanNormalizationCall::FixGuard { .. })
            && result
                .as_ref()
                .is_err_and(|error| error == WHNF_DEPTH_LIMIT)
        {
            self.normalization.structural_guard_depth_failures += 1;
        }
        if let Some(tracker) = &mut self.diagnostics.cache_stats
            && tracker.normalization_depth_pending(self.normalization.whnf_depth)
        {
            let steps =
                self.budget.checking_budget - self.budget.reserved_steps - self.budget.remaining;
            let failed = result
                .as_ref()
                .is_err_and(|error| error == WHNF_DEPTH_LIMIT);
            tracker.normalization_depth_returned(
                self.normalization.whnf_depth,
                steps,
                failed,
                context,
                term,
                call,
            );
        }
        if result
            .as_ref()
            .is_err_and(|error| error == CHECKING_STEP_LIMIT)
        {
            self.trace_checking_fuel(LeanCheckingFuelCall::Normalize(call), context, &[term]);
        }
        result
    }

    pub(super) fn whnf_cached(
        &mut self,
        term: &Expr,
        context: &mut KernelContext,
        non_neutral_spine: bool,
    ) -> KResult<Expr> {
        let Expr::Apply(function, argument) = term else {
            return self.whnf_step_or_guard(term, context, None, non_neutral_spine);
        };
        // The comparison probe may stop above a real weak head. Do not
        // publish that intermediate term to the normalization caches.
        if self.lean.lean_structures.is_none()
            || self.normalization.symbolic_natural_comparison == SymbolicNaturalComparison::Reducing
        {
            return self.whnf_step_or_guard(term, context, None, non_neutral_spine);
        }

        let key = (
            Arc::as_ptr(function) as usize,
            Arc::as_ptr(argument) as usize,
            context.let_scope,
        );
        if let Some(cached) = self.normalization.normalized_applications.get(&key)
            && cached.judgment_scope.as_ref().is_none_or(|scope| {
                context
                    .judgment_scope
                    .as_ref()
                    .is_some_and(|current| Arc::ptr_eq(scope, current))
            })
        {
            let whnf = cached.whnf.clone();
            self.normalization.whnf_used_conversion |= cached.used_conversion;
            if cached.judgment_scope.is_some()
                && let Some(tracker) = &mut self.diagnostics.cache_stats
            {
                tracker.stats.scoped_normalization_hits += 1;
            }
            self.tick()?;
            self.record_cache_hit(CacheKind::Normalization, false);
            return Ok(whnf);
        }

        let shape = self.conversion.shaped_conversions.prepare_whnf(term);
        if let Some(tracker) = &mut self.diagnostics.cache_stats
            && let Some(shape) = &shape
        {
            tracker.stats.normalization_storage.shape_lookup_rejections +=
                usize::from(shape.rejected_encoding());
            tracker.stats.normalization_storage.shape_lookup_misses +=
                usize::from(shape.missed_shape());
        }
        if let Some(shape) = &shape
            && let Some((result, used_conversion)) = self.conversion.shaped_conversions.normalized(
                shape,
                context.judgment_scope.as_ref(),
                context.let_scope,
            )
        {
            let whnf = result.clone();
            self.normalization.whnf_used_conversion |= used_conversion;
            self.tick()?;
            self.record_cache_hit(CacheKind::Normalization, true);
            return Ok(whnf);
        }

        let initial = self.budget.remaining;
        let outer_used_conversion = std::mem::take(&mut self.normalization.whnf_used_conversion);
        let outer_normalization = self
            .diagnostics
            .cache_stats
            .as_mut()
            .map(|tracker| tracker.begin_normalization_miss());
        let result = self.whnf_step_or_guard(term, context, None, non_neutral_spine);
        let used_conversion = self.normalization.whnf_used_conversion;
        self.normalization.whnf_used_conversion |= outer_used_conversion;
        let cost = initial - self.budget.remaining;
        if let Some((tracker, enclosing_steps)) = self
            .diagnostics
            .cache_stats
            .as_mut()
            .zip(outer_normalization)
        {
            tracker.normalization_miss(
                cost,
                enclosing_steps,
                result.is_ok(),
                context,
                term,
                || {
                    Some(
                        shape
                            .as_ref()
                            .and_then(|query| query.node())
                            .map_or(MissOperands::Application([function, argument]), |node| {
                                MissOperands::Shapes([node, 0])
                            }),
                    )
                },
            );
        }
        let whnf = result?;
        let shareable = cost >= 12
            && match application_head(&whnf) {
                // Conversion can inspect the types of free variables. A head
                // computed without conversion depends only on the expression.
                Expr::Sort(_) | Expr::LeanNat(..) | Expr::Global(_, _, _, None) => {
                    !used_conversion || (cost >= 32 && is_small_closed_term(term))
                }
                Expr::Var(_) | Expr::LeanProject(..) => !used_conversion,
                _ => false,
            };
        // Expensive results excluded from the ordinary application cache can
        // still be reused under the exact same local types and values.
        let scope =
            if self.normalization.scoped_normalization_admission && !shareable && cost >= 128 {
                context.judgment_scope.clone()
            } else {
                None
            };
        if (shareable || scope.is_some())
            && !self
                .normalization
                .normalized_applications
                .contains_key(&key)
        {
            if self.normalization.normalized_applications.len()
                == self.normalization.normalized_application_capacity
            {
                let oldest = self
                    .normalization
                    .application_order
                    .pop_front()
                    .expect("full application cache");
                self.normalization.normalized_applications.remove(&oldest);
                if let Some(tracker) = &mut self.diagnostics.cache_stats {
                    tracker.stats.normalization_storage.application_evictions += 1;
                }
            }
            self.normalization.application_order.push_back(key);
            self.normalization.normalized_applications.insert(
                key,
                CachedApplication {
                    _children: [function.clone(), argument.clone()],
                    whnf: whnf.clone(),
                    used_conversion: scope.is_some() && used_conversion,
                    judgment_scope: scope,
                },
            );
        }
        if cost >= 128
            && let Some(shape) = shape
        {
            self.conversion.shaped_conversions.remember_whnf(
                shape,
                term,
                &mut context.judgment_scope,
                context.let_scope,
                whnf.clone(),
                used_conversion,
            );
        }
        Ok(whnf)
    }

    pub(in crate::lowering::proofs) fn set_lean_universe_cache(
        &mut self,
        cache: Arc<Mutex<LeanUniverseCache>>,
    ) {
        self.lean.specialized_universes = cache;
    }

    pub(super) fn specialize_lean_instance(
        &mut self,
        body: &Arc<UniverseInstance>,
    ) -> KResult<Arc<Expr>> {
        let key = LeanUniverseKey::new(body);
        {
            let cache = self
                .lean
                .specialized_universes
                .lock()
                .expect("Lean universe cache");
            let cached = cache.entries.get(&key);
            if let Some(tracker) = &mut self.diagnostics.cache_stats {
                let stats = &mut tracker.stats.universe_specialization;
                stats.identity_lookups += usize::from(matches!(key, LeanUniverseKey::Instance(_)));
                stats.hits += usize::from(cached.is_some());
                stats.misses += usize::from(cached.is_none());
                stats.observe_cache(cache.entries.len(), cache.visits);
            }
            if let Some(cached) = cached {
                return Ok(cached.value.clone());
            }
        }
        let before = self.budget.remaining;
        let value = body
            .template
            .instantiate_lean_with(&body.levels, &mut |depth| {
                // Delayed instances can contain a deep, shared transparent body
                // that replay has already checked.
                if depth >= MAX_CHECKED_LEAN_TERM_DEPTH {
                    return Err(WHNF_DEPTH_LIMIT.into());
                }
                self.tick()
            });
        let visits = before - self.budget.remaining;
        if let Some(tracker) = &mut self.diagnostics.cache_stats {
            let stats = &mut tracker.stats.universe_specialization;
            stats.instantiation_steps += visits;
            stats.instantiation_failures += usize::from(value.is_err());
        }
        let value = Arc::new(value?);
        let mut cache = self
            .lean
            .specialized_universes
            .lock()
            .expect("Lean universe cache");
        let value = cache.remember(key, body, value, visits);
        if let Some(tracker) = &mut self.diagnostics.cache_stats {
            tracker
                .stats
                .universe_specialization
                .observe_cache(cache.entries.len(), cache.visits);
        }
        Ok(value)
    }

    // A raw opaque global or an undefined local cannot take a head step.
    // Inspect the spine once without rebuilding all of its left prefixes.
    pub(super) fn neutral_whnf_spine(
        &mut self,
        mut head: &Expr,
        context: &KernelContext,
    ) -> NeutralSpine {
        let mut width = 0;
        while let Expr::Apply(function, _) = head {
            width += 1;
            if width > self.normalization.whnf_depth || width > self.budget.remaining {
                #[cfg(test)]
                {
                    self.diagnostics.neutral_spine_visits += width;
                }
                return NeutralSpine::Inconclusive;
            }
            head = function;
        }
        #[cfg(test)]
        {
            self.diagnostics.neutral_spine_visits += width;
        }
        if width < 8 {
            return NeutralSpine::Inconclusive;
        }
        match head {
            Expr::Global(_, _, _, None) => NeutralSpine::Neutral(width),
            Expr::Var(id) if !context.local_definitions.contains_key(id) => {
                NeutralSpine::Neutral(width)
            }
            _ => NeutralSpine::NeedsNormalization,
        }
    }

    pub(super) fn whnf_step_or_guard(
        &mut self,
        term: &Expr,
        context: &mut KernelContext,
        suspend_fix: Option<&mut bool>,
        mut non_neutral_spine: bool,
    ) -> KResult<Expr> {
        let mut current = Cow::Borrowed(term);
        loop {
            let known_prefix = std::mem::take(&mut non_neutral_spine);
            let mut term = current.as_ref();
            self.tick()?;
            while let Expr::Global(_, _, _, Some(body)) = term {
                self.tick()?;
                term = body;
            }
            if self.normalization.closed_boolean_evaluation.is_some()
                && let Some(value) = self.evaluate_closed_boolean_program(term)
            {
                return Ok(value);
            }
            if self.normalization.symbolic_natural_comparison == SymbolicNaturalComparison::Reducing
            {
                if let Some((operation, left, right)) = self.projected_natural_call(term, true) {
                    return self.symbolic_natural_application(operation, left, right, context);
                }
            } else if self.lean.projected_natural_operations.is_some()
                && let Some(value) = self.compute_projected_natural_value(term, context)?
            {
                return Ok(value);
            }
            let mut normalized_major = None;
            if self.policy.reduce_two_branch_recursors
                && let Some(recursor) = TwoBranchRecursor::from_application(term)
            {
                // Even when the motive is discarded, validate the delayed
                // universe substitution as the ordinary head reduction does.
                if let Expr::LeanUniverseInstance(instance) = recursor.body {
                    self.specialize_lean_instance(instance)?;
                }
                let major = self.whnf_from(
                    recursor.major,
                    context,
                    LeanNormalizationCall::EliminatorMajor,
                )?;
                if let Some((branch, field)) = recursor.select(&major) {
                    if let Some(field) = field {
                        let applied = Expr::Apply(branch.clone(), field.clone());
                        return self.whnf_from(
                            &applied,
                            context,
                            LeanNormalizationCall::EliminatorBranch,
                        );
                    }
                    return self.whnf_from(
                        branch,
                        context,
                        LeanNormalizationCall::EliminatorBranch,
                    );
                }
                // An unresolved major still uses ordinary β/ι reduction.
                // Reuse its WHNF in the same context rather than repeating it.
                normalized_major = Some(Arc::new(major));
            }
            return match term {
                Expr::Var(id) if let Some(value) = context.local_definitions.get(id).cloned() => {
                    self.whnf_in(&value, context)
                }
                Expr::LeanUniverseInstance(body) => {
                    let instantiated = self.specialize_lean_instance(body)?;
                    self.whnf_in(&instantiated, context)
                }
                Expr::Project(t, i) => {
                    let t =
                        self.whnf_from(t, context, LeanNormalizationCall::ProjectionReceiver)?;
                    if let Expr::Tuple(ts) = &t {
                        self.whnf_in(ts.get(*i).ok_or("tuple projection out of bounds")?, context)
                    } else {
                        Ok(Expr::Project(Box::new(t), *i))
                    }
                }
                // Proof-only projections support elimination into Prop. Leave
                // them opaque during reduction, even before inference runs.
                Expr::LeanProject(_, _, info) if info.proof_only => Ok(term.clone()),
                Expr::LeanProject(t, field, info) => {
                    let t =
                        self.whnf_from(t, context, LeanNormalizationCall::ProjectionReceiver)?;
                    let (head, args) = spine(&t);
                    if matches!(head, Expr::Global(name, _, _, None) if *name == info.constructor)
                        && args.len() == info.parameters + info.fields
                        && *field < info.fields
                    {
                        return self.whnf_in(args[info.parameters + field], context);
                    }
                    Ok(Expr::LeanProject(Box::new(t), *field, info.clone()))
                }
                Expr::Eliminate(e) => {
                    let scrutinee = self.whnf_from(
                        &e.scrutinee,
                        context,
                        LeanNormalizationCall::EliminatorMajor,
                    )?;
                    let (head, args) = spine(&scrutinee);
                    let expanded;
                    let (head, args) = if let Expr::LeanNat(digits, info) = &scrutinee {
                        expanded = natural_constructor(digits, info);
                        spine(&expanded)
                    } else {
                        (head, args)
                    };
                    if let Expr::Global(name, _, _, None) = head
                        && let Some(index) = e.constructors.iter().position(|(n, _)| n == name)
                    {
                        let mut branch = e
                            .branches
                            .get(index)
                            .ok_or("missing elimination branch")?
                            .clone();
                        for arg in args.iter().skip(e.parameters) {
                            branch = apply(branch, (*arg).clone());
                        }
                        if self.lean.lean_structures.is_some() {
                            // Selection has finished. Keep normalizing its
                            // head in the current frame just as after beta.
                            current = Cow::Owned(branch);
                            continue;
                        }
                        return self.whnf_from(
                            &branch,
                            context,
                            LeanNormalizationCall::EliminatorBranch,
                        );
                    }
                    if let Some(branch) = self.lean_structure_branch(e, &scrutinee) {
                        current = Cow::Owned(branch);
                        continue;
                    }
                    // Matching indices make the major premise convertible to
                    // the fieldless constructor by proof irrelevance.
                    if let Some(pairs) = &e.lean_k {
                        let mut matches = true;
                        for (constructor_index, major_index) in pairs {
                            if !self.equal_in(constructor_index, major_index, context)? {
                                matches = false;
                                break;
                            }
                        }
                        if matches {
                            let [branch] = e.branches.as_slice() else {
                                return Err("invalid Lean K elimination branch".into());
                            };
                            current = Cow::Owned(branch.clone());
                            continue;
                        }
                    }
                    let mut e = (**e).clone();
                    e.scrutinee = Box::new(scrutinee);
                    Ok(Expr::Eliminate(Box::new(e)))
                }
                Expr::Let(v, _, value, body) => {
                    let reduced = self.substitute_for_reduction(body, *v, value);
                    self.whnf_in(&reduced, context)
                }
                Expr::Apply(f, a) => {
                    let a = normalized_major.as_ref().unwrap_or(a);
                    let non_neutral_prefix = if known_prefix {
                        // The left prefixes have the same head in this context.
                        true
                    } else if self.lean.lean_structures.is_some()
                        && matches!(f.as_ref(), Expr::Apply(..))
                    {
                        match self.neutral_whnf_spine(term, context) {
                            NeutralSpine::Neutral(width) => {
                                // The initial visit was charged above. Each left
                                // edge replaces one ordinary nested WHNF visit.
                                self.budget.remaining -= width;
                                return Ok(term.clone());
                            }
                            NeutralSpine::NeedsNormalization => true,
                            NeutralSpine::Inconclusive => false,
                        }
                    } else {
                        false
                    };
                    let f = self.whnf_from_prefix(
                        f,
                        context,
                        LeanNormalizationCall::ApplicationFunction,
                        non_neutral_prefix,
                    )?;
                    if let Expr::Lambda(v, _, body) = f {
                        // Continue head reduction in the same frame after beta.
                        current = Cow::Owned(match &mut self.normalization.absent_in_beta_bodies {
                            Some(absent) => absent.substitute(
                                body,
                                v,
                                a,
                                self.normalization.batch_reduction_captures,
                            ),
                            None => Substitution::<false>::new_shared(v, a, false, None)
                                .batch_captures(self.normalization.batch_reduction_captures)
                                .run(&body)
                                .unwrap_or_else(|| body.as_ref().clone()),
                        });
                        continue;
                    } else {
                        let app = Expr::Apply(Arc::new(f), a.clone());
                        let (head, args) = spine(&app);
                        if let Expr::LeanNatOperation(info) = head
                            && let [left, right] = args.as_slice()
                        {
                            if self.normalization.symbolic_natural_comparison
                                == SymbolicNaturalComparison::Reducing
                                && matches!(
                                    info.function,
                                    NaturalFunction::Add
                                        | NaturalFunction::Subtract
                                        | NaturalFunction::Multiply
                                )
                            {
                                return self.symbolic_natural_application(
                                    info.clone(),
                                    left,
                                    right,
                                    context,
                                );
                            }
                            if info.function == NaturalFunction::ReduceBody {
                                if let Some(value) =
                                    self.evaluate_natural_program(left, right, info, context)
                                {
                                    return Ok(value);
                                }
                            } else if let Some(value) =
                                self.compute_natural_values(left, right, info, context)?
                            {
                                self.record_natural_computation(info.function);
                                return Ok(value);
                            }
                            let ordinary = apply(
                                apply(info.body.as_ref().clone(), (*left).clone()),
                                (*right).clone(),
                            );
                            return self.whnf_in(&ordinary, context);
                        }
                        if let Expr::LeanQuotElim(kind, constructor, _, _) = head {
                            let minor_major = match (kind, args.as_slice()) {
                                (QuotientElimination::Lift, [_, _, _, minor, _, major])
                                | (QuotientElimination::Induction, [_, _, _, minor, major]) => {
                                    Some((*minor, *major))
                                }
                                _ => None,
                            };
                            if let Some((minor, major)) = minor_major {
                                let major = self.whnf_in(major, context)?;
                                let (head, fields) = spine(&major);
                                if matches!(head, Expr::Global(name, _, _, None) if name == &**constructor)
                                    && let [_, _, representative] = fields.as_slice()
                                {
                                    return self.whnf_in(
                                        &apply(minor.clone(), (*representative).clone()),
                                        context,
                                    );
                                }
                            }
                        }
                        if let Expr::LeanNestedRec(group, member, level) = head
                            && let Some(reduced) =
                                self.reduce_nested(group, *member, level, &args, context)?
                        {
                            return self.whnf_in(&reduced, context);
                        }
                        if let Expr::Fix(..) = head {
                            if let Some(suspend) = suspend_fix {
                                *suspend = true;
                                return Ok(app);
                            }
                            let reduced = self.whnf_inner_fix(&app, head, args, context)?;
                            return Ok(reduced.unwrap_or(app));
                        }
                        Ok(app)
                    }
                }
                _ => Ok(term.clone()),
            };
        }
    }
    pub(super) fn whnf_inner_fix(
        &mut self,
        application: &Expr,
        head: &Expr,
        args: Vec<&Expr>,
        context: &mut KernelContext,
    ) -> KResult<Option<Expr>> {
        if self.normalization.symbolic_natural_comparison == SymbolicNaturalComparison::Reducing {
            return self.unfold_inner_fix(head, args, context);
        }
        if let FixNormalization::Pending { lookup_only } = self.normalization.fix_normalization
            && self.checking_steps_used() >= FIX_NORMALIZATION_START_STEPS
        {
            let mut cache = ShapeConversions::with_node_limit(FIX_NORMALIZATION_SHAPES);
            if lookup_only {
                cache.enable_lookup_only_normalization();
            }
            self.normalization.fix_normalization = FixNormalization::Active(Box::new(cache));
        }
        let FixNormalization::Active(cache) = &mut self.normalization.fix_normalization else {
            return self.unfold_inner_fix(head, args, context);
        };
        // This is the exact application after its function exposed a Fix.
        // The outer application cache saw the original function expression.
        let query = cache.prepare_whnf(application);
        if let Some(stats) = &mut self.diagnostics.cache_stats {
            stats.stats.fix_normalization_queries += 1;
        }
        if let Some(query) = &query
            && let Some((value, used_conversion)) =
                cache.normalized(query, context.judgment_scope.as_ref(), context.let_scope)
        {
            let value = value.clone();
            self.tick()?;
            self.normalization.whnf_used_conversion |= used_conversion;
            if let Some(stats) = &mut self.diagnostics.cache_stats {
                stats.stats.fix_normalization_hits += 1;
            }
            return Ok(Some(value));
        }

        let initial = self.budget.remaining;
        let enclosing_conversion = std::mem::take(&mut self.normalization.whnf_used_conversion);
        let result = self.unfold_inner_fix(head, args, context);
        let used_conversion = self.normalization.whnf_used_conversion;
        self.normalization.whnf_used_conversion |= enclosing_conversion;
        if let Ok(Some(value)) = &result
            && initial - self.budget.remaining >= 128
            && let Some(query) = query
            && let FixNormalization::Active(cache) = &mut self.normalization.fix_normalization
        {
            cache.remember_whnf(
                query,
                application,
                &mut context.judgment_scope,
                context.let_scope,
                value.clone(),
                used_conversion,
            );
        }
        result
    }

    pub(super) fn unfold_inner_fix(
        &mut self,
        head: &Expr,
        args: Vec<&Expr>,
        context: &mut KernelContext,
    ) -> KResult<Option<Expr>> {
        let Expr::Fix(binder, _, body) = head else {
            unreachable!("structural application has a fixpoint head");
        };
        let index = self.checked_structural_index(*binder, body)?;
        let Some(argument) = args.get(index) else {
            return Ok(None);
        };
        let argument = if self.normalization.iterate_lean_structural_guards {
            self.whnf_structural_guard(argument, context)?
        } else {
            self.whnf_from(
                argument,
                context,
                LeanNormalizationCall::FixGuard {
                    binder: *binder,
                    argument: index,
                },
            )?
        };
        self.unfold_with_guard(head, args, index, argument, context)
    }

    // Only the chain of structural guard calls moves to the worklist.
    // Other recursive normalization still uses the normal depth budget.
    pub(super) fn whnf_structural_guard(
        &mut self,
        argument: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        self.normalization.whnf_depth = self
            .normalization
            .whnf_depth
            .checked_sub(1)
            .ok_or(WHNF_DEPTH_LIMIT)?;
        let result = self.whnf_structural_guard_chain(argument, context);
        self.normalization.whnf_depth += 1;
        result
    }

    pub(super) fn whnf_structural_guard_chain(
        &mut self,
        argument: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        const MAX_PENDING_GUARDS: usize = 8_192;
        let mut pending = Vec::new();
        let mut suspend = false;
        let mut head = self.whnf_step_or_guard(argument, context, Some(&mut suspend), false)?;
        while suspend {
            let (fix, args) = spine(&head);
            let Expr::Fix(binder, _, body) = fix else {
                unreachable!("suspended a fixpoint application");
            };
            let index = self.checked_structural_index(*binder, body)?;
            let Some(guard) = args.get(index) else {
                break;
            };
            let guard = (*guard).clone();
            if pending.len() == MAX_PENDING_GUARDS {
                return Err(WHNF_DEPTH_LIMIT.into());
            }
            pending.push((head, index));
            suspend = false;
            head = self.whnf_step_or_guard(&guard, context, Some(&mut suspend), false)?;
        }

        while let Some((application, index)) = pending.pop() {
            let (fix, args) = spine(&application);
            head = self
                .unfold_with_guard(fix, args, index, head, context)?
                .unwrap_or(application);
        }
        Ok(head)
    }

    pub(super) fn unfold_with_guard(
        &mut self,
        head: &Expr,
        args: Vec<&Expr>,
        index: usize,
        argument: Expr,
        context: &mut KernelContext,
    ) -> KResult<Option<Expr>> {
        let Expr::Fix(_, _, body) = head else {
            unreachable!("structural application has a fixpoint head");
        };
        if !self.can_unfold_fix(index, body, &argument) {
            return Ok(None);
        }
        let mut value = self.substitute_fix(head, self.normalization.batch_reduction_captures);
        for (position, parameter) in args.into_iter().enumerate() {
            let parameter = if position == index {
                argument.clone()
            } else {
                parameter.clone()
            };
            value = apply(value, parameter);
        }
        self.whnf_from(&value, context, LeanNormalizationCall::UnfoldedFix)
            .map(Some)
    }

    pub(super) fn substitute_fix(&mut self, head: &Expr, batch_captures: bool) -> Expr {
        let Expr::Fix(variable, ty, body) = head else {
            unreachable!("structural unfolding starts at a fixpoint");
        };
        let variable = *variable;
        let ordinary = || {
            Substitution::<false>::new(variable, head, false, None)
                .batch_captures(batch_captures)
                .run(body)
                .unwrap_or_else(|| body.as_ref().clone())
        };
        let Some(cache) = &mut self.normalization.fix_substitutions else {
            return ordinary();
        };
        let key = (variable, Arc::as_ptr(ty), Arc::as_ptr(body), batch_captures);
        if let Some(saved) = cache.entries.get(&key) {
            if let Some((result, visits)) = &saved.result {
                if let Some(tracker) = &mut self.diagnostics.cache_stats {
                    tracker.stats.fix_substitution_hits += 1;
                    tracker.stats.fix_substitution_skipped_visits = tracker
                        .stats
                        .fix_substitution_skipped_visits
                        .saturating_add(*visits);
                }
                return result.clone();
            }
            return ordinary();
        }
        if cache.entries.len() == 32 {
            return ordinary();
        }

        // Count actual substitution visits, with no absence-cache behavior.
        let mut substitution =
            Substitution::<true>::new(variable, head, false, None).batch_captures(batch_captures);
        let result = substitution
            .run(body)
            .unwrap_or_else(|| body.as_ref().clone());
        // The existing bounded scan walks at most 4096 syntax nodes. Record a
        // negative entry for outsize results to avoid repeating this scan.
        let saved = variable_candidates(&result)
            .is_some()
            .then(|| (result.clone(), substitution.visits));
        if let Some(tracker) = &mut self.diagnostics.cache_stats {
            tracker.stats.fix_substitution_admitted += usize::from(saved.is_some());
            tracker.stats.fix_substitution_oversize += usize::from(saved.is_none());
        }
        cache.entries.insert(
            key,
            FixSubstitution {
                _type: Arc::downgrade(ty),
                _body: Arc::downgrade(body),
                result: saved,
            },
        );
        result
    }

    pub(super) fn substitute_for_reduction(
        &self,
        term: &Expr,
        variable: u64,
        value: &Expr,
    ) -> Expr {
        self.substitute_with_capture_footprints(
            term,
            variable,
            value,
            self.normalization.batch_reduction_captures,
        )
    }

    pub(super) fn substitute_with_capture_footprints(
        &self,
        term: &Expr,
        variable: u64,
        value: &Expr,
        batch: bool,
    ) -> Expr {
        let mut substitution =
            Substitution::<false>::new(variable, value, false, None).batch_captures(batch);
        substitution.capture_footprints = self
            .normalization
            .absent_in_beta_bodies
            .as_ref()
            .map(|cache| &cache.capture_footprints);
        substitution.run(term).unwrap_or_else(|| term.clone())
    }

    pub(super) fn checked_structural_index(
        &mut self,
        binder: u64,
        body: &Arc<Expr>,
    ) -> KResult<usize> {
        const CAPACITY: usize = 1024;
        let key = (binder, Arc::as_ptr(body));
        if let Some((_, index)) = self.normalization.fix_indices.get(&key) {
            if let Some(tracker) = &mut self.diagnostics.cache_stats {
                tracker.stats.structural_guard_reuses += 1;
            }
            return Ok(*index);
        }
        if let Some(tracker) = &mut self.diagnostics.cache_stats {
            tracker.stats.structural_guard_checks += 1;
        }
        let index = structural_index(binder, body)?;
        if self.normalization.fix_indices.len() < CAPACITY {
            // Retain the allocation identity if the body is later dropped.
            // The guard only depends on the binder and the immutable body.
            self.normalization
                .fix_indices
                .insert(key, (Arc::downgrade(body), index));
        }
        Ok(index)
    }

    pub(super) fn can_unfold_fix(&self, index: usize, mut body: &Expr, major: &Expr) -> bool {
        let head = application_head(major);
        if !matches!(head, Expr::Global(_, _, _, None) | Expr::LeanNat(..)) {
            return false;
        }
        if self.lean.lean_structures.is_none() {
            return true;
        }

        // A replay-derived recursor can compute only on a constructor of its
        // major premise. Opaque proofs can be convertible to neutral proofs,
        // so unfolding just because an opaque head is a global is too eager.
        let mut binder = None;
        let mut position = 0;
        while let Expr::Lambda(id, _, rest) = body {
            if position == index {
                binder = Some(*id);
            }
            position += 1;
            body = rest;
        }
        let Expr::Eliminate(elimination) = body else {
            return true;
        };
        if !matches!(elimination.scrutinee.as_ref(), Expr::Var(id) if Some(*id) == binder) {
            return true;
        }
        match head {
            Expr::Global(name, _, _, None) => elimination
                .constructors
                .iter()
                .any(|(ctor, _)| ctor == name),
            Expr::LeanNat(_, info) => {
                matches!((&info.family, elimination.family.as_ref()),
                    (Expr::Global(name, _, _, _), Expr::Global(family, _, _, _)) if name == family)
            }
            _ => unreachable!("possible constructor head"),
        }
    }

    pub(super) fn lean_structure_branch(
        &self,
        elimination: &Elimination,
        scrutinee: &Expr,
    ) -> Option<Expr> {
        let [(constructor, _)] = elimination.constructors.as_slice() else {
            return None;
        };
        let [branch] = elimination.branches.as_slice() else {
            return None;
        };
        let Expr::Global(family, levels, _, None) = elimination.family.as_ref() else {
            return None;
        };
        let info = self.lean.lean_structures.as_ref()?.get(constructor)?;
        if info.family != *family
            || info.universes.len() != levels.len()
            || info.parameters != elimination.parameters
        {
            return None;
        }

        // A checked data structure is definitionally equal to its constructor
        // applied to the projections, even when the scrutinee is neutral.
        Some((0..info.fields).fold(branch.clone(), |branch, index| {
            apply(
                branch,
                Expr::LeanProject(Box::new(scrutinee.clone()), index, info.clone()),
            )
        }))
    }

    pub(super) fn evaluate_closed_boolean_program(&mut self, term: &Expr) -> Option<Expr> {
        let evaluation = self.normalization.closed_boolean_evaluation.as_ref()?;
        if self.budget.remaining < 32
            || !ClosedBooleanProgram::is_decision_application(term, &evaluation.program.decision)
        {
            return None;
        }
        let allowance = evaluation
            .remaining
            .min(ClosedBooleanEvaluation::MAX_CALL_STEPS);
        if allowance == 0 {
            return None;
        }

        // The closure evaluator neither consults the local context nor
        // caches a partial result. A forced free variable leaves this probe
        // incomplete and ordinary weak-head normalization can continue.
        let constructors = evaluation.program.constructors.clone();
        let previous = std::mem::replace(&mut self.budget.remaining, allowance);
        let value = natural_reduction::boolean_value(self, term, &constructors);
        let spent = allowance - self.budget.remaining;
        self.budget.remaining = previous;
        self.normalization
            .closed_boolean_evaluation
            .as_mut()
            .expect("active Boolean evaluation")
            .remaining -= spent;
        self.tick().ok()?;
        value
    }

    pub(super) fn evaluate_natural_program(
        &mut self,
        left: &Expr,
        right: &Expr,
        info: &Arc<NaturalOperation>,
        context: &mut KernelContext,
    ) -> Option<Expr> {
        // Close the operands using ordinary normalization. Only the checked
        // program and these numerals go into the closure evaluator.
        let operand_budget = (self.budget.remaining / 8).min(1024);
        let reserved = self.reserve_checking_steps(operand_budget);
        let operands = (|| {
            let left = self.natural_digits(left, &info.naturals, context).ok()??;
            let right = self.natural_digits(right, &info.naturals, context).ok()??;
            Some((left, right))
        })();
        self.release_checking_steps(reserved);
        let (left, right) = operands?;
        let inputs = (left, right);
        let results = info.closed_results.get_or_init(Mutex::default);
        let cached = results
            .lock()
            .expect("natural program results")
            .values
            .get(&inputs)
            .cloned();
        if let Some(digits) = cached {
            self.tick().ok()?;
            self.normalization.natural_programs.hits += 1;
            return Some(Expr::LeanNat(digits, info.naturals.clone()));
        }

        // Explicit replay budgets still bound all transitions. Under a
        // default budget, use a separate finite allowance for this evaluator,
        // which counts variable and application transitions as well as reductions.
        let ordinary_fuel = self.budget.remaining.saturating_sub(1024);
        if ordinary_fuel == 0 {
            return None;
        }
        let allowance = self
            .normalization
            .natural_programs
            .remaining
            .unwrap_or(ordinary_fuel)
            .min(NaturalPrograms::MAX_CALL_FUEL);
        if allowance == 0 {
            return None;
        }
        let numeric = |digits: &Arc<str>| Expr::LeanNat(digits.clone(), info.naturals.clone());
        let term = apply(
            apply(info.body.as_ref().clone(), numeric(&inputs.0)),
            numeric(&inputs.1),
        );
        let previous = std::mem::replace(&mut self.budget.remaining, allowance);
        let result = natural_reduction::natural_value(self, &term, info.naturals.clone());
        let used = allowance - self.budget.remaining;
        self.budget.remaining = previous;
        self.normalization.natural_programs.transitions += used;
        if let Some(pool) = &mut self.normalization.natural_programs.remaining {
            *pool -= used;
            self.tick().ok()?;
        } else {
            self.budget.remaining -= used;
        }
        if let Some(Expr::LeanNat(digits, _)) = &result {
            results
                .lock()
                .expect("natural program results")
                .remember(inputs, digits.clone());
        }
        result
    }

    pub(super) fn unfold_partial_natural_program(term: &Expr) -> Option<Expr> {
        let (head, argument) = match term {
            Expr::Apply(function, argument) => (function.as_ref(), Some(argument.as_ref())),
            head => (head, None),
        };
        let Expr::LeanNatOperation(info) = head else {
            return None;
        };
        if !matches!(
            info.function,
            NaturalFunction::ReduceBody | NaturalFunction::Divide | NaturalFunction::Remainder
        ) {
            return None;
        }
        let body = info.body.as_ref().clone();
        Some(match argument {
            Some(argument) => apply(body, argument.clone()),
            None => body,
        })
    }

    pub(super) fn projected_natural_call<'a>(
        &self,
        term: &'a Expr,
        symbolic: bool,
    ) -> Option<(Arc<NaturalOperation>, &'a Expr, &'a Expr)> {
        let Expr::Apply(projected, outer) = term else {
            return None;
        };
        let Expr::LeanProject(receiver, field, projection) = projected.as_ref() else {
            return None;
        };
        let Expr::Apply(prefix, major) = receiver.as_ref() else {
            return None;
        };
        let family = if symbolic {
            None
        } else if let Expr::LeanNat(digits, family) = major.as_ref()
            && digits.len() >= 4
        {
            Some(family)
        } else {
            return None;
        };
        let pattern = self
            .lean
            .projected_natural_operations
            .as_ref()?
            .iter()
            .find(|pattern| {
                family.is_none_or(|family| Arc::ptr_eq(family, &pattern.operation.naturals))
                    && pattern.matches(prefix, projection, *field)
            })?;
        Some(if pattern.major_is_left {
            (pattern.operation.clone(), major, outer)
        } else {
            (pattern.operation.clone(), outer, major)
        })
    }

    pub(super) fn compute_projected_natural_value(
        &mut self,
        term: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Option<Expr>> {
        let Some((operation, left, right)) = self.projected_natural_call(term, false) else {
            return Ok(None);
        };
        self.compute_natural_values(left, right, &operation, context)
    }

    pub(super) fn symbolic_natural_application(
        &mut self,
        operation: Arc<NaturalOperation>,
        left: &Expr,
        right: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        let left = self.whnf_in(left, context)?;
        let right = self.whnf_in(right, context)?;
        let right_digits =
            self.natural_digits_from_head(Cow::Borrowed(&right), &operation.naturals, context)?;
        // Lean replay verifies these two equations before registering the
        // operations. Keeping the other open applications also preserves
        // their defining body for ordinary reduction.
        if matches!(
            operation.function,
            NaturalFunction::Add | NaturalFunction::Subtract
        ) && right_digits.as_deref() == Some("0")
        {
            return Ok(left);
        }
        if let Some(right_digits) = right_digits
            && let Some(left_digits) =
                self.natural_digits_from_head(Cow::Borrowed(&left), &operation.naturals, context)?
            && let Some(value) = operation.compute(&left_digits, &right_digits)
        {
            return Ok(value);
        }
        Ok(apply(apply(Expr::LeanNatOperation(operation), left), right))
    }

    pub(super) fn compare_symbolic_naturals(
        &mut self,
        a: &Expr,
        b: &Expr,
        context: &mut KernelContext,
    ) -> KResult<bool> {
        self.normalization.symbolic_natural_comparison = SymbolicNaturalComparison::Reducing;
        let normalized = self
            .whnf_in(a, context)
            .and_then(|a| Ok((a, self.whnf_in(b, context)?)));
        self.normalization.symbolic_natural_comparison = SymbolicNaturalComparison::Comparing;
        let (a, b) = normalized?;
        const SYNTAX_LIMIT: usize = 512;
        let mut syntax = SyntaxComparison::new(SYNTAX_LIMIT, None);
        let identical = syntax.equal(&a, &b);
        self.budget.remaining = self
            .budget
            .remaining
            .checked_sub(SYNTAX_LIMIT - syntax.remaining)
            .ok_or(CHECKING_STEP_LIMIT)?;
        if identical {
            return Ok(true);
        }
        let (left, la) = spine(&a);
        let (right, ra) = spine(&b);
        if let (Expr::LeanNatOperation(left), Expr::LeanNatOperation(right), [a, b], [c, d]) =
            (left, right, la.as_slice(), ra.as_slice())
            && Arc::ptr_eq(left, right)
        {
            // Congruence of the same checked operation requires convertible
            // operands, even when all of the arguments are open.
            return Ok(self.equal_in(a, c, context)? && self.equal_in(b, d, context)?);
        }
        self.equal_in(&a, &b, context)
    }

    pub(super) fn compute_natural_values(
        &mut self,
        left: &Expr,
        right: &Expr,
        info: &NaturalOperation,
        context: &mut KernelContext,
    ) -> KResult<Option<Expr>> {
        // Preserve fuel for ordinary reduction when an operand is open.
        const WIDE_COMPARISON_PROBE: usize = 16_384;
        let shared_operand = info.function == NaturalFunction::Equal && std::ptr::eq(left, right);
        let nested = self.normalization.in_natural_probe;
        let allowance = if nested {
            // An enclosing arithmetic probe already reserved the outside fuel.
            self.budget.remaining
        } else {
            let cap = if shared_operand {
                WIDE_COMPARISON_PROBE
            } else {
                1024
            };
            (self.budget.remaining / 8).min(cap)
        };
        if allowance == 0 {
            return Ok(None);
        }

        let mut left_digits = None;
        let mut reused_left = false;
        let mut compute = |kernel: &mut Self| -> KResult<Option<Expr>> {
            reused_left = left_digits.is_some();
            if !reused_left {
                left_digits = kernel.natural_digits(left, &info.naturals, context)?;
            }
            let Some(left) = left_digits.as_deref() else {
                return Ok(None);
            };
            if shared_operand {
                return Ok(info.compute(left, left));
            }
            if info.function == NaturalFunction::LessEqual && left == "0" {
                return Ok(info.booleans.as_ref().map(|(_, yes)| yes.clone()));
            }
            let Some(right) = kernel.natural_digits(right, &info.naturals, context)? else {
                return Ok(None);
            };
            Ok(info.compute(left, &right))
        };
        self.normalization.in_natural_probe = true;
        let result = self.with_limited_checking(allowance, &mut compute);
        let wider = (self.budget.remaining / 8).min(WIDE_COMPARISON_PROBE);
        // The shorter probe ran out of fuel while recognizing a numeral.
        // Keep the same checked comparison and reuse a completed left operand.
        let result = if !nested
            && wider > allowance
            && self.normalization.natural_programs.remaining.is_some()
            && matches!(
                info.function,
                NaturalFunction::Equal | NaturalFunction::LessEqual
            )
            && result
                .as_ref()
                .is_err_and(|error| error == CHECKING_STEP_LIMIT)
        {
            let before = self.budget.remaining;
            let result = self.with_limited_checking(wider, compute);
            let completed = matches!(&result, Ok(Some(_)));
            let steps = before - self.budget.remaining;
            if completed {
                self.normalization
                    .completed_natural_comparison_extension_steps += steps;
            }
            if let Some(tracker) = &mut self.diagnostics.cache_stats {
                tracker
                    .stats
                    .natural_comparisons
                    .record_extension(completed, reused_left, steps);
            }
            result
        } else {
            result
        };
        self.normalization.in_natural_probe = nested;
        match result {
            Err(error)
                if error == WHNF_DEPTH_LIMIT
                    || error == CONVERSION_DEPTH_LIMIT
                    || error == CHECKING_STEP_LIMIT =>
            {
                Ok(None)
            }
            other => other,
        }
    }

    pub(super) fn natural_digits(
        &mut self,
        term: &Expr,
        info: &NaturalNumbers,
        context: &mut KernelContext,
    ) -> KResult<Option<Arc<str>>> {
        let head = self.whnf_from(term, context, LeanNormalizationCall::NaturalOperand)?;
        self.natural_digits_from_head(Cow::Owned(head), info, context)
    }

    pub(super) fn natural_digits_from_head(
        &mut self,
        mut term: Cow<'_, Expr>,
        info: &NaturalNumbers,
        context: &mut KernelContext,
    ) -> KResult<Option<Arc<str>>> {
        let mut offset = 0;
        loop {
            if let Expr::LeanNat(digits, _) = term.as_ref() {
                return Ok(Some(decimal_offset(digits, offset)));
            }
            if !is_natural_constructor(&term, info) {
                return Ok(None);
            }
            let (_, args) = spine(&term);
            let [predecessor] = args.as_slice() else {
                return Ok(Some(offset.to_string().into()));
            };
            offset += 1;
            term = Cow::Owned(self.whnf_from(
                predecessor,
                context,
                LeanNormalizationCall::NaturalOperand,
            )?);
        }
    }

    pub(super) fn compare_natural_constructor_spine(
        &mut self,
        literal: &str,
        naturals: &NaturalNumbers,
        constructor: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Option<bool>> {
        // This is a shortcut for a numeral represented by many successors.
        // Leave enough fuel for the ordinary comparison if the tail is open.
        let allowance = (self.budget.remaining / 8).min(65_536);
        let reserved = self.reserve_checking_steps(allowance);
        let result = self.natural_digits_from_head(Cow::Borrowed(constructor), naturals, context);
        self.release_checking_steps(reserved);
        match result {
            Ok(digits) => Ok(digits.map(|digits| digits.as_ref() == literal)),
            Err(error)
                if matches!(
                    error.as_str(),
                    WHNF_DEPTH_LIMIT | CONVERSION_DEPTH_LIMIT | CHECKING_STEP_LIMIT
                ) =>
            {
                Ok(None)
            }
            Err(error) => Err(error),
        }
    }

    pub(super) fn reduce_nested(
        &mut self,
        group: &Arc<NestedRecursors>,
        member: usize,
        level: &Level,
        args: &[&Expr],
        context: &mut KernelContext,
    ) -> KResult<Option<Expr>> {
        let Some(major) = args.get(group.prefix_arity) else {
            return Ok(None);
        };
        let major = self.whnf_in(major, context)?;
        let (head, fields) = spine(&major);
        let Expr::Global(name, _, _, None) = head else {
            return Ok(None);
        };
        let member = group
            .members
            .get(member)
            .ok_or("invalid nested recursor member")?;
        let Some(rule) = member.constructors.iter().find(|rule| &rule.name == name) else {
            return Ok(None);
        };
        if fields.len() != rule.parameters + rule.fields {
            return Ok(None);
        }
        let fields = &fields[rule.parameters..];
        let mut body = args[rule.minor].clone();
        for field in fields {
            body = apply(body, (*field).clone());
        }
        // The only recursive calls in the derived rules use constructor
        // fields. Their target member is fixed by the field's checked type.
        for &(field, target) in &rule.recursive_fields {
            let mut recurrence = Expr::LeanNestedRec(group.clone(), target, level.clone());
            for argument in &args[..group.prefix_arity] {
                recurrence = apply(recurrence, (*argument).clone());
            }
            body = apply(body, apply(recurrence, fields[field].clone()));
        }
        for argument in &args[group.prefix_arity + 1..] {
            body = apply(body, (*argument).clone());
        }
        Ok(Some(body))
    }
}
