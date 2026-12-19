//! Sort checking, bidirectional checking, and type inference.
use super::*;

impl Kernel {
    pub fn sort(&mut self, term: &Expr, context: &mut KernelContext) -> KResult<Sort> {
        let ty = self.infer(term, context)?;
        match self.whnf_in(&ty, context)? {
            Expr::Sort(s) => Ok(s),
            _ => Err("expected a type or proposition (sort mismatch)".into()),
        }
    }
    pub(super) fn enable_checked_term_cache(&mut self) {
        self.conversion.checked_terms = Some(CheckedTerms {
            entries: BTreeSet::new(),
            remaining_nodes: 1_048_576,
            conversions: HashMap::new(),
            conversion_count: 0,
            remaining_conversion_nodes: 2_097_152,
            entry_signatures: HashSet::new(),
        });
    }

    pub fn check(&mut self, term: &Expr, ty: &Expr, context: &mut KernelContext) -> KResult<()> {
        let result = self.check_with_cache(term, ty, context);
        if result
            .as_ref()
            .is_err_and(|error| error == CHECKING_STEP_LIMIT)
        {
            self.trace_checking_fuel(LeanCheckingFuelCall::Check, context, &[term, ty]);
        }
        result
    }

    pub(super) fn check_with_cache(
        &mut self,
        term: &Expr,
        ty: &Expr,
        context: &mut KernelContext,
    ) -> KResult<()> {
        if self.conversion.checked_terms.is_none()
            || !matches!(term, Expr::Apply(..) | Expr::Lambda(..))
        {
            return self.check_inner(term, ty, context);
        }
        let canonical = self.lookup_canonical_judgment(JudgmentKind::Checking, term, ty, context);
        if matches!(canonical, Some(CanonicalLookup::Hit)) {
            self.tick()?;
            self.conversion
                .judgment_key_search
                .record_hit(JudgmentKind::Checking);
            self.record_cache_hit(CacheKind::Checking, false);
            return Ok(());
        }
        let had_entries = canonical.is_none()
            && self
                .conversion
                .checked_terms
                .as_ref()
                .is_some_and(|cache| !cache.entries.is_empty());
        // Let adaptive searches see every lookup until their visit budget settles.
        let signature = (had_entries
            && self
                .conversion
                .judgment_key_search
                .failed_at_limit
                .is_none())
        .then(|| judgment_signature(term, ty));
        let searched = had_entries
            && signature.is_none_or(|signature| {
                self.conversion
                    .checked_terms
                    .as_ref()
                    .is_some_and(|cache| cache.entry_signatures.contains(&signature))
            });
        if signature.is_some()
            && !searched
            && let Some(stats) = self
                .conversion
                .judgment_key_search
                .activity_mut(JudgmentKind::Checking)
        {
            stats.filtered += 1;
        }
        let key = if searched {
            self.conversion
                .judgment_key_search
                .find(JudgmentKind::Checking, term, ty, context)
        } else {
            None
        };
        if let Some((key, _)) = &key
            && self
                .conversion
                .checked_terms
                .as_ref()
                .is_some_and(|cache| cache.entries.contains(key))
        {
            self.tick()?;
            self.conversion
                .judgment_key_search
                .record_hit(JudgmentKind::Checking);
            self.record_cache_hit(CacheKind::Checking, false);
            return Ok(());
        }
        let initial = self.budget.remaining;
        let result = self.check_inner(term, ty, context);
        self.record_cache_miss(
            CacheKind::Checking,
            initial - self.budget.remaining,
            result.is_ok(),
            context.judgment_scope.as_ref(),
            || match (term, ty) {
                (Expr::Apply(lf, la), Expr::Apply(rf, ra)) => {
                    Some(MissOperands::Pair([lf, la, rf, ra]))
                }
                _ => None,
            },
        );
        result?;
        if let Some(query) = canonical {
            if initial - self.budget.remaining >= 128 {
                self.remember_canonical_judgment(
                    JudgmentKind::Checking,
                    term,
                    ty,
                    context,
                    query,
                    initial - self.budget.remaining,
                );
            }
            return Ok(());
        }
        if initial - self.budget.remaining >= 128
            && let Some(cache) = &mut self.conversion.checked_terms
            && cache.entries.len() < 8192
            && let Some((key, nodes)) = if searched {
                key
            } else {
                self.conversion
                    .judgment_key_search
                    .find(JudgmentKind::Checking, term, ty, context)
            }
            && nodes <= cache.remaining_nodes
            && cache.entries.insert(key)
        {
            cache.remaining_nodes -= nodes;
            cache
                .entry_signatures
                .insert(signature.unwrap_or_else(|| judgment_signature(term, ty)));
        }
        Ok(())
    }

    pub(super) fn check_inner(
        &mut self,
        term: &Expr,
        ty: &Expr,
        context: &mut KernelContext,
    ) -> KResult<()> {
        // The source adapter supplies explicit lambda annotations. Check them
        // bidirectionally against the expected dependent Pi, then its body.
        if let Expr::Lambda(v, a, body) = term {
            self.sort(a, context)?;
            if let Expr::Pi(w, domain, result) = self.whnf_in(ty, context)? {
                if !self.equal_in(a, &domain, context)? {
                    return Err("lambda domain mismatch".into());
                }
                let (binder, body) = avoid_shadowing_captured_names(*v, a, body, context)?;
                let previous = self.enter_checked_binding(context, binder, a);
                let checked =
                    self.check(&body, &substitute(&result, w, &Expr::Var(binder)), context);
                context.leave_binding(binder, previous);
                return checked;
            }
        }
        let actual = self.infer(term, context)?;
        if self.equal_in(&actual, ty, context)? {
            Ok(())
        } else {
            Err("logical term type mismatch".into())
        }
    }
    pub(super) fn infer_elimination(
        &mut self,
        e: &Elimination,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        let scrutinee_ty = self.infer(&e.scrutinee, context)?;
        let scrutinee_ty = self.whnf_in(&scrutinee_ty, context)?;
        let (head, args) = spine(&scrutinee_ty);
        if !self.equal(head, &e.family)? {
            return Err("elimination scrutinee family mismatch".into());
        }
        if args.len() < e.parameters || e.branches.len() != e.constructors.len() {
            return Err("elimination arity mismatch".into());
        }
        let mut motive_application = (*e.motive).clone();
        for arg in args.iter().skip(e.parameters) {
            motive_application = apply(motive_application, (*arg).clone());
        }
        let result = apply(motive_application, (*e.scrutinee).clone());
        let result_sort = self.sort(&result, context)?;
        let mut family_sort = self.infer(&scrutinee_ty, context)?;
        family_sort = self.whnf_in(&family_sort, context)?;
        if e.lean_k.is_some()
            && (!matches!(&family_sort, Expr::Sort(Sort::Lean(level)) if *level == Level::number(0))
                || e.constructors.len() != 1)
        {
            return Err("Lean K elimination requires a singleton proposition".into());
        }
        if matches!(&family_sort, Expr::Sort(Sort::Lean(level)) if !level.is_positive())
            && !result_sort.is_prop()
            && !e.lean_large_elimination
            && e.lean_k.is_none()
        {
            return Err("Lean proposition elimination requires a propositional motive".into());
        }
        if matches!(family_sort, Expr::Sort(Sort::Prop)) && !result_sort.is_prop() && !e.equality {
            return Err("general Prop elimination into Type is unsupported".into());
        }
        let Expr::Global(_, levels, _, None) = &*e.family else {
            return Err("invalid elimination family".into());
        };
        let mut first_field = None;
        for ((name, ctor_ty), branch) in e.constructors.iter().zip(&e.branches) {
            let mut ty = ctor_ty.clone();
            let mut ctor = Expr::Global(name.clone(), levels.clone(), Arc::new(ty.clone()), None);
            for arg in args.iter().take(e.parameters) {
                let Expr::Pi(v, _, rest) = self.whnf_in(&ty, context)? else {
                    return Err("missing constructor parameter".into());
                };
                ty = substitute(&rest, v, arg);
                ctor = apply(ctor, (*arg).clone());
            }
            if e.lean_k.is_some() && matches!(ty, Expr::Pi(..)) {
                return Err("Lean K elimination requires a constructor without fields".into());
            }
            let mut fields = vec![];
            // Every branch starts in the same outer scope. Compute its fresh
            // range once, sharing the search across constructor telescopes.
            let mut fresh = match first_field {
                Some(first) => first,
                None => {
                    let first = self.fresh_binder(e.terms(), context)?;
                    first_field = Some(first);
                    first
                }
            };
            while let Expr::Pi(old, a, b) = ty {
                let v = fresh;
                fresh = fresh.checked_add(1).ok_or("binder identity overflow")?;
                fields.push((v, Arc::unwrap_or_clone(a)));
                ctor = apply(ctor, Expr::Var(v));
                ty = substitute(&b, old, &Expr::Var(v));
            }
            let (ctor_head, ctor_args) = spine(&ty);
            if !self.equal(ctor_head, &e.family)? || ctor_args.len() != args.len() {
                return Err("constructor result family mismatch".into());
            }
            let mut expected = (*e.motive).clone();
            for arg in ctor_args.iter().skip(e.parameters) {
                expected = apply(expected, (*arg).clone());
            }
            expected = apply(expected, ctor);

            // These field IDs are fresh in the outer context. Pop them and
            // restore the judgment scope before checking the branch itself.
            let outer_scope = context.judgment_scope.take();
            let outer_binder_parent = context.binder_parent.take();
            let outer_maximum = context.maximum_binding_id.get();
            for (field, ty) in &fields {
                context.set_binding_type(*field, ty.clone());
            }
            let check_fields = (|| {
                if let Some(pairs) = &e.lean_k {
                    if pairs.len() != args.len() - e.parameters {
                        return Err("Lean K elimination index arity mismatch".into());
                    }
                    let actual_indices = ctor_args.iter().zip(&args).skip(e.parameters);
                    for ((left, right), (ctor_index, major_index)) in
                        pairs.iter().zip(actual_indices)
                    {
                        if !self.equal_in(left, ctor_index, context)?
                            || !self.equal_in(right, major_index, context)?
                        {
                            return Err("Lean K elimination indices mismatch".into());
                        }
                    }
                }
                self.sort(&expected, context)
            })();
            for (field, _) in &fields {
                context.types.remove(field);
            }
            context.judgment_scope = outer_scope;
            context.binder_parent = outer_binder_parent;
            context.maximum_binding_id.set(outer_maximum);
            check_fields?;
            for (v, a) in fields.into_iter().rev() {
                expected = Expr::Pi(v, Arc::new(a), Arc::new(expected));
            }
            self.check(branch, &expected, context)?;
        }
        Ok(result)
    }
    pub(super) fn specialize_projection_telescope(
        &mut self,
        info: &Arc<Projection>,
        levels: &[Level],
        field: Option<(usize, usize)>,
    ) -> KResult<PreparedProjection> {
        const MAX_ENTRIES: usize = 128;
        const MAX_RETAINED_VISITS: usize = 65_536;
        let key = Arc::as_ptr(info);
        let cache = &mut self.normalization.projection_telescopes;
        if let Some((_, instances)) = cache.instances.get_mut(&key)
            && let Some(telescope) = instances.get_mut(levels)
        {
            if let Some(tracker) = &mut self.diagnostics.cache_stats {
                tracker.stats.projection_telescope_hits += 1;
            }
            return Ok(telescope.prepare_field(
                field,
                &mut cache.field_plans,
                self.diagnostics
                    .cache_stats
                    .as_mut()
                    .map(|tracker| &mut tracker.stats),
            ));
        }
        let mut visits = 0;
        let telescope = info.constructor_type.instantiate_with(
            &info
                .universes
                .iter()
                .cloned()
                .zip(levels.iter().cloned())
                .collect(),
            &mut |_| {
                visits += 1;
                Ok(())
            },
        )?;
        if let Some(tracker) = &mut self.diagnostics.cache_stats {
            tracker.stats.projection_telescope_instantiations += 1;
        }
        if cache.entries == MAX_ENTRIES || visits > MAX_RETAINED_VISITS - cache.visits {
            return Ok(PreparedProjection::Telescope(telescope));
        }
        // The constructor telescope is closed in term variables. The
        // receiver and parameters are substituted at each use.
        let mut telescope = ProjectionTelescope {
            term: telescope,
            fields: HashMap::new(),
        };
        let result = telescope.prepare_field(
            field,
            &mut cache.field_plans,
            self.diagnostics
                .cache_stats
                .as_mut()
                .map(|tracker| &mut tracker.stats),
        );
        let (_, instances) = cache
            .instances
            .entry(key)
            .or_insert_with(|| (info.clone(), HashMap::new()));
        instances.insert(levels.to_vec(), telescope);
        cache.entries += 1;
        cache.visits += visits;
        Ok(result)
    }

    pub(super) fn infer_lean_projection(
        &mut self,
        t: &Expr,
        field: usize,
        info: &Arc<Projection>,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        if field >= info.fields {
            return Err("Lean projection field out of range".into());
        }
        let ty = self.infer(t, context)?;
        let ty = self.whnf_in(&ty, context)?;
        let (head, parameters) = spine(&ty);
        let Expr::Global(name, levels, _, None) = head else {
            return Err("Lean projection requires a structure".into());
        };
        if *name != info.family
            || parameters.len() != info.parameters
            || levels.len() != info.universes.len()
        {
            return Err("Lean projection structure type mismatch".into());
        }
        let focus = info
            .parameters
            .checked_add(field)
            .filter(|prefix| !info.proof_only && (2..=128).contains(prefix))
            .map(|prefix| (field, prefix));
        let mut telescope = match self.specialize_projection_telescope(info, levels, focus)? {
            PreparedProjection::Field(plan) => return Ok(plan.instantiate(&parameters, t, info)),
            PreparedProjection::Telescope(telescope) => telescope,
        };
        if !info.proof_only && (!parameters.is_empty() || field != 0) {
            // A closed field domain does not need any of the preceding
            // arguments. Look through the telescope once without copying or
            // substituting into its suffix after each binder.
            let field_type =
                (0..parameters.len() + field).try_fold(&telescope, |tail, _| match tail {
                    Expr::Pi(_, _, body) => Some(body.as_ref()),
                    _ => None,
                });
            if let Some(Expr::Pi(_, domain, _)) = field_type
                && is_small_closed_term(domain)
            {
                return Ok(domain.as_ref().clone());
            }
        }
        for parameter in parameters {
            let Expr::Pi(binder, _, body) = telescope else {
                return Err("incomplete Lean projection parameter telescope".into());
            };
            telescope = substitute(&body, binder, parameter);
        }
        for index in 0..field {
            let Expr::Pi(binder, ty, body) = telescope else {
                return Err("incomplete Lean projection field telescope".into());
            };
            // Proof irrelevance permits the preceding projections to stand
            // for the corresponding constructor arguments in a Prop motive.
            if info.proof_only && !self.sort(&ty, context)?.is_prop() {
                return Err("Lean propositional projection requires a proof-valued prefix".into());
            }
            let prior = Expr::LeanProject(Box::new(t.clone()), index, info.clone());
            telescope = substitute(&body, binder, &prior);
        }
        let Expr::Pi(_, ty, _) = telescope else {
            return Err("incomplete Lean projection field telescope".into());
        };
        if info.proof_only && !self.sort(&ty, context)?.is_prop() {
            return Err("Lean propositional projection field is not a proof".into());
        }
        Ok(Arc::unwrap_or_clone(ty))
    }

    pub fn infer(&mut self, term: &Expr, context: &mut KernelContext) -> KResult<Expr> {
        let result = self.infer_with_cache(term, context);
        if result
            .as_ref()
            .is_err_and(|error| error == CHECKING_STEP_LIMIT)
        {
            self.trace_checking_fuel(LeanCheckingFuelCall::Infer, context, &[term]);
        }
        result
    }

    pub(super) fn infer_with_cache(
        &mut self,
        term: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        let Expr::Apply(function, argument) = term else {
            return self.infer_inner(term, context);
        };
        if self.lean.lean_structures.is_none() {
            return self.infer_inner(term, context);
        }
        if let Some(ty) = self.lean_numeral_type(function, argument).cloned() {
            self.tick()?;
            if let Some(tracker) = &mut self.diagnostics.cache_stats {
                tracker.stats.certified_numeral_type_hits += 1;
            }
            return Ok(ty);
        }
        let operands = [function, argument];
        let roots = operands.map(Arc::as_ptr);
        if let Some(scope) = &context.judgment_scope
            && let Some(entry) = self
                .conversion
                .exact_inferences
                .get(&(Arc::as_ptr(scope), roots))
        {
            // Inference may have used conversion while checking arguments.
            // A WHNF that consumes this result must respect that dependency.
            let ty = entry.ty.clone();
            self.normalization.whnf_used_conversion = true;
            self.tick()?;
            self.record_cache_hit(CacheKind::Inference, false);
            return Ok(ty);
        }
        if let Some(scope) = &context.judgment_scope
            && let Some(ty) = self
                .conversion
                .shaped_inferences
                .as_deref_mut()
                .and_then(|memo| memo.inferred(term, scope))
                .cloned()
        {
            self.normalization.whnf_used_conversion = true;
            self.tick()?;
            self.record_cache_hit(CacheKind::Inference, true);
            return Ok(ty);
        }
        let initial = self.budget.remaining;
        let ty = self.infer_inner(term, context);
        self.record_cache_miss(
            CacheKind::Inference,
            initial - self.budget.remaining,
            ty.is_ok(),
            context.judgment_scope.as_ref(),
            || Some(MissOperands::Application(operands)),
        );
        let ty = ty?;
        if initial - self.budget.remaining >= 64 {
            let scope = context.judgment_scope.get_or_insert_with(|| Arc::new(0));
            if let Some(memo) = &mut self.conversion.shaped_inferences {
                memo.remember(term, scope, &ty);
            }
            let key = (Arc::as_ptr(scope), roots);
            if !self.conversion.exact_inferences.contains_key(&key) {
                if self.conversion.exact_inferences.len() == EXACT_INFERENCE_CAPACITY {
                    let oldest = self
                        .conversion
                        .inference_order
                        .pop_front()
                        .expect("full inference cache");
                    self.conversion.exact_inferences.remove(&oldest);
                }
                self.conversion.inference_order.push_back(key);
                self.conversion.exact_inferences.insert(
                    key,
                    ExactInference {
                        _context: scope.clone(),
                        _operands: operands.map(Arc::downgrade),
                        ty: ty.clone(),
                    },
                );
            }
        }
        Ok(ty)
    }

    pub(super) fn infer_lambda_chain(
        &mut self,
        id: u64,
        domain: &Expr,
        body: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        self.sort(domain, context)?;
        let (binder, body) = avoid_shadowing_captured_names(id, domain, body, context)?;
        let previous = self.enter_checked_binding(context, binder, domain);
        let result = match body.as_ref() {
            Expr::Lambda(id, domain, body) => self
                .tick()
                .and_then(|()| self.infer_lambda_chain(*id, domain, body, context)),
            body => self.infer(body, context),
        };
        context.leave_binding(binder, previous);
        Ok(Expr::Pi(
            binder,
            Arc::new(domain.clone()),
            Arc::new(result?),
        ))
    }

    pub(super) fn substitute_application_result(
        &mut self,
        result: Arc<Expr>,
        variable: u64,
        value: &Arc<Expr>,
    ) -> Expr {
        let Some(absent) = &mut self.normalization.absent_in_application_results else {
            let updated = if self.policy.share_application_result_arguments {
                Substitution::<false>::new_shared(variable, value, false, None)
                    .batch_captures(self.normalization.batch_reduction_captures)
                    .run(&result)
            } else {
                Substitution::<false>::new(variable, value, false, None)
                    .batch_captures(self.normalization.batch_reduction_captures)
                    .run(&result)
            };
            return updated.unwrap_or_else(|| Arc::unwrap_or_clone(result));
        };
        absent.substitute(
            result,
            variable,
            value,
            self.normalization.batch_reduction_captures,
        )
    }

    pub(super) fn infer_inner(
        &mut self,
        term: &Expr,
        context: &mut KernelContext,
    ) -> KResult<Expr> {
        self.tick()?;
        match term {
            Expr::Product(ts) => {
                let mut level = Level::number(0);
                for t in ts {
                    let Sort::Type(l) = self.sort(t, context)? else {
                        return Err("logical tuple fields must be Type, not Prop".into());
                    };
                    level.accumulate_maximum(&l);
                }
                Ok(Expr::Sort(Sort::Type(level.canonical())))
            }
            Expr::Tuple(ts) => {
                let ty = Expr::Product(
                    ts.iter()
                        .map(|t| self.infer(t, context))
                        .collect::<KResult<_>>()?,
                );
                self.sort(&ty, context)?;
                Ok(ty)
            }
            Expr::Project(t, i) => {
                let ty = self.infer(t, context)?;
                let Expr::Product(ts) = self.whnf_in(&ty, context)? else {
                    return Err("logical projection requires a tuple".into());
                };
                ts.get(*i)
                    .cloned()
                    .ok_or("tuple projection out of bounds".into())
            }
            Expr::LeanProject(t, field, info) => {
                self.infer_lean_projection(t, *field, info, context)
            }
            Expr::Eliminate(e) => self.infer_elimination(e, context),
            Expr::Fix(v, ty, body) => {
                self.sort(ty, context)?;
                let (binder, opened) = avoid_shadowing_captured_names(*v, ty, body, context)?;
                let previous = self.enter_checked_binding(context, binder, ty);
                let checked = self.check(&opened, ty, context);
                context.leave_binding(binder, previous);
                checked?;
                self.checked_structural_index(*v, body)?;
                Ok(ty.as_ref().clone())
            }
            Expr::Sort(Sort::Prop) => Ok(Expr::Sort(Sort::Type(Level::number(1)))),
            Expr::Sort(Sort::Type(l)) => Ok(Expr::Sort(Sort::Type(l.successor()?))),
            Expr::Sort(Sort::Lean(l)) => Ok(Expr::Sort(Sort::Lean(l.successor()?))),
            Expr::Var(v) => context
                .get(v)
                .cloned()
                .ok_or("unbound kernel variable".into()),
            Expr::Global(_, _, ty, _) => Ok((**ty).clone()),
            Expr::LeanNat(_, info) => Ok(info.family.clone()),
            Expr::LeanString(_, ty) => Ok(ty.as_ref().clone()),
            Expr::LeanNatOperation(info) => Ok(info.ty.as_ref().clone()),
            Expr::LeanUniverseInstance(body) => {
                let instantiated = self.specialize_lean_instance(body)?;
                self.infer(&instantiated, context)
            }
            Expr::LeanQuotElim(_, _, _, ty) => Ok(ty.as_ref().clone()),
            Expr::LeanNestedRec(group, member, level) => {
                let member = group
                    .members
                    .get(*member)
                    .ok_or("invalid nested recursor member")?;
                member.ty.instantiate(&BTreeMap::from([(
                    group.motive_universe.clone(),
                    level.clone(),
                )]))
            }
            Expr::Pi(v, a, b) => {
                let domain = self.sort(a, context)?;
                let (binder, body) = avoid_shadowing_captured_names(*v, a, b, context)?;
                let previous = self.enter_checked_binding(context, binder, a);
                let result = self.sort(&body, context);
                context.leave_binding(binder, previous);
                let result = result?;
                let sort = match (domain, result) {
                    (Sort::Lean(a), Sort::Lean(b)) => Sort::Lean(a.imax(&b)),
                    (Sort::Lean(_), _) | (_, Sort::Lean(_)) => {
                        return Err("mixed Felis and Lean sorts in a function type".into());
                    }
                    (_, Sort::Prop) => Sort::Prop,
                    // Forming a function type over proofs is not eliminating
                    // a proof. Elimination itself enforces the Prop boundary.
                    (Sort::Prop, Sort::Type(b)) => Sort::Type(b),
                    (Sort::Type(a), Sort::Type(b)) => Sort::Type(a.into_maximum(b)),
                };
                Ok(Expr::Sort(sort))
            }
            Expr::Lambda(v, a, b) => {
                let pi = self.infer_lambda_chain(*v, a, b, context)?;
                // Sorting the full inferred telescope checks every resulting
                // function type once, including the innermost result type.
                self.sort(&pi, context)?;
                Ok(pi)
            }
            Expr::Apply(f, a) => {
                let ft = match self.infer(f, context)? {
                    pi @ Expr::Pi(..) => {
                        // A Pi is already in weak-head normal form. Charge
                        // that visit and keep its owned domain and result.
                        if self.normalization.whnf_depth == 0 {
                            return Err(WHNF_DEPTH_LIMIT.into());
                        }
                        self.tick()?;
                        pi
                    }
                    other => self.whnf_in(&other, context)?,
                };
                let Expr::Pi(v, domain, result) = ft else {
                    return Err("application of a non-function logical term".into());
                };
                self.check(a, &domain, context)?;
                Ok(self.substitute_application_result(result, v, a))
            }
            Expr::Let(v, ty, value, body) => {
                let sort = self.sort(ty, context)?;
                self.check(value, ty, context)?;
                if self.lean.lean_structures.is_some()
                    && sort.is_prop()
                    && !self.policy.use_proof_let_definitions
                {
                    self.policy.abstract_proof_let_seen = true;
                    // A body that typechecks with an abstract proof remains
                    // valid after substitution. This avoids rechecking the
                    // proof at every use of the let-bound variable.
                    let (binder, opened) = avoid_shadowing_captured_names(*v, ty, body, context)?;
                    let previous = context.enter_binding(binder, ty.as_ref().clone());
                    let nested = std::mem::replace(&mut self.policy.in_abstract_proof_let, true);
                    // Nested proof lets already draw from the outer probe.
                    // Reserve its fallback share only once.
                    let allowance = if nested {
                        self.budget.remaining
                    } else if self.policy.single_argument_known_proofs {
                        // In the wider memo range, let the abstract search
                        // reuse more judgments before trying substitution.
                        self.budget.remaining - self.budget.remaining / 16
                    } else {
                        self.budget.remaining - self.budget.remaining / 4
                    };
                    let reserved = self.reserve_checking_steps(allowance);
                    let inferred = self.infer(&opened, context);
                    self.release_checking_steps(reserved);
                    self.policy.in_abstract_proof_let = nested;
                    context.leave_binding(binder, previous);
                    if let Ok(ty) = inferred {
                        return Ok(substitute(&ty, binder, value));
                    }
                    // Some terms need to compute with the actual witness.
                }
                if self.lean.lean_structures.is_some()
                    && (!sort.is_prop() || self.policy.use_proof_let_definitions)
                {
                    // The value was checked in the outer context. Rename a
                    // shadowing binder so that its value still sees the outer
                    // binding. Otherwise the existing body can be borrowed.
                    let (binder, opened) = if context.contains_key(v) {
                        let binder = self
                            .fresh_binder([ty.as_ref(), value.as_ref(), body.as_ref()], context)?;
                        (binder, Cow::Owned(substitute(body, *v, &Expr::Var(binder))))
                    } else {
                        (*v, Cow::Borrowed(body.as_ref()))
                    };
                    let scope = self
                        .normalization
                        .next_let_scope
                        .checked_add(1)
                        .ok_or("local definition scope overflow")?;
                    self.normalization.next_let_scope = scope;
                    let previous_scope = std::mem::replace(&mut context.let_scope, scope);
                    let previous = context.enter_binding(binder, ty.as_ref().clone());
                    context
                        .local_definitions
                        .insert(binder, Arc::new(value.as_ref().clone()));
                    let inferred = self.infer(&opened, context);
                    context.local_definitions.remove(&binder);
                    context.leave_binding(binder, previous);
                    context.let_scope = previous_scope;
                    return Ok(substitute(&inferred?, binder, value));
                }
                self.infer(&substitute(body, *v, value), context)
            }
        }
    }
}
