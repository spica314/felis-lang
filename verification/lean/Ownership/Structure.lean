import Ownership.Checker

namespace Ownership

/-- Declarative operand typing uses membership, independently of Boolean lookup. -/
def HasType (env : List (Nat × Ty)) (v : Nat) (ty : Ty) : Prop := (v, ty) ∈ env

inductive InstTyping (env : List (Nat × Ty)) : Inst → Prop where
  | unit : InstTyping env (.unit d)
  | boolean : InstTyping env (.boolean d)
  | fresh : InstTyping env (.fresh d)
  | move : HasType env s .owner → InstTyping env (.move d s)
  | drop : HasType env s .owner → InstTyping env (.drop d s)

/-- Only parameters and earlier definitions are in scope at an instruction. -/
inductive CodeTyping : List (Nat × Ty) → List Inst → Prop where
  | nil : CodeTyping env []
  | cons : InstTyping env i → CodeTyping (env ++ [i.definition]) is →
      CodeTyping env (i :: is)

inductive ArgsTyping (env : List (Nat × Ty)) : List Nat → List (Nat × Ty) → Prop where
  | nil : ArgsTyping env [] []
  | cons : HasType env v param.2 → ArgsTyping env vs ps →
      ArgsTyping env (v :: vs) (param :: ps)

def EdgeTyping (p : Program) (env : List (Nat × Ty)) (e : Edge) : Prop :=
  ∃ b, p.blocks[e.target]? = some b ∧
    ArgsTyping env e.args b.params

inductive TermTyping (p : Program) (env : List (Nat × Ty)) : Term → Prop where
  | ret : HasType env v p.result → TermTyping p env (.ret v)
  | trap : TermTyping p env .trap
  | exit : TermTyping p env .exit
  | br : EdgeTyping p env e → TermTyping p env (.br e)
  | cond : HasType env c .bool → EdgeTyping p env y → EdgeTyping p env n →
      TermTyping p env (.cond c y n)

/-- Covers every block, including unreachable blocks; labels are list indices. -/
structure StructureRule (p : Program) : Prop where
  nonempty : p.blocks ≠ []
  unique : (p.env.map Prod.fst).Nodup
  blocks : ∀ (b : Block) (n : Nat), p.blocks[n]? = some b →
    b.label = n ∧ CodeTyping b.params b.code ∧ TermTyping p b.definitions b.term

theorem lookup_hasType {env v ty} (h : lookup env v = some ty) : HasType env v ty := by
  unfold lookup at h
  obtain ⟨pair, hp, ht⟩ := Option.map_eq_some_iff.mp h
  have hm := List.mem_of_find?_eq_some hp
  have hv := List.find?_some hp
  have he : pair.1 = v := by simpa using hv
  cases pair
  simp_all [HasType]

theorem lookup_of_hasType {env v ty} (hu : (env.map Prod.fst).Nodup)
    (h : HasType env v ty) : lookup env v = some ty := by
  induction env with
  | nil => simp [HasType] at h
  | cons pair env ih =>
    obtain ⟨fresh, unique⟩ := List.nodup_cons.mp hu
    rcases List.mem_cons.mp h with he | hm
    · subst pair; simp [lookup]
    · have hn : pair.1 ≠ v := by
        intro he
        apply fresh
        exact List.mem_map.mpr ⟨(v, ty), hm, he.symm⟩
      simpa [lookup, hn] using ih unique hm

/-- A local operand keeps its type in the final global environment. -/
theorem lookup_local_global {p : Program} {env v ty}
    (hu : (p.env.map Prod.fst).Nodup) (sub : ∀ x ∈ env, x ∈ p.env)
    (h : lookup env v = some ty) : lookup p.env v = some ty :=
  lookup_of_hasType hu (sub _ (lookup_hasType h))

theorem instTyped_sound {env i} (h : instTyped env i = true) : InstTyping env i := by
  cases i with
  | unit => exact .unit
  | boolean => exact .boolean
  | fresh => exact .fresh
  | move d s => exact .move (lookup_hasType (by simpa [instTyped, beq_iff_eq] using h))
  | drop d s => exact .drop (lookup_hasType (by simpa [instTyped, beq_iff_eq] using h))

theorem codeTyped_sound {env code} (h : codeTyped env code = true) : CodeTyping env code := by
  induction code generalizing env with
  | nil => exact .nil
  | cons i is ih =>
    have hh := Bool.and_eq_true_iff.mp h
    exact .cons (instTyped_sound hh.1) (ih hh.2)

theorem edgeTyped_sound {p env e} (h : edgeTyped p env e = true) : EdgeTyping p env e := by
  cases hb : p.blocks[e.target]? with
  | none => simp [edgeTyped, hb] at h
  | some b =>
    refine ⟨b, hb, ?_⟩
    have he : e.args.map (lookup env) = b.params.map (fun v => some v.2) := by
      simpa [edgeTyped, hb, beq_iff_eq] using h
    generalize e.args = args at *
    generalize b.params = params at *
    clear hb h
    induction args generalizing params with
    | nil => cases params with
      | nil => exact .nil
      | cons => simp at he
    | cons v vs ih =>
      cases params with
      | nil => simp at he
      | cons param ps =>
        simp only [List.map_cons, List.cons.injEq] at he
        exact .cons (lookup_hasType he.1) (ih ps he.2)

theorem termTyped_sound {p env t} (h : termTyped p env t = true) : TermTyping p env t := by
  cases t with
  | ret v => exact .ret (lookup_hasType (by simpa [termTyped, beq_iff_eq] using h))
  | trap => exact .trap
  | exit => exact .exit
  | br e => exact .br (edgeTyped_sound h)
  | cond c y n =>
    have hh : (lookup env c = some .bool ∧ edgeTyped p env y = true) ∧
        edgeTyped p env n = true := by simpa [termTyped, beq_iff_eq] using h
    exact .cond (lookup_hasType hh.1.1) (edgeTyped_sound hh.1.2) (edgeTyped_sound hh.2)

theorem structure_sound {p} (h : structureOK p = true) : StructureRule p := by
  have hh : (p.blocks ≠ [] ∧ (p.env.map Prod.fst).Nodup) ∧
      (p.blocks.zipIdx.all fun (b, n) => b.label == n && codeTyped b.params b.code &&
        termTyped p b.definitions b.term) = true := by
    simpa [structureOK] using h
  refine ⟨hh.1.1, hh.1.2, ?_⟩
  intro b n hb
  have mem : (b, n) ∈ p.blocks.zipIdx := by
    exact List.mk_mem_zipIdx_iff_getElem?.mpr hb
  have ok := List.all_eq_true.mp hh.2 (b, n) mem
  have parts := Bool.and_eq_true_iff.mp ok
  have first := Bool.and_eq_true_iff.mp parts.1
  exact ⟨by simpa using first.1, codeTyped_sound first.2, termTyped_sound parts.2⟩

theorem block_definitions_sublist {p : Program} {b : Block} (hb : b ∈ p.blocks) :
    b.definitions.Sublist p.env := by
  unfold Program.env
  generalize p.blocks = blocks at *
  induction blocks with
  | nil => simp at hb
  | cons a bs ih =>
    rcases List.mem_cons.mp hb with he | hm
    · subst a
      exact List.sublist_append_left _ _
    · exact (ih hm).trans (List.sublist_append_right _ _)

theorem block_params_unique {p : Program} (hs : StructureRule p) {b : Block}
    (hb : b ∈ p.blocks) : (b.params.map Prod.fst).Nodup := by
  have sub := (List.sublist_append_left b.params (b.code.map Inst.definition)).trans
    (block_definitions_sublist hb)
  exact (sub.map Prod.fst).nodup hs.unique

theorem block_owners_unique {p : Program} (hs : StructureRule p) {b : Block}
    (hb : b ∈ p.blocks) : (owners b.params).Nodup := by
  exact (List.filter_sublist.map Prod.fst).nodup (block_params_unique hs hb)

theorem block_local_lookup_global {p : Program} (hs : StructureRule p) {b : Block}
    (hb : b ∈ p.blocks) (h : lookup b.definitions v = some ty) :
    lookup p.env v = some ty :=
  lookup_local_global hs.unique (fun _ hx => (block_definitions_sublist hb).subset hx) h

/-- At every instruction position, an earlier local definition has the final global type. -/
theorem block_prefix_lookup_global {p : Program} (hs : StructureRule p) {b : Block}
    (hb : b ∈ p.blocks) (before after : List Inst) (split : b.code = before ++ after)
    (h : lookup (b.params ++ before.map Inst.definition) v = some ty) :
    lookup p.env v = some ty := by
  have sub : (b.params ++ before.map Inst.definition).Sublist b.definitions := by
    rw [Block.definitions, split, List.map_append, ← List.append_assoc]
    exact List.sublist_append_left _ _
  exact lookup_local_global hs.unique
    (fun _ hx => (block_definitions_sublist hb).subset (sub.subset hx)) h

theorem InstTyping.mono {env final i} (h : InstTyping env i)
    (sub : ∀ x ∈ env, x ∈ final) : InstTyping final i := by
  cases h with
  | unit => exact .unit
  | boolean => exact .boolean
  | fresh => exact .fresh
  | move ht => exact .move (sub _ ht)
  | drop ht => exact .drop (sub _ ht)

/-- Every instruction's local operand typing also holds in the completed environment. -/
theorem CodeTyping.global {env code final} (h : CodeTyping env code)
    (sub : ∀ x ∈ env ++ code.map Inst.definition, x ∈ final) :
    ∀ i ∈ code, InstTyping final i := by
  induction h with
  | nil => simp
  | @cons env i is head tail ih =>
    intro j hj
    rcases List.mem_cons.mp hj with he | hm
    · subst j
      exact head.mono (fun x hx => sub x (List.mem_append_left _ hx))
    · apply ih _ j hm
      intro x hx
      apply sub x
      simpa [List.map_cons, List.append_assoc] using hx

theorem structure_global_instructions {p : Program} (hs : StructureRule p) {b : Block}
    (hb : b ∈ p.blocks) : ∀ i ∈ b.code, InstTyping p.env i := by
  obtain ⟨n, hn⟩ := List.mem_iff_getElem?.mp hb
  apply (hs.blocks b n hn).2.1.global
  exact fun _ hx => (block_definitions_sublist hb).subset hx

/-- Matching full type sequences imply matching owner arity even with Copy arguments. -/
theorem ArgsTyping.owner_arity {p : Program} {env args params}
    (h : ArgsTyping env args params) (hu : (p.env.map Prod.fst).Nodup)
    (sub : ∀ x ∈ env, x ∈ p.env) :
    (args.filter (fun v => lookup p.env v == some .owner)).length = (owners params).length := by
  induction h with
  | nil => rfl
  | @cons v param vs ps ht tail ih =>
    have hv : lookup p.env v = some param.2 := lookup_of_hasType hu (sub _ ht)
    cases ht : param.2 <;> simp_all [owners, beq_iff_eq]

end Ownership
