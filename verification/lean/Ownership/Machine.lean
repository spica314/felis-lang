import Ownership.Structure
namespace Ownership
inductive Chosen : Term → Edge → Prop where
  | br : Chosen (.br e) e
  | yes : Chosen (.cond c y n) y
  | no : Chosen (.cond c y n) n
/-- Explicit structural/type premise: valid targets and matching linear parameter arity.
This is inferred from structural acceptance by `structure_wellFormed`, independently
of ownership acceptance. -/
def Targets (p : Program) (t : Term) : Prop :=
  ∀ e, Chosen t e → ∃ b, p.blocks[e.target]? = some b ∧
    (owners b.params).length = (edgeOwners p e).length ∧ (owners b.params).Nodup
def WellFormed (p : Program) : Prop := ∀ b ∈ p.blocks, Targets p b.term
structure Machine where
  code : List Inst
  term : Term
  live : List Nat
  ids : List Nat
  retired : List Nat
  next : Nat
def Machine.resources (s : Machine) := (s.live, s.ids, s.retired, s.next)
def Ready (p : Program) (s : Machine) : Prop :=
  (∃ out, Rules s.code s.live out ∧ TermRule p s.term out) ∧ Targets p s.term
/-- Program execution, independent of the checker and declarative ownership rules. -/
inductive MachineStep (p : Program) : Machine → Machine → Prop where
  | instruction : Exec i.erase vs ids dead n ws js dead' n' →
      MachineStep p ⟨i :: is, t, vs, ids, dead, n⟩ ⟨is, t, ws, js, dead', n'⟩
  | edge : Chosen t e → p.blocks[e.target]? = some b →
      (owners b.params).length = (edgeOwners p e).length → (owners b.params).Nodup →
      Route (edgeOwners p e) vs ids out →
      MachineStep p ⟨[], t, vs, ids, dead, n⟩ ⟨b.code, b.term, owners b.params, out, dead, n⟩
inductive Halt (p : Program) : Machine → Prop where
  | ret : Route (if lookup p.env v == some .owner then [v] else []) vs ids out →
      Halt p ⟨[], .ret v, vs, ids, dead, n⟩
  | trap : Halt p ⟨[], .trap, vs, ids, dead, n⟩
  | exit : Halt p ⟨[], .exit, vs, ids, dead, n⟩

theorem machine_step_resources (h : MachineStep p s t) : Step s.resources t.resources := by
  cases h with
  | instruction he => exact .instruction he
  | edge hc hb ha hu hr => exact .edge hr ha hu

theorem ready_preserved (h : MachineStep p s t) (hr : Ready p s)
    (hp : ProgramRule p) (hw : WellFormed p) : Ready p t := by
  cases h with
  | instruction he =>
    obtain ⟨⟨out, rules, term⟩, targets⟩ := hr
    cases rules with
    | cons head tail =>
      have eq := exec_context head he
      subst_vars
      exact ⟨⟨out, tail, term⟩, targets⟩
  | edge hc hb ha hu route =>
    have mem := List.mem_of_getElem? hb
    exact ⟨hp _ mem, hw _ mem⟩

/-- Accepted code cannot get stuck on a missing/previously consumed owner.
At conditionals either chosen successor is justified independently. -/
theorem machine_progress (hr : Ready p s) (hm : Matches s.live s.ids) :
    Halt p s ∨ ∃ t, MachineStep p s t := by
  obtain ⟨⟨out, rules, term⟩, targets⟩ := hr
  cases s with
  | mk code t vs ids dead n =>
    cases code with
    | cons i is =>
      cases rules with
      | cons head tail =>
        obtain ⟨js, dead', n', he⟩ := rule_progress (dead := dead) (n := n) head hm
        exact .inr ⟨_, .instruction he⟩
    | nil =>
      cases rules
      cases term with
      | trap => exact .inl .trap
      | exit => exact .inl .exit
      | ret ht =>
        obtain ⟨out, route⟩ := route_progress ht hm
        exact .inl (.ret route)
      | br ht =>
        obtain ⟨b, hb, ha, hu⟩ := targets _ .br
        obtain ⟨out, route⟩ := route_progress ht hm
        exact .inr ⟨_, .edge .br hb ha hu route⟩
      | cond hy hn =>
        obtain ⟨b, hb, ha, hu⟩ := targets _ .yes
        obtain ⟨out, route⟩ := route_progress hy hm
        exact .inr ⟨_, .edge .yes hb ha hu route⟩

inductive Execution (p : Program) : Machine → Machine → Prop where
  | refl : Execution p s s
  | next : Execution p s t → MachineStep p t u → Execution p s u

theorem execution_resources (h : Execution p s t) : Prefix s.resources t.resources := by
  induction h with
  | refl => exact .refl
  | next he hs ih => exact .next ih (machine_step_resources hs)

theorem accepted_prefix_safety (h : Execution p s t) (hi : Invariant s.resources)
    (hr : Ready p s) (hp : ProgramRule p) (hw : WellFormed p) :
    Invariant t.resources ∧ Ready p t ∧ (Halt p t ∨ ∃ u, MachineStep p t u) := by
  have ready : Ready p t := by
    clear hi
    induction h with
    | refl => exact hr
    | next he hs ih => exact ready_preserved hs ih hp hw
  have inv := finite_prefix_safety (execution_resources h) hi
  exact ⟨inv, ready, machine_progress ready inv.1⟩

/-- Entry contexts initialize distinct IDs 0..n-1; SSA uniqueness is explicit. -/
theorem initial_safe (vs : List Nat) (hu : vs.Nodup) :
    Invariant (vs, List.range vs.length, [], vs.length) := by
  refine ⟨?_, ?_, hu⟩
  · simp [Matches]
  · constructor
    · exact List.nodup_range
    · simp
    · intro i hi; exact List.mem_range.mp hi
    · simp
    · simp
    · intro i hi; exact .inl (List.mem_range.mpr hi)

theorem checked_entry_ready (hc : p.blocks.all (blockCheck p) = true)
    (hw : WellFormed p) (hb : b ∈ p.blocks) :
    Ready p ⟨b.code, b.term, owners b.params, List.range (owners b.params).length,
      [], (owners b.params).length⟩ := by
  exact ⟨checker_sound hc b hb, hw b hb⟩
end Ownership

namespace Ownership
/-- Whole-program corollary: initialization, acceptance, structural premises, and
arbitrary finite execution imply invariant preservation AND continued progress. -/
theorem verified_execution_safe (hc : p.blocks.all (blockCheck p) = true)
    (hw : WellFormed p) (hb : b ∈ p.blocks) (hu : (owners b.params).Nodup)
    (run : Execution p
      ⟨b.code, b.term, owners b.params, List.range (owners b.params).length,
        [], (owners b.params).length⟩ t) :
    Invariant t.resources ∧ Ready p t ∧ (Halt p t ∨ ∃ u, MachineStep p t u) := by
  exact accepted_prefix_safety run (initial_safe _ hu)
    (checked_entry_ready hc hw hb) (checker_sound hc) hw

theorem normal_return_no_leak
    (h : Halt p ⟨[], .ret v, vs, ids, dead, n⟩) :
    ∃ out, Route (if lookup p.env v == some .owner then [v] else []) vs ids out ∧
      ids.Perm out ∧ out.length ≤ 1 := by
  cases h with
  | ret route =>
    refine ⟨_, route, route_perm route, ?_⟩
    have len := route_length route
    split at len <;> simp_all <;> omega
end Ownership

namespace Ownership
/-- Either selected conditional edge can transfer its owners, not only the edge
chosen to witness the existential progress theorem. -/
theorem selected_edge_progress (ht : TermRule p t vs) (hc : Chosen t e)
    (hm : Matches vs ids) : ∃ out, Route (edgeOwners p e) vs ids out := by
  apply route_progress (hm := hm)
  cases ht <;> cases hc <;> assumption
end Ownership

namespace Ownership

theorem TermTyping.chosen {p env t e} (ht : TermTyping p env t) (hc : Chosen t e) :
    EdgeTyping p env e := by
  cases ht <;> cases hc <;> assumption

theorem structure_targets {p : Program} (hs : StructureRule p) {b : Block}
    (hb : b ∈ p.blocks) : Targets p b.term := by
  obtain ⟨n, hn⟩ := List.mem_iff_getElem?.mp hb
  have ht := (hs.blocks b n hn).2.2
  intro e chosen
  have edge := ht.chosen chosen
  obtain ⟨target, htarget, args⟩ := edge
  refine ⟨target, htarget, ?_, block_owners_unique hs (List.mem_of_getElem? htarget)⟩
  exact (args.owner_arity hs.unique
    (fun _ hx => (block_definitions_sublist hb).subset hx)).symm

theorem structure_wellFormed {p : Program} (hs : structureOK p = true) : WellFormed p :=
  fun _ hb => structure_targets (structure_sound hs) hb

/-- The regular entry is block zero with fresh distinct identities for its owners. -/
def initialMachine (b : Block) : Machine :=
  ⟨b.code, b.term, owners b.params, List.range (owners b.params).length,
    [], (owners b.params).length⟩

theorem structure_entry {p : Program} (hs : structureOK p = true) :
    ∃ b, p.blocks[0]? = some b ∧ b.label = 0 ∧
      (owners b.params).Nodup ∧ Invariant (initialMachine b).resources := by
  have rule := structure_sound hs
  cases he : p.blocks[0]? with
  | none =>
    have empty : p.blocks = [] := by simpa using he
    exact False.elim (rule.nonempty empty)
  | some b =>
    have unique := block_owners_unique rule (List.mem_of_getElem? he)
    exact ⟨b, rfl, (rule.blocks b 0 he).1, unique, initial_safe _ unique⟩

/-- Structural and ownership checker acceptance discharge all static premises.
The execution starts at block zero; following the operational semantics remains a premise. -/
theorem checked_execution_safe {p : Program} (hs : structureOK p = true)
    (hc : p.blocks.all (blockCheck p) = true) (entry : p.blocks[0]? = some b)
    (run : Execution p (initialMachine b) t) :
    Invariant t.resources ∧ Ready p t ∧ (Halt p t ∨ ∃ u, MachineStep p t u) := by
  exact verified_execution_safe hc (structure_wellFormed hs) (List.mem_of_getElem? entry)
    (block_owners_unique (structure_sound hs) (List.mem_of_getElem? entry)) run

/-- A checked execution that returns normally transfers every live identity. -/
theorem checked_normal_return {p : Program} (hs : structureOK p = true)
    (hc : p.blocks.all (blockCheck p) = true) (entry : p.blocks[0]? = some b)
    (run : Execution p (initialMachine b) ⟨[], .ret v, vs, ids, dead, n⟩) :
    ∃ out, Route (if lookup p.env v == some .owner then [v] else []) vs ids out ∧
      ids.Perm out ∧ out.length ≤ 1 := by
  have safe := checked_execution_safe hs hc entry run
  have progress := machine_progress safe.2.1 safe.1.1
  rcases progress with halt | ⟨next, step⟩
  · exact normal_return_no_leak halt
  · cases step with
    | edge chosen => cases chosen

end Ownership
