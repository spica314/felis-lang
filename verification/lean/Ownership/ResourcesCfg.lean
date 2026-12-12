import Ownership.Resources
namespace Ownership.Resources.Cfg
open Ownership.Resources
inductive Term where
  | ret | trap | br (target : Nat) | cond (yes no : Nat)
  deriving Repr
structure Block where
  input : List Ty
  code : List Op
  term : Term
  deriving Repr
structure Program where
  result : Ty
  blocks : List Block
  deriving Repr

def targetCheck (p : Program) (blockId : Nat) (ts : List Ty) : Bool :=
  match p.blocks[blockId]? with
  | none => false
  | some b => decide (b.input = ts)
def termCheck (p : Program) (term : Term) (ts : List Ty) : Bool :=
  match term with
  | .ret => decide (ts = [p.result])
  | .trap => true
  | .br blockId => targetCheck p blockId ts
  | .cond y n => targetCheck p y ts && targetCheck p n ts
def blockCheck (p : Program) (b : Block) : Bool :=
  match checkCode b.code b.input with
  | .error _ => false
  | .ok ts => termCheck p b.term ts
def accepted (p : Program) : Bool :=
  (match p.blocks[0]? with | none => false | some b => decide (b.input = [])) &&
  p.blocks.all (blockCheck p)

inductive TermRule (p : Program) : Term → List Ty → Prop where
  | ret : TermRule p .ret [p.result]
  | trap : TermRule p .trap ts
  | br : p.blocks[blockId]? = some b → b.input = ts → TermRule p (.br blockId) ts
  | cond : p.blocks[y]? = some yes → yes.input = ts →
      p.blocks[n]? = some no → no.input = ts → TermRule p (.cond y n) ts

def ProgramRule (p : Program) : Prop :=
  ∀ b ∈ p.blocks, ∃ ts, CodeRule b.code b.input ts ∧ TermRule p b.term ts

theorem target_sound (h : targetCheck p blockId ts = true) :
    ∃ b, p.blocks[blockId]? = some b ∧ b.input = ts := by
  cases he : p.blocks[blockId]? with
  | none => simp [targetCheck,he] at h
  | some b => exact ⟨b,rfl,by simpa [targetCheck,he] using h⟩
theorem term_sound (h : termCheck p term ts = true) : TermRule p term ts := by
  cases term with
  | ret => have ht : ts = [p.result] := by simpa [termCheck] using h
           subst ts; exact .ret
  | trap => exact .trap
  | br blockId => obtain ⟨b,hb,ht⟩ := target_sound h; exact .br hb ht
  | cond y n =>
    have hs : targetCheck p y ts = true ∧ targetCheck p n ts = true := by simpa [termCheck] using h
    obtain ⟨yes,hy,hty⟩ := target_sound hs.1
    obtain ⟨no,hn,htn⟩ := target_sound hs.2
    exact .cond hy hty hn htn

theorem checker_sound (h : accepted p = true) : ProgramRule p := by
  have pair : (match p.blocks[0]? with | none => false | some b => decide (b.input = [])) = true ∧ p.blocks.all (blockCheck p) = true := by simpa only [accepted,Bool.and_eq_true] using h
  have all := pair.2
  intro b hb
  have check := List.all_eq_true.mp all b hb
  cases hc : checkCode b.code b.input with
  | error e => simp [blockCheck,hc] at check
  | ok ts => exact ⟨ts,checkCode_sound hc,term_sound (by simpa [blockCheck,hc] using check)⟩

structure Machine where
  code : List Op
  term : Term
  resources : State
  deriving Repr

def Ready (p : Program) (s : Machine) : Prop :=
  ∃ ts, CodeRule s.code (s.resources.values.map typeOf) ts ∧ TermRule p s.term ts

inductive Chosen : Term → Nat → Prop where
  | br : Chosen (.br blockId) blockId
  | yes : Chosen (.cond y n) y
  | no : Chosen (.cond y n) n
inductive Step (p : Program) : Machine → Machine → Prop where
  | instruction : Resources.Step op s t → Step p ⟨op :: ops,term,s⟩ ⟨ops,term,t⟩
  | edge : Chosen term blockId → p.blocks[blockId]? = some b →
      Step p ⟨[],term,s⟩ ⟨b.code,b.term,s⟩
inductive Halt : Machine → Prop where
  | ret : NormalReturn s v → Halt ⟨[],.ret,s⟩
  | trap : Halt ⟨[],.trap,s⟩
  | tag : TagTrap op s → Halt ⟨op :: ops,term,s⟩

theorem rule_unique (ha : Rule op ts us) (hb : Rule op ts vs) : us = vs := by
  exact Except.ok.inj ((check_complete ha).symm.trans (check_complete hb))

theorem chosen_target (h : TermRule p term ts) (hc : Chosen term blockId) :
    ∃ b, p.blocks[blockId]? = some b ∧ b.input = ts := by
  cases hc <;> cases h <;> exact ⟨_,by assumption,by assumption⟩

theorem ready_preserved (h : Step p s t) (hr : Ready p s) (hp : ProgramRule p) : Ready p t := by
  cases h with
  | instruction he =>
    obtain ⟨ts,code,term⟩ := hr
    cases code with
    | cons head tail =>
      have types := rule_unique head (step_typing he)
      rw [types] at tail
      exact ⟨ts,tail,term⟩
  | edge chosen found =>
    obtain ⟨ts,code,term⟩ := hr
    cases code
    obtain ⟨target,lookup,types⟩ := chosen_target term chosen
    rw [found] at lookup
    cases lookup
    obtain ⟨out,rules,term⟩ := hp _ (List.mem_of_getElem? found)
    rw [types] at rules
    exact ⟨out,rules,term⟩

theorem progress (hr : Ready p s) : Halt s ∨ ∃ t, Step p s t := by
  rcases s with ⟨code,term,res⟩
  obtain ⟨ts,rules,termRule⟩ := hr
  cases code with
  | cons op ops =>
    cases rules with
    | cons head tail =>
      rcases checked_progress (check_complete head) with ⟨t,run⟩ | trap
      · exact .inr ⟨_,.instruction (run_sound run)⟩
      · exact .inl (.tag trap)
  | nil =>
    cases rules
    generalize ht : res.values.map typeOf = input at termRule
    cases termRule with
    | trap => exact .inl .trap
    | ret =>
      have len : res.values.length = 1 := by
        simpa using congrArg List.length ht
      obtain ⟨v,hv⟩ := List.length_eq_one_iff.mp len
      exact .inl (.ret hv)
    | br found types => exact .inr ⟨_,.edge .br found⟩
    | cond yes ty no tn => exact .inr ⟨_,.edge .yes yes⟩

inductive Execution (p : Program) : Machine → Machine → Prop where
  | refl : Execution p s s
  | next : Execution p s t → Step p t u → Execution p s u

theorem step_resources (h : Step p s t) : Resources.Prefix s.resources t.resources := by
  cases h with
  | instruction he => exact .next .refl he
  | edge => exact .refl

theorem prefix_trans (hab : Resources.Prefix a b) (hbc : Resources.Prefix b c) : Resources.Prefix a c := by
  induction hbc with
  | refl => exact hab
  | next _ step ih => exact .next ih step

theorem execution_resources (h : Execution p s t) : Resources.Prefix s.resources t.resources := by
  induction h with
  | refl => exact .refl
  | next _ step ih => exact prefix_trans ih (step_resources step)

def start (p : Program) : Option Machine :=
  p.blocks[0]?.map (fun b => ⟨b.code,b.term,Resources.initial⟩)

theorem start_ready (ha : accepted p = true) (hs : start p = some s) :
    Ready p s ∧ Invariant s.resources := by
  cases hb : p.blocks[0]? with
  | none => simp [start,hb] at hs
  | some b =>
    simp only [start,hb,Option.map_some,Option.some.injEq] at hs
    subst s
    have entry : (match p.blocks[0]? with | none => false | some b => decide (b.input = [])) = true := by
      have pair : (match p.blocks[0]? with | none => false | some b => decide (b.input = [])) = true ∧ p.blocks.all (blockCheck p) = true := by simpa only [accepted,Bool.and_eq_true] using ha
      exact pair.1
    have input : b.input = [] := by simpa [hb] using entry
    obtain ⟨ts,code,term⟩ := checker_sound ha b (List.mem_of_getElem? hb)
    rw [input] at code
    exact ⟨⟨ts,code,term⟩,Resources.initial_safe⟩

theorem checked_execution_safe (ha : accepted p = true) (hs : start p = some s)
    (he : Execution p s t) : Invariant t.resources ∧ Ready p t ∧ (Halt t ∨ ∃ u, Step p t u) := by
  obtain ⟨ready,safe⟩ := start_ready ha hs
  have ready' : Ready p t := by
    induction he with
    | refl => exact ready
    | next _ step ih => exact ready_preserved step ih (checker_sound ha)
  exact ⟨Resources.finite_prefix_safety (execution_resources he) safe,ready',progress ready'⟩

theorem return_value (hr : Ready p ⟨[],.ret,res⟩) :
    ∃ v, NormalReturn res v ∧ typeOf v = p.result := by
  obtain ⟨ts,rules,termRule⟩ := hr
  cases rules
  generalize ht : res.values.map typeOf = input at termRule
  cases termRule with
  | ret =>
    have len : res.values.length = 1 := by simpa using congrArg List.length ht
    obtain ⟨v,hv⟩ := List.length_eq_one_iff.mp len
    exact ⟨v,hv,by simpa [hv] using ht⟩

theorem checked_normal_return (ha : accepted p = true) (hs : start p = some s)
    (he : Execution p s ⟨[],.ret,res⟩) :
    ∃ v, NormalReturn res v ∧ typeOf v = p.result ∧ (rights v).Nodup ∧
      res.retired.Nodup ∧ (∀ i ∈ rights v, i ∉ res.retired) ∧
      (∀ i, i < res.next → i ∈ rights v ∨ i ∈ res.retired) := by
  obtain ⟨safe,ready,_⟩ := checked_execution_safe ha hs he
  obtain ⟨v,hv,ty⟩ := return_value ready
  rw [Resources.Invariant,Resources.normal_return_no_leak hv] at safe
  exact ⟨v,hv,ty,safe.unique,safe.retiredUnique,safe.separated,safe.complete⟩


/-- A typed backedge retires its previous owner's identity, creates a fresh
owner and carries a reconstructed product. Either branch may be selected. -/
def loopExample : Program := ⟨.copy,[
  ⟨[],[.fresh,.copy,.pack],.cond 1 2⟩,
  ⟨[.pair .copy .owner],[.unpack,.discard,.drop,.fresh,.copy,.pack],.cond 1 2⟩,
  ⟨[.pair .copy .owner],[.unpack,.discard,.drop,.copy],.ret⟩]⟩
example : accepted loopExample = true := by decide
example : accepted {loopExample with blocks := loopExample.blocks ++ [⟨[],[.drop],.ret⟩]} = false := by decide
example : accepted ⟨.copy,[⟨[],[],.br 1⟩,⟨[.owner],[.drop,.copy],.ret⟩]⟩ = false := by decide
end Ownership.Resources.Cfg
