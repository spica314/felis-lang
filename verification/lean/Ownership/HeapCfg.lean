/- Static whole-context CFG for the composable allocation/read subset. All blocks
and both branch edges are checked. Callback entry/return and release continuations
require a further machine extension; they are not hidden as safe summaries. -/
import Ownership.HeapOperations
import Ownership.DropEntry
namespace Ownership.HeapOperations.Cfg
open Ownership.PayloadTree Ownership.TypedHeap

inductive Term where
  | ret | trap | br (target : Nat) | cond (yes no : Nat)
  deriving DecidableEq, Repr

structure Block where
  input : Context
  code : List Op
  term : Term
  deriving Repr

structure Program where
  schemas : Schemas
  input : Context
  result : Ty
  blocks : List Block
  deriving Repr

def contextOK (schemas : Schemas) (ctx : Context) : Bool :=
  ctx.frames.all (fun frame => frame.all (wellFormed schemas)) &&
    ctx.temporary.all (wellFormed schemas)

def targetCheck (p : Program) (index : Nat) (ctx : Context) : Bool :=
  match p.blocks[index]? with
  | none => false
  | some b => decide (b.input = ctx)

def termCheck (p : Program) (term : Term) (ctx : Context) : Bool :=
  match term with
  | .ret => decide (ctx = ⟨[[p.result]],[]⟩)
  | .trap => true
  | .br target => targetCheck p target ctx
  | .cond yes no => targetCheck p yes ctx && targetCheck p no ctx

def blockCheck (p : Program) (b : Block) : Bool :=
  contextOK p.schemas b.input &&
    match checkCode p.schemas b.code b.input with
    | none => false
    | some output => termCheck p b.term output

def accepted (p : Program) : Bool :=
  p.schemas.all (wellFormed p.schemas) && wellFormed p.schemas p.result &&
    (match p.blocks[0]? with
    | none => false
    | some b => decide (b.input = p.input)) && p.blocks.all (blockCheck p)

inductive TermRule (p : Program) : Term → Context → Prop where
  | ret : TermRule p .ret ⟨[[p.result]],[]⟩
  | trap : TermRule p .trap ctx
  | br : p.blocks[index]? = some block → block.input = ctx → TermRule p (.br index) ctx
  | cond : p.blocks[yes]? = some y → y.input = ctx →
      p.blocks[no]? = some n → n.input = ctx → TermRule p (.cond yes no) ctx

def ProgramRule (p : Program) : Prop :=
  ∀ b ∈ p.blocks, contextOK p.schemas b.input = true ∧
    ∃ output, CodeRule p.schemas b.code b.input output ∧ TermRule p b.term output

theorem target_sound (checked : targetCheck p index ctx = true) :
    ∃ b, p.blocks[index]? = some b ∧ b.input = ctx := by
  cases lookup : p.blocks[index]? with
  | none => simp [targetCheck,lookup] at checked
  | some b => exact ⟨b,rfl,by simpa [targetCheck,lookup] using checked⟩

theorem term_sound (checked : termCheck p term ctx = true) : TermRule p term ctx := by
  cases term with
  | ret =>
    have same : ctx = ⟨[[p.result]],[]⟩ := by simpa [termCheck] using checked
    subst ctx
    exact .ret
  | trap => exact .trap
  | br index =>
    obtain ⟨b,lookup,eq⟩ := target_sound checked
    exact .br lookup eq
  | cond yes no =>
    have both := Bool.and_eq_true_iff.mp checked
    obtain ⟨y,lookupY,eqY⟩ := target_sound both.1
    obtain ⟨n,lookupN,eqN⟩ := target_sound both.2
    exact .cond lookupY eqY lookupN eqN

theorem checker_sound (checked : accepted p = true) : ProgramRule p := by
  have blocks : p.blocks.all (blockCheck p) = true := (Bool.and_eq_true_iff.mp checked).2
  intro b member
  have localCheck := Bool.and_eq_true_iff.mp (List.all_eq_true.mp blocks b member)
  refine ⟨localCheck.1,?_⟩
  cases done : checkCode p.schemas b.code b.input with
  | none => simp [done] at localCheck
  | some output =>
    exact ⟨output,checkCode_sound done,term_sound (by simpa [done] using localCheck.2)⟩

structure Machine where
  code : List Op
  term : Term
  resources : State

def Ready (p : Program) (m : Machine) : Prop :=
  m.resources.values.schemas = p.schemas ∧
    ∃ output, CodeRule p.schemas m.code (context m.resources.values) output ∧
      TermRule p m.term output

inductive Chosen : Term → Nat → Prop where
  | br : Chosen (.br index) index
  | yes : Chosen (.cond y n) y
  | no : Chosen (.cond y n) n

inductive Step (p : Program) : Machine → Machine → Prop where
  | instruction : HeapOperations.Step op s t →
      Step p ⟨op :: ops,term,s⟩ ⟨ops,term,t⟩
  | edge : Chosen term index → p.blocks[index]? = some b →
      Step p ⟨[],term,s⟩ ⟨b.code,b.term,s⟩

inductive Halt : Machine → Prop where
  | ret : context s.values = ⟨[[ty]],[]⟩ → Halt ⟨[],.ret,s⟩
  | trap : Halt ⟨[],.trap,s⟩

inductive Execution (p : Program) : Machine → Machine → Prop where
  | refl : Execution p s s
  | next : Step p s t → Execution p t u → Execution p s u

theorem chosen_target (rule : TermRule p term ctx) (chosen : Chosen term index) :
    ∃ b, p.blocks[index]? = some b ∧ b.input = ctx := by
  cases chosen <;> cases rule <;> exact ⟨_,by assumption,by assumption⟩

theorem step_safe (safe : Safe s.resources) (step : Step p s t) : Safe t.resources := by
  cases step with
  | instruction step => exact step_preserves safe step
  | edge => exact safe

theorem ready_preserved (safe : Safe s.resources) (ready : Ready p s)
    (program : ProgramRule p) (step : Step p s t) : Ready p t := by
  obtain ⟨schemaEq,output,code,term⟩ := ready
  cases step with
  | instruction step =>
    cases code with
    | cons head tail =>
      have actual := step_typing safe step
      rw [schemaEq] at actual
      have same := Option.some.inj ((checkOp_complete head).symm.trans (checkOp_complete actual))
      cases same
      exact ⟨(step_schemas step).trans schemaEq,output,tail,term⟩
  | edge chosen lookup =>
    cases code
    obtain ⟨b,found,inputEq⟩ := chosen_target term chosen
    rw [lookup] at found
    cases found
    obtain ⟨_,output,code,term⟩ := program _ (List.mem_of_getElem? lookup)
    rw [inputEq] at code
    exact ⟨schemaEq,output,code,term⟩

theorem progress (safe : Safe s.resources) (ready : Ready p s) :
    Halt s ∨ ∃ t, Step p s t := by
  rcases s with ⟨ops,term,res⟩
  obtain ⟨schemas,output,code,termRule⟩ := ready
  cases ops with
  | cons op ops =>
    cases code with
    | cons head tail =>
      rw [← schemas] at head
      obtain ⟨t,step⟩ := HeapOperations.progress safe head
      exact .inr ⟨_,.instruction step⟩
  | nil =>
    cases code
    generalize contextEq : context res.values = ctx at termRule
    cases termRule with
    | ret => exact .inl (.ret contextEq)
    | trap => exact .inl .trap
    | br lookup _ => exact .inr ⟨_,.edge .br lookup⟩
    | cond yes _ _ _ => exact .inr ⟨_,.edge .yes yes⟩

theorem execution_safe (safe : Safe s.resources) (ready : Ready p s) (program : ProgramRule p)
    (run : Execution p s t) :
    Safe t.resources ∧ Ready p t ∧ (Halt t ∨ ∃ u, Step p t u) := by
  induction run with
  | refl => exact ⟨safe,ready,progress safe ready⟩
  | next step _ ih =>
    exact ih (step_safe safe step) (ready_preserved safe ready program step)

theorem entry_rule (checked : accepted p = true) :
    ∃ b, p.blocks[0]? = some b ∧ b.input = p.input := by
  have entry := (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp checked).1).2
  cases lookup : p.blocks[0]? with
  | none => simp [lookup] at entry
  | some b => exact ⟨b,rfl,by simpa [lookup] using entry⟩

/-- Static checking plus one entry snapshot check entail safety/readiness and
progress at every finite CFG prefix, including either conditional successor
and arbitrarily many backedges. -/
theorem checked_execution_safe (checked : accepted p = true)
    (snapshot : HeapSnapshot.checkAll values ledger = true)
    (schemas : values.schemas = p.schemas) (input : context values = p.input)
    (entry : p.blocks[0]? = some b)
    (run : Execution p ⟨b.code,b.term,⟨values,HeapSnapshot.accounting ledger⟩⟩ t) :
    Safe t.resources ∧ Ready p t ∧ (Halt t ∨ ∃ u, Step p t u) := by
  have program := checker_sound checked
  obtain ⟨first,lookup,inputEq⟩ := entry_rule checked
  rw [entry] at lookup
  cases lookup
  obtain ⟨_,output,code,term⟩ := program _ (List.mem_of_getElem? entry)
  have ready : Ready p ⟨b.code,b.term,⟨values,HeapSnapshot.accounting ledger⟩⟩ := by
    refine ⟨schemas,output,?_,term⟩
    rw [input,← inputEq]
    exact code
  exact execution_safe (s := ⟨b.code,b.term,⟨values,HeapSnapshot.accounting ledger⟩⟩)
    (HeapSnapshot.accepted_matches snapshot) ready program run

/-- Full location correspondence turns a one-result/no-temporary return into
result-rooted heap reachability, rather than a drop-then-return special case. -/
theorem return_heap (safe : Safe state) (frames : state.values.frames = [[result]])
    (temporary : state.values.temporary = []) (positive : 0 < state.heap.ledger.counts object) :
    ScopedDisposal.RootedAt state.heap (handles result) object := by
  have reachable := RcHeapAccounting.live_reachable safe.2.1 object positive
  clear positive
  induction reachable with
  | root member root =>
    have origin := HeapSnapshot.root_origin safe.2.2 member root
    simp only [roots,frames,temporary,List.flatten_cons,List.flatten_nil,List.append_nil,
      List.flatMap_cons,List.flatMap_nil,List.append_nil] at origin
    exact .root origin member root
  | child member host _ ih => exact .child member host ih

theorem context_return (eq : context values = ⟨[[ty]],[]⟩) :
    ∃ result, values.frames = [[result]] ∧ values.temporary = [] ∧ typeOf result = ty := by
  have frameEq := congrArg Context.frames eq
  have tempEq := congrArg Context.temporary eq
  have empty : values.temporary = [] := by simpa [context] using tempEq
  cases frames : values.frames with
  | nil => simp [context,frames] at frameEq
  | cons active saved =>
    cases active with
    | nil => simp [context,frames] at frameEq
    | cons result rest =>
      simp only [context,frames,List.map_cons,List.cons.injEq,List.map_eq_nil_iff] at frameEq
      obtain ⟨⟨typeEq,rfl⟩,rfl⟩ := frameEq
      exact ⟨result,rfl,empty,typeEq⟩

theorem ret_context (rule : TermRule p .ret ctx) : ctx = ⟨[[p.result]],[]⟩ := by
  cases rule
  rfl

theorem checked_normal_return (checked : accepted p = true)
    (snapshot : HeapSnapshot.checkAll values ledger = true)
    (schemas : values.schemas = p.schemas) (input : context values = p.input)
    (entry : p.blocks[0]? = some b)
    (run : Execution p ⟨b.code,b.term,⟨values,HeapSnapshot.accounting ledger⟩⟩ ⟨[],.ret,state⟩) :
    ∃ result, state.values.frames = [[result]] ∧ state.values.temporary = [] ∧
      typeOf result = p.result ∧
      (∀ object, 0 < state.heap.ledger.counts object →
        ScopedDisposal.RootedAt state.heap (handles result) object) := by
  obtain ⟨safe,ready,_⟩ := checked_execution_safe checked snapshot schemas input entry run
  obtain ⟨_,output,code,term⟩ := ready
  cases code
  obtain ⟨result,frames,temporary,ty⟩ := context_return (ret_context term)
  exact ⟨result,frames,temporary,ty,fun object positive => return_heap safe frames temporary positive⟩

def allocationExample : Program :=
  ⟨[.copy],⟨[[.copy]],[]⟩,.rc 0,
    [⟨⟨[[.copy]],[]⟩,[.allocate 0],.cond 1 2⟩,
     ⟨⟨[[.rc 0]],[]⟩,[],.cond 1 2⟩,
     ⟨⟨[[.rc 0]],[]⟩,[],.ret⟩]⟩

example : accepted allocationExample = true := by decide
example : accepted {allocationExample with
    blocks := allocationExample.blocks ++ [⟨⟨[[.copy]],[]⟩,[.read],.trap⟩]} = false := by decide
example : accepted {allocationExample with
    blocks := [⟨⟨[[.copy]],[]⟩,[.allocate 0],.cond 1 99⟩] ++ allocationExample.blocks.tail} = false := by decide
example : accepted {allocationExample with
    blocks := [⟨⟨[[.copy]],[]⟩,[.allocate 0,.read],.ret⟩]} = false := by decide
example : accepted {allocationExample with
    blocks := allocationExample.blocks ++ [⟨⟨[[.rc 99]],[]⟩,[],.trap⟩]} = false := by decide

end Ownership.HeapOperations.Cfg
