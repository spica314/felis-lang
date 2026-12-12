/- Composable typed heap operations. Snapshot checking is an entry boundary;
execution itself never checks its post-state for safety. This is not yet the
static whole-program CFG/callback machine. -/
import Ownership.HeapAllocation
namespace Ownership.HeapOperations
open Ownership.PayloadTree Ownership.TypedHeap Ownership.RcCopy

structure State where
  values : TypedHeap.State
  heap : RcHeapAccounting.State

def Safe (s : State) : Prop :=
  Valid s.values ∧ RcHeapAccounting.Invariant s.heap ∧
    HeapSnapshot.Matches s.values s.heap

inductive Op where
  | allocate (schema : Nat)
  | read
  deriving DecidableEq, Repr

/-- The counter and full heap ledger are threaded across operations. A read
keeps the operand in its active frame and installs only its fresh clone in the
callback temporary list. Allocation moves the entire top payload into storage. -/
inductive Step : Op → State → State → Prop where
  | allocate : s.values.frames = (payload :: rest) :: saved →
      HeapAllocation.allocate s.values schema s.heap.ledger.nextRight = some values →
      Step (.allocate schema) s
        ⟨values,RcHeapAccounting.fresh s.heap ((handles payload).map Handle.right)⟩
  | read : s.values.frames = (.rc schema h :: rest) :: saved →
      TypedHeap.read s.values (.rc schema h) s.heap.ledger.nextRight = some (.pair (.rc schema h) cloned,k) →
      RetainBatch.run (handles payload) s.heap = some (heap,handles cloned) →
      ViewRule s.values (.rc schema h) payload →
      Step .read s ⟨TypedHeap.addClone s.values cloned,heap⟩

/-- Safety is proved from the source invariant and actual operations, not
assumed in Step or recovered by checking the destination snapshot. -/
theorem step_preserves (safe : Safe s) (step : Step op s t) : Safe t := by
  obtain ⟨valid,accounting,corr⟩ := safe
  cases step with
  | allocate frames done =>
    obtain ⟨payload,rest,saved,source,valid',safe',matches'⟩ :=
      HeapAllocation.allocate_matches valid accounting corr done
    rw [frames] at source
    obtain ⟨⟨rfl,rfl⟩,rfl⟩ := List.cons.inj source
    exact ⟨valid',safe',matches'⟩
  | read frames done run view =>
    obtain ⟨payload,cloned,heap,eq,view',clone,valid',safe',matches',run'⟩ :=
      HeapSnapshot.read_state valid accounting corr done
    have clonedEq := Val.pair.inj eq
    cases clonedEq.2
    have payloadEq := Option.some.inj ((TypedHeap.view_complete view').symm.trans (TypedHeap.view_complete view))
    subst payload
    rw [run] at run'
    have heapEq := (Prod.mk.inj (Option.some.inj run')).1
    cases heapEq
    exact ⟨valid',safe',matches'⟩

inductive Execution : State → State → Prop where
  | refl : Execution s s
  | next : Step op s t → Execution t u → Execution s u

theorem execution_safe (safe : Safe s) (run : Execution s t) : Safe t := by
  induction run with
  | refl => exact safe
  | next step _ ih => exact ih (step_preserves safe step)

/-- Only entry uses the snapshot checker. The semantic invariant then composes
through any finite sequence of the modeled read/allocation operations. -/
theorem checked_execution_safe (checked : HeapSnapshot.checkAll values ledger = true)
    (run : Execution ⟨values,HeapSnapshot.accounting ledger⟩ t) : Safe t :=
  execution_safe (s := ⟨values,HeapSnapshot.accounting ledger⟩)
    (HeapSnapshot.accepted_matches checked) run

/-- Static operation context includes active/saved frames and callback clones. -/
structure Context where
  frames : List (List Ty)
  temporary : List Ty
  deriving DecidableEq, Repr

def context (s : TypedHeap.State) : Context :=
  ⟨s.frames.map (List.map typeOf),s.temporary.map typeOf⟩

inductive OpRule (schemas : Schemas) : Op → Context → Context → Prop where
  | allocate : schemas[schema]? = some payload →
      OpRule schemas (.allocate schema) ⟨(payload :: rest) :: saved,temps⟩
        ⟨(.rc schema :: rest) :: saved,temps⟩
  | read : schemas[schema]? = some payload → cloneable payload = true →
      OpRule schemas .read ⟨(.rc schema :: rest) :: saved,temps⟩
        ⟨(.rc schema :: rest) :: saved,payload :: temps⟩

def checkOp (schemas : Schemas) (op : Op) (input : Context) : Option Context := do
  let (top :: rest) :: saved := input.frames | none
  match op with
  | .allocate schema =>
      if schemas[schema]? = some top then
        return ⟨(.rc schema :: rest) :: saved,input.temporary⟩
      else none
  | .read =>
      let .rc schema := top | none
      let payload ← schemas[schema]?
      if cloneable payload then
        return ⟨(.rc schema :: rest) :: saved,payload :: input.temporary⟩
      else none

inductive CodeRule (schemas : Schemas) : List Op → Context → Context → Prop where
  | nil : CodeRule schemas [] ctx ctx
  | cons : OpRule schemas op input middle → CodeRule schemas ops middle output →
      CodeRule schemas (op :: ops) input output

def checkCode (schemas : Schemas) : List Op → Context → Option Context
  | [],ctx => some ctx
  | op :: ops,ctx => do checkCode schemas ops (← checkOp schemas op ctx)

theorem checkOp_complete (rule : OpRule schemas op input output) :
    checkOp schemas op input = some output := by
  cases rule with
  | allocate schema => simp [checkOp,schema]
  | read schema canClone => simp [checkOp,schema,canClone]

theorem checkOp_sound (done : checkOp schemas op input = some output) :
    OpRule schemas op input output := by
  rcases input with ⟨frames,temps⟩
  cases frames with
  | nil => simp [checkOp] at done
  | cons active saved =>
    cases active with
    | nil => simp [checkOp] at done
    | cons top rest =>
      cases op with
      | allocate schema =>
        by_cases same : schemas[schema]? = some top
        · simp [checkOp,same] at done
          subst output
          exact .allocate same
        · simp [checkOp,same] at done
      | read =>
        cases top <;> try simp [checkOp] at done
        rename_i schema
        cases lookup : schemas[schema]? with
        | none => simp [lookup] at done
        | some payload =>
          cases cloneEq : cloneable payload with
          | false => simp [lookup,cloneEq] at done
          | true =>
            simp [lookup,cloneEq] at done
            subst output
            exact .read lookup cloneEq

theorem checkCode_sound (done : checkCode schemas ops input = some output) :
    CodeRule schemas ops input output := by
  induction ops generalizing input with
  | nil => cases done; exact .nil
  | cons op ops ih =>
    cases head : checkOp schemas op input with
    | none => simp [checkCode,head] at done
    | some middle =>
      exact .cons (checkOp_sound head) (ih (by simpa [checkCode,head] using done))

theorem checkCode_complete (rule : CodeRule schemas ops input output) :
    checkCode schemas ops input = some output := by
  induction rule with
  | nil => rfl
  | cons head _ ih => simp [checkCode,checkOp_complete head,ih]

theorem context_top (eq : (context values).frames = (ty :: rest) :: saved) :
    ∃ payload tail callers,
      values.frames = (payload :: tail) :: callers ∧ typeOf payload = ty := by
  cases frames : values.frames with
  | nil => simp [context,frames] at eq
  | cons active callers =>
    cases active with
    | nil => simp [context,frames] at eq
    | cons payload tail =>
      refine ⟨payload,tail,callers,rfl,?_⟩
      simp only [context,frames,List.map_cons,List.cons.injEq] at eq
      exact eq.1.1

/-- A statically accepted operation is never stuck in a safe matching heap.
No cloneability or valid-result assumption is built into the operational step. -/
theorem progress (safe : Safe s) (rule : OpRule s.values.schemas op (context s.values) output) :
    ∃ t, Step op s t := by
  generalize ctxEq : context s.values = ctx at rule
  cases rule with
  | allocate schemaLookup =>
    rename_i schema payloadTy restTy savedTy temps
    obtain ⟨payload,rest,saved,frames,ty⟩ := context_top (congrArg Context.frames ctxEq)
    have done : HeapAllocation.allocate s.values schema s.heap.ledger.nextRight = some
        {s.values with
          objects := s.values.objects ++ [some ⟨schema,payload⟩]
          frames := (.rc schema ⟨s.heap.ledger.nextRight,s.values.objects.length⟩ :: rest) :: saved} := by
      simp [HeapAllocation.allocate,frames,ty,schemaLookup]
    exact ⟨_,.allocate frames done⟩
  | read schemaLookup cloneable =>
    rename_i schema payloadTy restTy savedTy temps
    obtain ⟨operand,rest,saved,frames,ty⟩ := context_top (congrArg Context.frames ctxEq)
    cases operand <;> simp only [typeOf] at ty <;> try contradiction
    rename_i actual h
    have sameSchema : actual = schema := Ty.rc.inj ty
    subst actual
    have member : Val.rc schema h ∈ operands s.values := by simp [operands,frames]
    have typed := safe.1.2.1 (.rc schema h) (operand_root member)
    obtain ⟨object,lookup,same⟩ := rc_identity typed
    obtain ⟨schemaTy,payloadTyped,rank⟩ := safe.1.2.2.1 _ _ lookup
    have payloadType : typeOf object.payload = payloadTy := by
      rw [same,schemaLookup] at schemaTy
      exact (Option.some.inj schemaTy).symm
    obtain ⟨cloned,k,clone⟩ := clone_complete (v := object.payload) (n := s.heap.ledger.nextRight)
      (by simpa [payloadType] using cloneable)
    have view : ViewRule s.values (.rc schema h) object.payload := .root member lookup same
    have done := TypedHeap.read_complete (ReadRule.read view clone)
    obtain ⟨payload,cloned',heap,eq,view',_,_,run,_,_,_⟩ :=
      HeapSnapshot.read_retention safe.1 safe.2.1 safe.2.2 done
    have clonedEq := (Val.pair.inj eq).2
    cases clonedEq
    have payloadEq := Option.some.inj
      ((TypedHeap.view_complete view').symm.trans (TypedHeap.view_complete view))
    subst payload
    exact ⟨_,.read frames done run view⟩

/-- The schema table is immutable under both operations. -/
theorem step_schemas (step : Step op s t) : t.values.schemas = s.values.schemas := by
  cases step with
  | allocate _ done => cases HeapAllocation.allocation_sound done; rfl
  | read => rfl

/-- Actual value-tree types agree with the independent static operation rule. -/
theorem step_typing (safe : Safe s) (step : Step op s t) :
    OpRule s.values.schemas op (context s.values) (context t.values) := by
  cases step with
  | allocate frames done =>
    cases HeapAllocation.allocation_sound done with
    | allocate frames' schemaLookup =>
      simp only [frames,List.cons.injEq] at frames'
      obtain ⟨⟨rfl,rfl⟩,rfl⟩ := frames'
      simpa only [context,frames,List.map_cons,typeOf] using
        (OpRule.allocate (rest := _) (saved := _) (temps := _) schemaLookup)
  | read frames done _ view =>
    cases TypedHeap.read_sound done with
    | read view' clone =>
      have viewEq := Option.some.inj
        ((TypedHeap.view_complete view').symm.trans (TypedHeap.view_complete view))
      subst_vars
      cases view with
      | root member lookup same =>
        have schemaLookup := (safe.1.2.2.1 _ _ lookup).1
        rw [same] at schemaLookup
        have cloneTy := clone_type clone
        have canClone := clone_rule_cloneable clone
        simpa only [context,frames,TypedHeap.addClone,List.map_cons,typeOf,← cloneTy] using
          (OpRule.read (rest := _) (saved := _) (temps := _) schemaLookup canClone)

structure Machine where
  code : List Op
  resources : State

def Ready (schemas : Schemas) (output : Context) (m : Machine) : Prop :=
  m.resources.values.schemas = schemas ∧
    CodeRule schemas m.code (context m.resources.values) output

inductive MachineStep : Machine → Machine → Prop where
  | instruction : Step op s t → MachineStep ⟨op :: ops,s⟩ ⟨ops,t⟩

inductive Run : Machine → Machine → Prop where
  | refl : Run s s
  | next : MachineStep s t → Run t u → Run s u

theorem ready_preserved (safe : Safe s.resources) (ready : Ready schemas output s)
    (step : MachineStep s t) : Ready schemas output t := by
  cases step with
  | instruction instruction =>
    obtain ⟨schemasEq,code⟩ := ready
    cases code with
    | cons head tail =>
      have actual := step_typing safe instruction
      rw [schemasEq] at actual
      have same := Option.some.inj ((checkOp_complete head).symm.trans (checkOp_complete actual))
      cases same
      exact ⟨(step_schemas instruction).trans schemasEq,tail⟩

theorem machine_progress (safe : Safe s.resources) (ready : Ready schemas output s) :
    s.code = [] ∨ ∃ t, MachineStep s t := by
  rcases s with ⟨code,res⟩
  cases code with
  | nil => exact .inl rfl
  | cons op ops =>
    obtain ⟨schemasEq,codeRule⟩ := ready
    cases codeRule with
    | cons head tail =>
      rw [← schemasEq] at head
      obtain ⟨t,step⟩ := progress safe head
      exact .inr ⟨_,.instruction step⟩

theorem machine_safe (safe : Safe s.resources) (ready : Ready schemas output s)
    (run : Run s t) : Safe t.resources ∧ Ready schemas output t ∧
      (t.code = [] ∨ ∃ u, MachineStep t u) := by
  induction run with
  | refl => exact ⟨safe,ready,machine_progress safe ready⟩
  | next step _ ih =>
    have ready' := ready_preserved safe ready step
    cases step with
    | instruction instruction =>
      exact ih (step_preserves safe instruction) ready'

/-- Schema identity, empty stacks and opaque payload cloneability are checked
before execution, including code that is never dynamically reached. -/
example : checkOp [.copy,.copy] (.allocate 1) ⟨[[.copy]],[]⟩ = some ⟨[[.rc 1]],[]⟩ := by decide
example : checkOp [.copy] (.allocate 1) ⟨[[.copy]],[]⟩ = none := by decide
example : checkOp [.copy] (.allocate 0) ⟨[[.rc 0]],[]⟩ = none := by decide
example : checkOp [.opaque] .read ⟨[[.rc 0]],[]⟩ = none := by decide
example : checkCode [.copy] [.allocate 0,.read] ⟨[[.copy]],[]⟩ =
    some ⟨[[.rc 0]],[.copy]⟩ := by decide
example : checkOp [.copy] .read ⟨[[]],[]⟩ = none := by decide

end Ownership.HeapOperations
