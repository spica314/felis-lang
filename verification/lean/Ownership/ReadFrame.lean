/- Suspended whole-owner reads; borrowed paths carry no owning roots. -/
import Ownership.ReadCursor
import Ownership.HeapRelease
import Ownership.HeapOperations
import Ownership.PayloadCallbacks
namespace Ownership.ReadFrame
open PayloadTree TypedHeap RcCopy PayloadCallbacks

theorem replace_temporary (valid : Valid s) (safe : RcHeapAccounting.Invariant a)
    (corr : HeapSnapshot.Matches s a)
    (typed : ∀ v ∈ after, Typed s.schemas s.objects v (typeOf v))
    (handlesEq : s.temporary.flatMap handles = after.flatMap handles)
    (opaqueEq : s.temporary.flatMap opaqueRights = after.flatMap opaqueRights) :
    Valid {s with temporary := after} ∧ RcHeapAccounting.Invariant a ∧
      HeapSnapshot.Matches {s with temporary := after} a := by
  have allHandlesEq : allHandles s = allHandles {s with temporary := after} := by
    simp only [allHandles,allValues,roots,payloads,List.flatMap_append]
    rw [handlesEq]
  have allOpaqueEq : allOpaque s = allOpaque {s with temporary := after} := by
    simp only [allOpaque,allValues,roots,payloads,List.flatMap_append]
    rw [opaqueEq]
  obtain ⟨schemas,rootTyped,objects,unique,opaqueUnique⟩ := valid
  refine ⟨⟨schemas,?_,objects,?_,?_⟩,safe,?_,corr.2.1,?_,corr.2.2.2⟩
  · intro v member
    simp only [roots,List.mem_append] at member
    rcases member with old | new
    · exact rootTyped v (List.mem_append_left _ old)
    · exact typed v new
  · rw [← allHandlesEq]; exact unique
  · rw [← allOpaqueEq]; exact opaqueUnique
  · rw [← allHandlesEq]; exact corr.1
  · intro claim member
    apply corr.2.2.1 claim
    have claimsEq : HeapSnapshot.claims s = HeapSnapshot.claims {s with temporary := after} := by
      simp only [HeapSnapshot.claims,roots,List.flatMap_append,List.map_append]
      rw [handlesEq]
    rw [claimsEq]
    exact member

def append : ReadCursor.Path → ReadCursor.Path → ReadCursor.Path
  | .root,q => q
  | .first p,q => .first (append p q)
  | .second p,q => .second (append p q)
  | .left p,q => .left (append p q)
  | .right p,q => .right (append p q)

inductive Task where
  | clone (path : ReadCursor.Path) (code : CloneCode)
  | pair
  | left (other : Ty)
  | right (other : Ty)
  deriving DecidableEq, Repr

structure State where
  resources : HeapOperations.State
  schema : Nat
  parent : Handle
  tasks : List Task

def Safe (s : State) : Prop :=
  HeapOperations.Safe s.resources ∧
  ∃ saved, s.resources.values.frames = [.rc s.schema s.parent] :: saved

def Select (s : State) (path : ReadCursor.Path) (selected : Val) : Prop :=
  ∃ object, s.resources.values.objects[s.parent.object]? = some (some object) ∧
    object.schema = s.schema ∧ ReadCursor.Projection path object.payload selected

inductive Step : State → State → Prop where
  | copy : s.tasks = .clone path .copy :: tasks → Select s path .copy →
      Step s {s with resources := ⟨addClone s.resources.values .copy,s.resources.heap⟩,tasks := tasks}
  | retain : s.tasks = .clone path (.retain schema) :: tasks →
      Select s path (.rc schema h) →
      RetainBatch.run [h] s.resources.heap = some (heap,[newHandle]) →
      Step s {s with resources := ⟨addClone s.resources.values (.rc schema newHandle),heap⟩,tasks := tasks}
  | pair : s.tasks = .clone path (.pair a b) :: tasks → Select s path (.pair va vb) →
      Step s {s with tasks := (.clone (append path (.first .root)) a ::
        .clone (append path (.second .root)) b :: .pair :: tasks)}
  | left : s.tasks = .clone path (.sum a b) :: tasks → Select s path (.left b.type va) →
      Step s {s with tasks := .clone (append path (.left .root)) a :: .left b.type :: tasks}
  | right : s.tasks = .clone path (.sum a b) :: tasks → Select s path (.right a.type vb) →
      Step s {s with tasks := .clone (append path (.right .root)) b :: .right a.type :: tasks}
  | packPair : s.tasks = .pair :: tasks → s.resources.values.temporary = b :: a :: rest →
      Step s {s with resources := ⟨{s.resources.values with temporary := .pair a b :: rest},s.resources.heap⟩, tasks := tasks}
  | packLeft : s.tasks = .left other :: tasks → s.resources.values.temporary = a :: rest →
      wellFormed s.resources.values.schemas other = true →
      Step s {s with resources := ⟨{s.resources.values with temporary := .left other a :: rest},s.resources.heap⟩, tasks := tasks}
  | packRight : s.tasks = .right other :: tasks → s.resources.values.temporary = b :: rest →
      wellFormed s.resources.values.schemas other = true →
      Step s {s with resources := ⟨{s.resources.values with temporary := .right other b :: rest},s.resources.heap⟩, tasks := tasks}

theorem pack_pair_safe (safe : HeapOperations.Safe s)
    (temps : s.values.temporary = b :: a :: rest) :
    HeapOperations.Safe ⟨{s.values with temporary := .pair a b :: rest},s.heap⟩ := by
  have perm : (roots s.values).Perm (s.values.frames.flatten ++ (a :: b :: rest)) := by
    simp only [roots,temps]
    exact List.Perm.append_left _ (List.Perm.swap _ _ _)
  have moved := HeapRelease.reframe safe.1 safe.2.1 safe.2.2 perm
  have typedA := safe.1.2.1 a (by simp [roots,temps])
  have typedB := safe.1.2.1 b (by simp [roots,temps])
  exact replace_temporary (s := {s.values with temporary := a :: b :: rest}) moved.1 moved.2.1 moved.2.2
    (after := .pair a b :: rest) (by
      intro v member
      simp only [List.mem_cons] at member
      rcases member with rfl | old
      · exact .pair typedA typedB
      · exact safe.1.2.1 v (by simp [roots,temps,old]))
    (by simp [handles]) (by simp [opaqueRights])

private theorem select_view (safe : Safe s) (selected : Select s path v) :
    ∃ payload, ViewRule s.resources.values (.rc s.schema s.parent) payload ∧
      ReadCursor.Projection path payload v := by
  obtain ⟨object,lookup,schema,projection⟩ := selected
  obtain ⟨_,saved,frames⟩ := safe
  exact ⟨object.payload,.root (by simp [operands,frames]) lookup schema,projection⟩

theorem step_safe (safe : Safe s) (step : Step s t) : Safe t := by
  obtain ⟨resourceSafe,saved,frames⟩ := safe
  have safe : Safe s := ⟨resourceSafe,saved,frames⟩
  cases step with
  | pair | left | right => exact safe
  | copy tasks selected =>
    obtain ⟨payload,view,projection⟩ := select_view safe selected
    obtain ⟨heap,run,valid,accounting,corr⟩ := ReadCursor.clone_cursor
      resourceSafe.1 resourceSafe.2.1 resourceSafe.2.2 view projection
      (CloneRule.copy (n := s.resources.heap.ledger.nextRight))
    simp only [handles,RetainBatch.run] at run
    cases run
    exact ⟨⟨valid,accounting,corr⟩,saved,frames⟩
  | retain tasksEq selected run =>
    rename_i tasks path schema h heap newHandle
    obtain ⟨payload,view,projection⟩ := select_view safe selected
    obtain ⟨result,run',valid,accounting,corr⟩ := ReadCursor.clone_cursor
      resourceSafe.1 resourceSafe.2.1 resourceSafe.2.2 view projection
      (CloneRule.rc (schema := schema) (h := h) (n := s.resources.heap.ledger.nextRight))
    rw [show handles (Val.rc schema h) = [h] from rfl] at run'
    obtain ⟨rfl,eq⟩ := Prod.mk.inj (Option.some.inj (run.symm.trans run'))
    have newHandleEq := List.cons.inj eq |>.1
    cases newHandleEq
    exact ⟨⟨valid,accounting,corr⟩,saved,frames⟩
  | packPair tasks temps => exact ⟨pack_pair_safe resourceSafe temps,saved,frames⟩
  | packLeft tasks temps wf =>
    refine ⟨replace_temporary resourceSafe.1 resourceSafe.2.1 resourceSafe.2.2
      (after := .left _ _ :: _) ?_ ?_ ?_,saved,frames⟩
    · intro v member
      simp only [List.mem_cons] at member
      rcases member with rfl | old
      · exact .left wf (resourceSafe.1.2.1 _ (by simp [roots,temps]))
      · exact resourceSafe.1.2.1 _ (by simp [roots,temps,old])
    · simp [temps,handles]
    · simp [temps,opaqueRights]
  | packRight tasks temps wf =>
    refine ⟨replace_temporary resourceSafe.1 resourceSafe.2.1 resourceSafe.2.2
      (after := .right _ _ :: _) ?_ ?_ ?_,saved,frames⟩
    · intro v member
      simp only [List.mem_cons] at member
      rcases member with rfl | old
      · exact .right wf (resourceSafe.1.2.1 _ (by simp [roots,temps]))
      · exact resourceSafe.1.2.1 _ (by simp [roots,temps,old])
    · simp [temps,handles]
    · simp [temps,opaqueRights]

theorem frozen (step : Step s t) :
    t.resources.values.frames = s.resources.values.frames ∧
    t.resources.values.objects = s.resources.values.objects ∧
    t.resources.values.schemas = s.resources.values.schemas := by
  cases step <;> exact ⟨rfl,rfl,rfl⟩

inductive Execution : State → State → Prop where
  | refl : Execution s s
  | next : Step s t → Execution t u → Execution s u

theorem execution_safe (safe : Safe s) (run : Execution s t) : Safe t := by
  induction run with
  | refl => exact safe
  | next step _ ih => exact ih (step_safe safe step)

theorem project_append (p q : ReadCursor.Path) (v : Val) :
    ReadCursor.project (append p q) v = (ReadCursor.project p v).bind (ReadCursor.project q) := by
  induction p generalizing v with
  | root => rfl
  | first p ih | second p ih | left p ih | right p ih =>
    cases v <;> simp [append,ReadCursor.project,ih]

theorem projection_complete (proj : ReadCursor.Projection p v w) :
    ReadCursor.project p v = some w := by
  induction proj <;> simp_all [ReadCursor.project]

/-- A type-level path follows both alternatives; runtime selection separately
requires the matching tag. This never infers that an invalid arm is unreachable. -/
def projectType : ReadCursor.Path → Ty → Option Ty
  | .root,t => some t
  | .first p,.pair a _ => projectType p a
  | .second p,.pair _ b => projectType p b
  | .left p,.sum a _ => projectType p a
  | .right p,.sum _ b => projectType p b
  | _,_ => none

theorem projection_type (proj : ReadCursor.Projection p v w) :
    projectType p (typeOf v) = some (typeOf w) := by
  induction proj <;> simp_all [projectType,typeOf]

/-- Rules check the whole recipe before execution, including both sum arms.
They also account for every intermediate clone value on the work stack. -/
inductive TaskRule (s : State) : Task → List Ty → List Ty → Prop where
  | clone : Select s path v → code.type = typeOf v →
      TaskRule s (.clone path code) stack (code.type :: stack)
  | pair : TaskRule s .pair (b :: a :: stack) (.pair a b :: stack)
  | left : wellFormed s.resources.values.schemas other = true →
      TaskRule s (.left other) (a :: stack) (.sum a other :: stack)
  | right : wellFormed s.resources.values.schemas other = true →
      TaskRule s (.right other) (b :: stack) (.sum other b :: stack)

inductive CodeRule (s : State) : List Task → List Ty → List Ty → Prop where
  | nil : CodeRule s [] stack stack
  | cons : TaskRule s task input middle → CodeRule s tasks middle output →
      CodeRule s (task :: tasks) input output

def select (s : State) (path : ReadCursor.Path) : Option Val := do
  let some object ← s.resources.values.objects[s.parent.object]? | none
  if object.schema != s.schema then none else ReadCursor.project path object.payload

theorem select_sound (done : select s path = some v) : Select s path v := by
  cases lookup : s.resources.values.objects[s.parent.object]? with
  | none => simp [select,lookup] at done
  | some object =>
    cases object with
    | none => simp [select,lookup] at done
    | some object =>
      by_cases same : object.schema = s.schema
      · exact ⟨object,lookup,same,ReadCursor.sound (by simpa [select,lookup,same] using done)⟩
      · simp [select,lookup,same] at done

theorem select_complete (rule : Select s path v) : select s path = some v := by
  obtain ⟨object,lookup,same,projection⟩ := rule
  simp [select,lookup,same,projection_complete projection]

def checkTask (s : State) : Task → List Ty → Option (List Ty)
  | .clone path code,stack => do
      let v ← select s path
      if code.type = typeOf v then some (code.type :: stack) else none
  | .pair,b :: a :: stack => some (.pair a b :: stack)
  | .left other,a :: stack =>
      if wellFormed s.resources.values.schemas other then some (.sum a other :: stack) else none
  | .right other,b :: stack =>
      if wellFormed s.resources.values.schemas other then some (.sum other b :: stack) else none
  | _,_ => none

def checkCode (s : State) : List Task → List Ty → Option (List Ty)
  | [],stack => some stack
  | task :: tasks,stack => do checkCode s tasks (← checkTask s task stack)

theorem checkTask_complete (rule : TaskRule s task input output) :
    checkTask s task input = some output := by
  cases rule with
  | clone selected same => simp [checkTask,select_complete selected,same]
  | pair => rfl
  | left wf | right wf => simp [checkTask,wf]

theorem checkTask_sound (done : checkTask s task input = some output) :
    TaskRule s task input output := by
  cases task with
  | clone path code =>
    cases selected : select s path with
    | none => simp [checkTask,selected] at done
    | some v =>
      by_cases same : code.type = typeOf v
      · simp [checkTask,selected,same] at done
        subst output
        simpa [same] using (TaskRule.clone (stack := input) (select_sound selected) same)
      · simp [checkTask,selected,same] at done
  | pair =>
    cases input with
    | nil => simp [checkTask] at done
    | cons b rest =>
      cases rest with
      | nil => simp [checkTask] at done
      | cons a stack => cases done; exact .pair
  | left other =>
    cases input with
    | nil => simp [checkTask] at done
    | cons a stack =>
      cases wf : wellFormed s.resources.values.schemas other with
      | false => simp [checkTask,wf] at done
      | true => simp [checkTask,wf] at done; subst output; exact .left wf
  | right other =>
    cases input with
    | nil => simp [checkTask] at done
    | cons b stack =>
      cases wf : wellFormed s.resources.values.schemas other with
      | false => simp [checkTask,wf] at done
      | true => simp [checkTask,wf] at done; subst output; exact .right wf

theorem checkCode_sound (done : checkCode s tasks input = some output) :
    CodeRule s tasks input output := by
  induction tasks generalizing input with
  | nil => cases done; exact .nil
  | cons task tasks ih =>
    cases head : checkTask s task input with
    | none => simp [checkCode,head] at done
    | some middle => exact .cons (checkTask_sound head) (ih (by simpa [checkCode,head] using done))

theorem checkCode_complete (rule : CodeRule s tasks input output) :
    checkCode s tasks input = some output := by
  induction rule with
  | nil => rfl
  | cons head _ ih => simp [checkCode,checkTask_complete head,ih]

theorem select_unique (a : Select s p v) (b : Select s p w) : v = w :=
  Option.some.inj ((select_complete a).symm.trans (select_complete b))

theorem select_extend (selected : Select s p v) (child : ReadCursor.Projection q v w) :
    Select s (append p q) w := by
  obtain ⟨object,lookup,same,projection⟩ := selected
  refine ⟨object,lookup,same,ReadCursor.sound ?_⟩
  rw [project_append,projection_complete projection]
  exact projection_complete child

theorem select_typed (safe : Safe s) (selected : Select s p v) :
    Typed s.resources.values.schemas s.resources.values.objects v (typeOf v) := by
  obtain ⟨object,lookup,_,projection⟩ := selected
  exact ReadCursor.typed projection (safe.1.1.2.2.1 _ _ lookup).2.1

theorem select_step (step : Step s t) : Select s p v ↔ Select t p v := by
  cases step <;> rfl

theorem task_transport (step : Step s t) (rule : TaskRule s task input output) :
    TaskRule t task input output := by
  cases rule with
  | clone selected same => exact .clone ((select_step step).mp selected) same
  | pair => exact .pair
  | left wf => exact .left (by simpa [(frozen step).2.2] using wf)
  | right wf => exact .right (by simpa [(frozen step).2.2] using wf)

theorem code_transport (step : Step s t) (rule : CodeRule s tasks input output) :
    CodeRule t tasks input output := by
  induction rule with
  | nil => exact .nil
  | cons head _ ih => exact .cons (task_transport step head) ih

def Ready (s : State) (output : List Ty) : Prop :=
  CodeRule s s.tasks (s.resources.values.temporary.map typeOf) output

/-- The static recipe/continuation typing is maintained at every microstep. -/
theorem ready_preserved (safe : Safe s) (ready : Ready s output) (step : Step s t) : Ready t output := by
  have transport : ∀ {tasks input output}, CodeRule s tasks input output → CodeRule t tasks input output := fun rule => code_transport step rule
  cases step with
  | copy tasks selected =>
    rw [Ready,tasks] at ready
    cases ready with
    | cons head tail =>
      cases head with
      | clone _ _ => exact transport tail
  | retain tasks selected run =>
    rw [Ready,tasks] at ready
    cases ready with
    | cons head tail =>
      cases head with
      | clone _ _ => exact transport tail
  | pair tasks selected =>
    rw [Ready,tasks] at ready
    cases ready with
    | cons head tail =>
      cases head with
      | clone other same =>
        have eq := select_unique other selected
        cases eq
        have parts := Ty.pair.inj same
        exact .cons (.clone ((select_step (Step.pair tasks selected)).mp
          (select_extend selected (.first .root))) parts.1)
          (.cons (.clone ((select_step (Step.pair tasks selected)).mp
            (select_extend selected (.second .root))) parts.2)
            (.cons .pair (transport tail)))
  | left tasks selected =>
    rw [Ready,tasks] at ready
    cases ready with
    | cons head tail =>
      cases head with
      | clone other same =>
        have eq := select_unique other selected
        cases eq
        have parts := Ty.sum.inj same
        have typed := select_typed safe selected
        cases typed with
        | left wf _ =>
          exact .cons (.clone ((select_step (Step.left tasks selected)).mp
            (select_extend selected (.left .root))) parts.1)
            (.cons (.left wf) (transport tail))
  | right tasks selected =>
    rw [Ready,tasks] at ready
    cases ready with
    | cons head tail =>
      cases head with
      | clone other same =>
        have eq := select_unique other selected
        cases eq
        have parts := Ty.sum.inj same
        have typed := select_typed safe selected
        cases typed with
        | right wf _ =>
          exact .cons (.clone ((select_step (Step.right tasks selected)).mp
            (select_extend selected (.right .root))) parts.2)
            (.cons (.right wf) (transport tail))
  | packPair tasks temps =>
    simp only [Ready,tasks,temps,List.map_cons] at ready
    cases ready with
    | cons head tail =>
      cases head
      exact transport tail
  | packLeft tasks temps wf =>
    simp only [Ready,tasks,temps,List.map_cons] at ready
    cases ready with
    | cons head tail =>
      cases head
      exact transport tail
  | packRight tasks temps wf =>
    simp only [Ready,tasks,temps,List.map_cons] at ready
    cases ready with
    | cons head tail =>
      cases head
      exact transport tail

theorem progress (safe : Safe s) (ready : Ready s output) :
    s.tasks = [] ∨ ∃ t, Step s t := by
  unfold Ready at ready
  generalize ctxEq : s.resources.values.temporary.map typeOf = stack at ready
  generalize tasksEq : s.tasks = tasks at ready
  cases tasks with
  | nil => exact .inl rfl
  | cons task tasks =>
    cases ready with
    | cons head tail =>
      cases head with
      | clone selected same =>
        rename_i path v code
        cases code with
        | copy =>
          cases v <;> simp only [CloneCode.type,typeOf] at same <;> try contradiction
          exact .inr ⟨_,.copy tasksEq selected⟩
        | retain schema =>
          cases v <;> simp only [CloneCode.type,typeOf] at same <;> try contradiction
          rename_i actual h
          have eq := Ty.rc.inj same
          subst actual
          obtain ⟨payload,view,projection⟩ := select_view safe selected
          obtain ⟨heap,run,_,_,_⟩ := ReadCursor.clone_cursor
            safe.1.1 safe.1.2.1 safe.1.2.2 view projection
            (CloneRule.rc (n := s.resources.heap.ledger.nextRight))
          exact .inr ⟨_,.retain tasksEq selected run⟩
        | pair a b =>
          cases v <;> simp only [CloneCode.type,typeOf] at same <;> try contradiction
          exact .inr ⟨_,.pair tasksEq selected⟩
        | sum a b =>
          cases v <;> simp only [CloneCode.type,typeOf] at same <;> try contradiction
          · have eq := (Ty.sum.inj same).2
            rw [← eq] at selected
            exact .inr ⟨_,.left tasksEq selected⟩
          · have eq := (Ty.sum.inj same).1
            rw [← eq] at selected
            exact .inr ⟨_,.right tasksEq selected⟩
      | pair =>
        cases temps : s.resources.values.temporary with
        | nil => simp [temps] at ctxEq
        | cons b rest =>
          cases rest with
          | nil => simp [temps] at ctxEq
          | cons a rest => exact .inr ⟨_,.packPair tasksEq temps⟩
      | left wf =>
        cases temps : s.resources.values.temporary with
        | nil => simp [temps] at ctxEq
        | cons a rest => exact .inr ⟨_,.packLeft tasksEq temps wf⟩
      | right wf =>
        cases temps : s.resources.values.temporary with
        | nil => simp [temps] at ctxEq
        | cons b rest => exact .inr ⟨_,.packRight tasksEq temps wf⟩

def cloneWeight : CloneCode → Nat
  | .copy | .retain _ => 1
  | .pair a b | .sum a b => 2 + cloneWeight a + cloneWeight b

def taskWeight : Task → Nat
  | .clone _ code => cloneWeight code
  | .pair | .left _ | .right _ => 1

def measure (s : State) : Nat := (s.tasks.map taskWeight).sum

theorem decreases (step : Step s t) : measure t < measure s := by
  cases step <;> simp_all [measure,taskWeight,cloneWeight] <;> omega

theorem execution_ready (safe : Safe s) (ready : Ready s output) (run : Execution s t) :
    Safe t ∧ Ready t output ∧ (t.tasks = [] ∨ ∃ u, Step t u) := by
  induction run with
  | refl => exact ⟨safe,ready,progress safe ready⟩
  | next step _ ih => exact ih (step_safe safe step) (ready_preserved safe ready step)

theorem terminates (safe : Safe s) (ready : Ready s output) :
    ∃ t, Execution s t ∧ Safe t ∧ Ready t output ∧ t.tasks = [] := by
  have go : ∀ n, ∀ s : State, measure s = n → Safe s → Ready s output →
      ∃ t, Execution s t ∧ Safe t ∧ Ready t output ∧ t.tasks = [] := by
    intro n
    induction n using Nat.strongRecOn with
    | ind n ih =>
      intro s size hs hr
      rcases progress hs hr with done | ⟨next,step⟩
      · exact ⟨s,.refl,hs,hr,done⟩
      · obtain ⟨t,run,safe',ready',done⟩ := ih _
          (by rw [← size]; exact decreases step) next rfl
          (step_safe hs step) (ready_preserved hs hr step)
        exact ⟨t,.next step run,safe',ready',done⟩
  exact go _ s rfl safe ready

/-- A read accepts a whole owner from the active caller and suspends its rest.
Only this entry boundary uses the concrete snapshot checker. -/
def start (source : TypedHeap.State) (ledger : HeapSnapshot.Ledger) (d : Descriptor) : Option State := do
  if !HeapSnapshot.checkAll source ledger || !descriptorCheck source.schemas d then none else do
    let (.rc schema parent :: rest) :: saved := source.frames | none
    if schema != d.schema then none else do
      let state : State := ⟨⟨{source with frames := [.rc schema parent] :: rest :: saved},
        HeapSnapshot.accounting ledger⟩,schema,parent,[.clone .root d.cloneBody]⟩
      if checkCode state state.tasks (source.temporary.map typeOf) =
          some (d.cloneBody.type :: source.temporary.map typeOf) then some state else none

theorem entry_safe (done : start source ledger d = some state) :
    Safe state ∧ Ready state (d.cloneBody.type :: source.temporary.map typeOf) := by
  by_cases checked : HeapSnapshot.checkAll source ledger = true
  · by_cases descriptor : descriptorCheck source.schemas d = true
    · cases frames : source.frames with
      | nil => simp [start,checked,descriptor,frames] at done
      | cons active saved =>
        cases active with
        | nil => simp [start,checked,descriptor,frames] at done
        | cons operand rest =>
          cases operand <;> try simp [start,checked,descriptor,frames] at done
          rename_i schema parent
          by_cases same : schema = d.schema
          · subst schema
            simp only [true_and] at done
            obtain ⟨accept,rfl⟩ := done
            obtain ⟨valid,accounting,corr⟩ := HeapSnapshot.accepted_matches checked
            have moved := HeapRelease.reframe valid accounting corr
              (frames := [.rc d.schema parent] :: rest :: saved) (temporary := source.temporary)
              (by simp [roots,frames,List.append_assoc])
            exact ⟨⟨moved,_,rfl⟩,checkCode_sound accept⟩
          · simp [same] at done
    · have bad : descriptorCheck source.schemas d = false := by simpa using descriptor
      simp [start,checked,bad] at done
  · have bad : HeapSnapshot.checkAll source ledger = false := by simpa using checked
    simp [start,bad] at done

theorem execution_frozen (run : Execution s t) :
    t.resources.values.frames = s.resources.values.frames ∧
    t.resources.values.objects = s.resources.values.objects ∧
    t.resources.values.schemas = s.resources.values.schemas := by
  induction run with
  | refl => exact ⟨rfl,rfl,rfl⟩
  | next step _ ih =>
    have kept := frozen step
    exact ⟨ih.1.trans kept.1,ih.2.1.trans kept.2.1,ih.2.2.trans kept.2.2⟩

theorem completed_type (ready : Ready s output) (done : s.tasks = []) :
    s.resources.values.temporary.map typeOf = output := by
  unfold Ready at ready
  rw [done] at ready
  cases ready
  rfl

/-- Completion transfers the original owner and clone into the caller's pair;
no temporary clone or second parent owner remains in the read frame. -/
def finish (s : State) : Option HeapOperations.State := do
  if !s.tasks.isEmpty then none else do
    let [owner] :: rest :: saved := s.resources.values.frames | none
    let cloned :: temps := s.resources.values.temporary | none
    return ⟨{s.resources.values with frames := (.pair owner cloned :: rest) :: saved,temporary := temps},s.resources.heap⟩

theorem finish_safe (safe : Safe s) (done : finish s = some result) :
    HeapOperations.Safe result := by
  cases tasks : s.tasks with
  | cons task tasks => simp [finish,tasks] at done
  | nil =>
    obtain ⟨hs,saved,frames⟩ := safe
    cases saved with
    | nil => simp [finish,tasks,frames] at done
    | cons rest saved =>
      cases tempsEq : s.resources.values.temporary with
      | nil => simp [finish,tasks,frames,tempsEq] at done
      | cons cloned temps =>
        simp [finish,tasks,frames,tempsEq] at done
        cases done
        have perm : (roots s.resources.values).Perm
            (([.rc s.schema s.parent,cloned] :: rest :: saved).flatten ++ temps) := by
          simpa [roots,frames,List.append_assoc,List.cons_append,tempsEq] using
            (List.Perm.cons (.rc s.schema s.parent)
              (List.perm_middle (l₁ := rest ++ saved.flatten) (l₂ := temps) (a := cloned)))
        have moved := HeapRelease.reframe hs.1 hs.2.1 hs.2.2 perm
        have parentTyped := hs.1.2.1 (.rc s.schema s.parent) (by simp [roots,frames])
        have clonedTyped := hs.1.2.1 cloned (by simp [roots,tempsEq])
        have packed := HeapRelease.replace_active moved.1 moved.2.1 moved.2.2 rfl
          (after := [.pair (.rc s.schema s.parent) cloned]) (by
            intro v member
            simp only [List.mem_singleton] at member
            subst v
            exact .pair parentTyped clonedTyped) (by simp [handles]) (by simp [opaqueRights])
        exact HeapRelease.reframe (s := {s.resources.values with frames := [.pair (.rc s.schema s.parent) cloned] :: rest :: saved, temporary := temps}) packed.1 packed.2.1 packed.2.2
          (by simp [roots,List.append_assoc])

/-- Accepted reads terminate with exactly one additional clone temporary, with
all source frames and live stored payloads frozen throughout execution. -/
theorem checked_terminates (done : start source ledger d = some state) :
    ∃ result, Execution state result ∧ Safe result ∧ result.tasks = [] ∧
      result.resources.values.temporary.map typeOf = d.cloneBody.type :: source.temporary.map typeOf ∧
      result.resources.values.frames = state.resources.values.frames ∧
      result.resources.values.objects = source.objects := by
  obtain ⟨safe,ready⟩ := entry_safe done
  obtain ⟨result,run,safe',ready',empty⟩ := terminates safe ready
  have kept := execution_frozen run
  have objects : state.resources.values.objects = source.objects := by
    unfold start at done
    split at done
    · simp at done
    · split at done <;> try simp_all
      obtain ⟨_,_,rfl⟩ := done
      rfl
  exact ⟨result,run,safe',empty,completed_type ready' empty,kept.1,kept.2.1.trans objects⟩

/-- Existing right locations are unchanged even while fresh retain rights are
created. This statement includes stored children and protected caller rights. -/
theorem old_hosts (step : Step s t) (bound : r < s.resources.heap.ledger.nextRight) :
    t.resources.heap.host r = s.resources.heap.host r := by
  cases step with
  | retain _ _ run => exact RetainBatch.run_old_hosts run bound
  | copy | pair | left | right | packPair | packLeft | packRight => rfl

def nestedDescriptor : Descriptor :=
  ⟨0,0,1,.sum .copy (.retain 0),.sum .copy (.release 0)⟩

def nestedStart : State :=
  ⟨⟨{TypedHeap.nested with frames := [[.rc 0 ⟨1,1⟩],[]]},
    HeapSnapshot.accounting HeapSnapshot.nestedLedger⟩,0,⟨1,1⟩,[.clone .root nestedDescriptor.cloneBody]⟩

def nestedSelected : State :=
  {nestedStart with tasks := [.clone (.right .root) (.retain 0),.right .copy]}

def nestedRetained : State :=
  {nestedSelected with
    resources := ⟨addClone nestedSelected.resources.values (.rc 0 ⟨2,0⟩),
      RetainBatch.retainOne nestedSelected.resources.heap ⟨0,0⟩⟩
    tasks := [.right .copy]}

def nestedDone : State :=
  {nestedRetained with resources := ⟨addClone nestedStart.resources.values (.right .copy (.rc 0 ⟨2,0⟩)),
    nestedRetained.resources.heap⟩,tasks := []}

example : start TypedHeap.nested HeapSnapshot.nestedLedger nestedDescriptor = some nestedStart := by rfl
example : checkTask nestedStart (.clone .root (.sum .copy (.retain 1))) [] = none := by decide
example : checkTask nestedStart (.clone (.left .root) .copy) [] = none := by decide
example : checkTask nestedStart (.clone (.right .root) (.retain 1)) [] = none := by decide
example : checkTask nestedStart .pair [.copy] = none := by decide
example : checkTask nestedStart (.clone .root (.sum (.retain 0) (.retain 0))) [] = none := by decide
example : (start TypedHeap.nested HeapSnapshot.nestedLedger {nestedDescriptor with cloneId := 1}).isSome = false := by decide
example : (start {TypedHeap.nested with frames := [[.rc 0 ⟨0,0⟩]]}
    HeapSnapshot.nestedLedger nestedDescriptor).isSome = false := by decide

/-- The recursive sum example performs one selected-child retain microstep.
The old child right remains in its parent object; only right 2 is a new root. -/
theorem nested_execution : Execution nestedStart nestedDone := by
  apply Execution.next (t := nestedSelected)
  · exact Step.right (a := .copy) (b := .retain 0) (path := .root) (vb := .rc 0 ⟨0,0⟩) rfl ⟨_,rfl,rfl,.root⟩
  apply Execution.next (t := nestedRetained)
  · exact Step.retain rfl ⟨_,rfl,rfl,.right .root⟩ (by rfl)
  apply Execution.next (t := nestedDone)
  · exact Step.packRight rfl rfl rfl
  exact .refl

example : nestedDone.resources.heap.ledger.counts 0 = 2 ∧
    nestedDone.resources.heap.ledger.counts 1 = 1 ∧
    nestedDone.resources.heap.host 0 = some 1 ∧
    nestedDone.resources.heap.host 1 = none ∧
    nestedDone.resources.heap.host 2 = none := by decide

example : (finish nestedDone).map (fun s => s.values.frames) =
    some [[.pair (.rc 0 ⟨1,1⟩) (.right .copy (.rc 0 ⟨2,0⟩))]] := by decide

example : HeapOperations.Safe ((finish nestedDone).getD nestedDone.resources) := by
  have safe := (entry_safe (show start TypedHeap.nested HeapSnapshot.nestedLedger nestedDescriptor =
    some nestedStart from by rfl)).1
  exact finish_safe (execution_safe safe nested_execution) (by rfl)

/-- Independent big-step meaning of a work continuation. It records the exact
selected source value, clone tree, field order and fresh-right counter. -/
inductive Meaning (s : State) : List Task → List Val → Nat → List Val → Nat → Prop where
  | nil : Meaning s [] stack n stack n
  | clone : Select s path v → code.type = typeOf v → CloneRule v n cloned m →
      Meaning s tasks (cloned :: stack) m output k →
      Meaning s (.clone path code :: tasks) stack n output k
  | pair : Meaning s tasks (.pair a b :: stack) n output k →
      Meaning s (.pair :: tasks) (b :: a :: stack) n output k
  | left : Meaning s tasks (.left other a :: stack) n output k →
      Meaning s (.left other :: tasks) (a :: stack) n output k
  | right : Meaning s tasks (.right other b :: stack) n output k →
      Meaning s (.right other :: tasks) (b :: stack) n output k

theorem meaning_transport (step : Step s t) (meaning : Meaning t tasks input n output k) :
    Meaning s tasks input n output k := by
  induction meaning with
  | nil => exact .nil
  | clone selected same cloned _ ih => exact .clone ((select_step step).mpr selected) same cloned ih
  | pair _ ih => exact .pair ih
  | left _ ih => exact .left ih
  | right _ ih => exact .right ih

/-- A singleton retention produces exactly the next right for the same object.
It cannot substitute an existing root or retain a different selected field. -/
theorem singleton_retention (run : RetainBatch.run [h] heap = some (result,[added])) :
    added = ⟨heap.ledger.nextRight,h.object⟩ ∧
    result.ledger.nextRight = heap.ledger.nextRight + 1 := by
  unfold RetainBatch.run at run
  split at run
  next member =>
    simp [RetainBatch.run] at run
    obtain ⟨rfl,rfl⟩ := run
    exact ⟨rfl,rfl⟩
  next => simp at run

theorem meaning_step (step : Step s t)
    (meaning : Meaning t t.tasks t.resources.values.temporary t.resources.heap.ledger.nextRight output k) :
    Meaning s s.tasks s.resources.values.temporary s.resources.heap.ledger.nextRight output k := by
  have back : ∀ {tasks input n}, Meaning t tasks input n output k → Meaning s tasks input n output k :=
    fun rule => meaning_transport step rule
  cases step with
  | copy tasks selected =>
    rw [tasks]
    exact .clone selected rfl .copy (back meaning)
  | retain tasks selected run =>
    obtain ⟨added,next⟩ := singleton_retention run
    rw [tasks]
    apply Meaning.clone selected rfl CloneRule.rc
    simpa [addClone,added,next] using back meaning
  | pair tasks selected =>
    cases meaning with
    | clone first firstType firstClone afterFirst =>
      cases afterFirst with
      | clone second secondType secondClone afterSecond =>
        cases afterSecond with
        | pair afterPair =>
          have eqA := select_unique ((select_step (Step.pair tasks selected)).mpr first)
            (select_extend selected (.first .root))
          have eqB := select_unique ((select_step (Step.pair tasks selected)).mpr second)
            (select_extend selected (.second .root))
          cases eqA; cases eqB
          rw [tasks]
          exact .clone selected (by simp [CloneCode.type,typeOf,firstType,secondType])
            (.pair firstClone secondClone) (back afterPair)
  | left tasks selected =>
    cases meaning with
    | clone child childType childClone afterChild =>
      cases afterChild with
      | left afterLeft =>
        have eq := select_unique ((select_step (Step.left tasks selected)).mpr child)
          (select_extend selected (.left .root))
        cases eq
        rw [tasks]
        exact .clone selected (by simp [CloneCode.type,typeOf,childType])
          (.left (cloneCode_cloneable _) childClone) (back afterLeft)
  | right tasks selected =>
    cases meaning with
    | clone child childType childClone afterChild =>
      cases afterChild with
      | right afterRight =>
        have eq := select_unique ((select_step (Step.right tasks selected)).mpr child)
          (select_extend selected (.right .root))
        cases eq
        rw [tasks]
        exact .clone selected (by simp [CloneCode.type,typeOf,childType])
          (.right (cloneCode_cloneable _) childClone) (back afterRight)
  | packPair tasks temps => rw [tasks,temps]; exact .pair (back meaning)
  | packLeft tasks temps _ => rw [tasks,temps]; exact .left (back meaning)
  | packRight tasks temps _ => rw [tasks,temps]; exact .right (back meaning)

theorem execution_meaning (run : Execution s t)
    (meaning : Meaning t t.tasks t.resources.values.temporary t.resources.heap.ledger.nextRight output k) :
    Meaning s s.tasks s.resources.values.temporary s.resources.heap.ledger.nextRight output k := by
  induction run with
  | refl => exact meaning
  | next step _ ih => exact meaning_step step (ih meaning)

theorem meaning_nil (rule : Meaning s [] input n output k) : input = output ∧ n = k := by
  cases rule
  exact ⟨rfl,rfl⟩

/-- Every normal execution of an initially single read recipe produces the
exact type-directed clone, with original tree order and fresh leaf identities. -/
theorem clone_result (tasks : s.tasks = [.clone path code]) (selected : Select s path payload)
    (run : Execution s t) (done : t.tasks = []) :
    ∃ cloned, t.resources.values.temporary = cloned :: s.resources.values.temporary ∧
      CloneRule payload s.resources.heap.ledger.nextRight cloned t.resources.heap.ledger.nextRight := by
  have final : Meaning t t.tasks t.resources.values.temporary t.resources.heap.ledger.nextRight
      t.resources.values.temporary t.resources.heap.ledger.nextRight := by rw [done]; exact .nil
  have initial := execution_meaning run final
  rw [tasks] at initial
  cases initial with
  | clone actual _ cloned tail =>
    have eq := select_unique actual selected
    cases eq
    have facts := meaning_nil tail
    exact ⟨_,facts.1.symm,facts.2 ▸ cloned⟩

theorem entry_shape (done : start source ledger d = some state) :
    ∃ parent rest saved,
      source.frames = (.rc d.schema parent :: rest) :: saved ∧
      state = ⟨⟨{source with frames := [.rc d.schema parent] :: rest :: saved},
        HeapSnapshot.accounting ledger⟩,d.schema,parent,[.clone .root d.cloneBody]⟩ := by
  unfold start at done
  split at done
  · simp at done
  · split at done <;> try simp_all
    obtain ⟨_,_,rfl⟩ := done
    exact ⟨_,_,_,by simp_all,rfl⟩

theorem ready_single (ready : CodeRule s [.clone path code] input output) :
    ∃ payload, Select s path payload ∧ code.type = typeOf payload := by
  cases ready with
  | cons head tail =>
    cases head with
    | clone selected same => exact ⟨_,selected,same⟩

/-- The complete scoped owner-return read: checked entry, microstep execution,
exact clone tree and a safe caller result, preserving the original owner value.
This theorem has no post-snapshot or per-step safety-checking premise. -/
theorem checked_returns (done : start source ledger d = some state) :
    ∃ terminal result parent rest saved payload cloned,
      Execution state terminal ∧ terminal.tasks = [] ∧ finish terminal = some result ∧
      HeapOperations.Safe result ∧
      source.frames = (.rc d.schema parent :: rest) :: saved ∧
      result.values.frames = (.pair (.rc d.schema parent) cloned :: rest) :: saved ∧
      result.values.temporary = source.temporary ∧ result.values.objects = source.objects ∧
      Select state .root payload ∧
      CloneRule payload (HeapSnapshot.accounting ledger).ledger.nextRight cloned result.heap.ledger.nextRight := by
  obtain ⟨parent,rest,saved,frames,stateEq⟩ := entry_shape done
  subst state
  obtain ⟨safe,ready⟩ := entry_safe done
  obtain ⟨payload,selected,_⟩ := ready_single ready
  obtain ⟨terminal,run,safe',ready',empty⟩ := terminates safe ready
  obtain ⟨cloned,temps,clone⟩ := clone_result rfl selected run empty
  have kept := execution_frozen run
  have finishEq : finish terminal = some
      ⟨{terminal.resources.values with
        frames := (.pair (.rc d.schema parent) cloned :: rest) :: saved,
        temporary := source.temporary},terminal.resources.heap⟩ := by
    simp [finish,empty,kept.1,temps]
  exact ⟨terminal,_,parent,rest,saved,payload,cloned,run,empty,finishEq,
    finish_safe safe' finishEq,frames,rfl,rfl,kept.2.1,selected,clone⟩

theorem count_perm (perm : xs.Perm ys) : count o xs = count o ys := by
  induction perm with
  | nil => rfl
  | cons h _ ih => simp [count,ih]
  | swap => simp [count]; omega
  | trans _ _ a b => exact a.trans b

theorem clone_counts (rule : CloneRule v n w k) : count o (handles w) = count o (handles v) := by
  induction rule <;> simp_all [handles,count,handle_count_append]

/-- Exact counts of all live/stored/saved handles increase by the selected
payload's Rc leaves only. No parent retain is silently inserted. -/
theorem normal_counts (safe : Safe s) (tasks : s.tasks = [.clone path code])
    (selected : Select s path payload) (run : Execution s t) (done : t.tasks = []) :
    ∀ o, t.resources.heap.ledger.counts o =
      s.resources.heap.ledger.counts o + count o (handles payload) := by
  obtain ⟨cloned,temps,clone⟩ := clone_result tasks selected run done
  have final := execution_safe safe run
  have kept := execution_frozen run
  intro o
  have initialCount := (safe.1.2.1.1.2.1 o).trans (count_perm safe.1.2.2.1)
  have finalCount := (final.1.2.1.1.2.1 o).trans (count_perm final.1.2.2.1)
  rw [finalCount,initialCount,← clone_counts clone]
  simp only [allHandles,allValues,roots,payloads,kept.1,kept.2.1,temps,
    List.flatMap_append,List.flatMap_cons,handle_count_append]
  omega

/-- Same-typed fields refer to different objects. The saved caller shares the
first object, and an existing Copy temporary must survive this read. -/
def productSource : TypedHeap.State :=
  ⟨[.copy,.pair (.rc 0) (.rc 0)],
    [some ⟨0,.copy⟩,some ⟨0,.copy⟩,some ⟨1,.pair (.rc 0 ⟨0,0⟩) (.rc 0 ⟨1,1⟩)⟩],
    [[.rc 1 ⟨2,2⟩],[.rc 0 ⟨3,0⟩]],[.copy]⟩
def productLedger : HeapSnapshot.Ledger :=
  ⟨[⟨2,2⟩,⟨3,0⟩,⟨0,0⟩,⟨1,1⟩],[],4,[2,1,1],[],[some 2,some 2,none,none]⟩
def productDescriptor : Descriptor := ⟨1,0,1,.pair (.retain 0) (.retain 0),.pair (.release 0) (.release 0)⟩
def productStart : State :=
  ⟨⟨{productSource with frames := [[.rc 1 ⟨2,2⟩],[],[.rc 0 ⟨3,0⟩]]},
    HeapSnapshot.accounting productLedger⟩,1,⟨2,2⟩,[.clone .root productDescriptor.cloneBody]⟩
def productSelected : State :=
  {productStart with tasks := [.clone (.first .root) (.retain 0),.clone (.second .root) (.retain 0),.pair]}
def productFirst : State :=
  {productSelected with
    resources := ⟨addClone productSelected.resources.values (.rc 0 ⟨4,0⟩),
      RetainBatch.retainOne productSelected.resources.heap ⟨0,0⟩⟩
    tasks := [.clone (.second .root) (.retain 0),.pair]}
def productSecond : State :=
  {productFirst with
    resources := ⟨addClone productFirst.resources.values (.rc 0 ⟨5,1⟩),
      RetainBatch.retainOne productFirst.resources.heap ⟨1,1⟩⟩
    tasks := [.pair]}
def productDone : State :=
  {productSecond with
    resources := ⟨addClone productStart.resources.values (.pair (.rc 0 ⟨4,0⟩) (.rc 0 ⟨5,1⟩)),
      productSecond.resources.heap⟩
    tasks := []}

example : start productSource productLedger productDescriptor = some productStart := by rfl

theorem product_execution : Execution productStart productDone := by
  apply Execution.next (t := productSelected)
  · exact Step.pair (a := .retain 0) (b := .retain 0) (path := .root) (va := .rc 0 ⟨0,0⟩) (vb := .rc 0 ⟨1,1⟩) rfl ⟨_,rfl,rfl,.root⟩
  apply Execution.next (t := productFirst)
  · exact .retain rfl ⟨_,rfl,rfl,.first .root⟩ (by rfl)
  apply Execution.next (t := productSecond)
  · exact .retain rfl ⟨_,rfl,rfl,.second .root⟩ (by rfl)
  apply Execution.next (t := productDone)
  · exact .packPair rfl rfl
  exact .refl

example : productDone.resources.heap.ledger.counts 0 = 3 ∧
    productDone.resources.heap.ledger.counts 1 = 2 ∧
    productDone.resources.heap.ledger.counts 2 = 1 ∧
    productDone.resources.heap.host 0 = some 2 ∧
    productDone.resources.heap.host 1 = some 2 ∧
    productDone.resources.heap.host 3 = none ∧
    productDone.resources.heap.host 4 = none ∧ productDone.resources.heap.host 5 = none := by decide
example : (finish productDone).map (fun s => (s.values.frames,s.values.temporary)) =
    some ([[.pair (.rc 1 ⟨2,2⟩) (.pair (.rc 0 ⟨4,0⟩) (.rc 0 ⟨5,1⟩))], [.rc 0 ⟨3,0⟩]],[.copy]) := by decide
example : HeapOperations.Safe ((finish productDone).getD productDone.resources) :=
  finish_safe (execution_safe (entry_safe (show start productSource productLedger productDescriptor =
    some productStart from rfl)).1 product_execution) rfl

end Ownership.ReadFrame
