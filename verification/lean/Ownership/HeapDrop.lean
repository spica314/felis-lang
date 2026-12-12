/- Typed drop callback work frames. These operational steps run the closed
recipe language and transfer a final payload out of its object slot exactly once.
No arbitrary native callback is accepted by this model. -/
import Ownership.HeapRelease
import Ownership.HeapOperations
import Ownership.PayloadCallbacks
namespace Ownership.HeapDrop
open Ownership.PayloadTree Ownership.TypedHeap Ownership.RcCopy Ownership.PayloadCallbacks

inductive Aligned : List DropCode → List Val → Prop where
  | nil : Aligned [] []
  | cons : code.type = typeOf v → Aligned codes values → Aligned (code :: codes) (v :: values)

structure State where
  resources : HeapOperations.State
  codes : List DropCode

def Safe (s : State) : Prop :=
  HeapOperations.Safe s.resources ∧
    ∃ active saved, s.resources.values.frames = active :: saved ∧ Aligned s.codes active

/-- Only the pending work frame changes. All other caller frames and callback
roots remain protected. No opaque destructor is implicitly declared safe. -/
inductive Step (registry : List Descriptor) : State → State → Prop where
  | copy : s.resources.values.frames = (.copy :: rest) :: saved → s.codes = .copy :: codes →
      Step registry s ⟨⟨{s.resources.values with frames := rest :: saved},s.resources.heap⟩,codes⟩
  | pair : s.resources.values.frames = (.pair a b :: rest) :: saved →
      s.codes = .pair ca cb :: codes →
      Step registry s ⟨⟨{s.resources.values with frames := (a :: b :: rest) :: saved},s.resources.heap⟩,
        ca :: cb :: codes⟩
  | left : s.resources.values.frames = (.left other a :: rest) :: saved →
      s.codes = .sum ca cb :: codes →
      Step registry s ⟨⟨{s.resources.values with frames := (a :: rest) :: saved},s.resources.heap⟩,ca :: codes⟩
  | right : s.resources.values.frames = (.right other b :: rest) :: saved →
      s.codes = .sum ca cb :: codes →
      Step registry s ⟨⟨{s.resources.values with frames := (b :: rest) :: saved},s.resources.heap⟩,cb :: codes⟩
  | shared : s.resources.values.frames = (.rc schema h :: rest) :: saved →
      s.codes = .release schema :: codes → s.resources.heap.ledger.counts h.object ≠ 1 →
      Step registry s
        ⟨⟨HeapRelease.pop s.resources.values rest saved,
          RcHeapAccounting.release
            (RcHeapAccounting.reorder s.resources.heap
              (h :: allHandles (HeapRelease.pop s.resources.values rest saved))) h
            (allHandles (HeapRelease.pop s.resources.values rest saved))⟩,codes⟩
  | final : s.resources.values.frames = (.rc schema h :: rest) :: saved →
      s.codes = .release schema :: codes → s.resources.heap.ledger.counts h.object = 1 →
      s.resources.values.objects[h.object]? = some (some object) →
      descriptor ∈ registry → descriptor.schema = schema →
      Step registry s
        ⟨⟨{s.resources.values with
            objects := s.resources.values.objects.set h.object none
            frames := (object.payload :: rest) :: saved},
          RcHeapAccounting.release
            (RcHeapAccounting.reorder s.resources.heap
              (h :: allHandles (HeapRelease.retire s.resources.values h.object object.payload rest saved))) h
            (allHandles (HeapRelease.retire s.resources.values h.object object.payload rest saved))⟩,
          descriptor.dropBody :: codes⟩

/-- The caller/saved frame stack and pre-existing temporary roots never become
callback operands. Only the top work frame and a final object's payload move. -/
theorem protected_frames (step : Step registry s t) :
    t.resources.values.frames.tail = s.resources.values.frames.tail ∧
      t.resources.values.temporary = s.resources.values.temporary := by
  cases step <;> simp_all [HeapRelease.pop]

private theorem active_typed (safe : HeapOperations.Safe s)
    (frames : s.values.frames = active :: saved) :
    ∀ v ∈ active, Typed s.values.schemas s.values.objects v (typeOf v) := by
  intro v member
  apply safe.1.2.1 v
  simp [roots,frames,member]

/-- Every structural recipe microstep preserves types and all locations/counts.
Final release uses the derived zero count to exclude all dangling references. -/
theorem step_safe (registrySafe : RegistryValid s.resources.values.schemas registry)
    (safe : Safe s) (step : Step registry s t) : Safe t := by
  obtain ⟨sourceSafe,active,saved,frames,aligned⟩ := safe
  cases step with
  | copy source code =>
    rename_i rest saved codes
    rw [source] at frames
    obtain ⟨rfl,rfl⟩ := List.cons.inj frames
    rw [code] at aligned
    cases aligned with
    | cons _ tail =>
      have oldTyped := active_typed sourceSafe source
      have result := HeapRelease.replace_active sourceSafe.1 sourceSafe.2.1 sourceSafe.2.2 source
        (after := rest) (by intro v hv; exact oldTyped v (by simp [hv])) rfl rfl
      exact ⟨result,_,_,rfl,tail⟩
  | pair source code =>
    rename_i rest saved codes a b ca cb
    rw [source] at frames
    obtain ⟨rfl,rfl⟩ := List.cons.inj frames
    rw [code] at aligned
    cases aligned with
    | cons same tail =>
      have oldTyped := active_typed sourceSafe source
      have parent := oldTyped (.pair a b) (by simp)
      cases parent with
      | pair aTyped bTyped =>
        have newTyped : ∀ v ∈ a :: b :: rest, Typed s.resources.values.schemas s.resources.values.objects v (typeOf v) := by
          intro v member
          simp only [List.mem_cons] at member
          rcases member with rfl | rfl | rest
          · exact aTyped
          · exact bTyped
          · exact oldTyped v (by simp [rest])
        have result := HeapRelease.replace_active sourceSafe.1 sourceSafe.2.1 sourceSafe.2.2 source
          newTyped (by simp [handles]) (by simp [opaqueRights])
        have both := Ty.pair.inj same
        exact ⟨result,_,_,rfl,.cons both.1 (.cons both.2 tail)⟩
  | left source code =>
    rename_i rest saved codes a ca other cb
    rw [source] at frames
    obtain ⟨rfl,rfl⟩ := List.cons.inj frames
    rw [code] at aligned
    cases aligned with
    | cons same tail =>
      have oldTyped := active_typed sourceSafe source
      have parent := oldTyped (.left other a) (by simp)
      cases parent with
      | left _ childTyped =>
        have result := HeapRelease.replace_active sourceSafe.1 sourceSafe.2.1 sourceSafe.2.2 source
          (after := a :: rest) (by
            intro v member
            simp only [List.mem_cons] at member
            rcases member with rfl | member
            · exact childTyped
            · exact oldTyped v (by simp [member])) rfl rfl
        exact ⟨result,_,_,rfl,.cons (Ty.sum.inj same).1 tail⟩
  | right source code =>
    rename_i rest saved codes b cb other ca
    rw [source] at frames
    obtain ⟨rfl,rfl⟩ := List.cons.inj frames
    rw [code] at aligned
    cases aligned with
    | cons same tail =>
      have oldTyped := active_typed sourceSafe source
      have parent := oldTyped (.right other b) (by simp)
      cases parent with
      | right _ childTyped =>
        have result := HeapRelease.replace_active sourceSafe.1 sourceSafe.2.1 sourceSafe.2.2 source
          (after := b :: rest) (by
            intro v member
            simp only [List.mem_cons] at member
            rcases member with rfl | member
            · exact childTyped
            · exact oldTyped v (by simp [member])) rfl rfl
        exact ⟨result,_,_,rfl,.cons (Ty.sum.inj same).2 tail⟩
  | shared source code nonfinal =>
    rw [source] at frames
    obtain ⟨rfl,rfl⟩ := List.cons.inj frames
    rw [code] at aligned
    cases aligned with
    | cons _ tail =>
      exact ⟨HeapRelease.release_nonfinal sourceSafe.1 sourceSafe.2.1 sourceSafe.2.2 source nonfinal,
        _,_,rfl,tail⟩
  | final source code last lookup member schemaEq =>
    rename_i rest saved codes object descriptor schema h
    rw [source] at frames
    obtain ⟨rfl,rfl⟩ := List.cons.inj frames
    rw [code] at aligned
    cases aligned with
    | cons _ tail =>
      have released := HeapRelease.release_final sourceSafe.1 sourceSafe.2.1 sourceSafe.2.2 source lookup last
      have moved := HeapRelease.reframe released.1 released.2.1 released.2.2
        (frames := (object.payload :: rest) :: saved) (temporary := s.resources.values.temporary)
        (by simpa [roots,HeapRelease.retire,List.append_assoc] using
          (List.perm_middle (l₁ := rest ++ saved.flatten)
            (l₂ := s.resources.values.temporary) (a := object.payload)))
      have payloadType := (sourceSafe.1.2.2.1 _ _ lookup).1
      have descriptorType := (registrySafe.1 _ member).2.1
      obtain ⟨actual,actualLookup,actualSchema⟩ :=
        rc_identity (active_typed sourceSafe source (.rc schema h) (by simp))
      rw [lookup] at actualLookup
      cases actualLookup
      rw [actualSchema] at payloadType
      have same : descriptor.dropBody.type = typeOf object.payload := by
        rw [schemaEq] at descriptorType
        exact Option.some.inj (descriptorType.symm.trans payloadType)
      exact ⟨moved,_,_,rfl,.cons same tail⟩

/-- Opaque owning leaves require a separately mapped primitive destructor.
The closed machine below therefore requires their absence, including in stored
payloads, rather than treating an arbitrary native destructor as safe. -/
def NoOpaque (s : State) : Prop := allOpaque s.resources.values = []

theorem progress (registrySafe : RegistryValid s.resources.values.schemas registry)
    (safe : Safe s) (noOpaque : NoOpaque s) :
    s.codes = [] ∨ ∃ t, Step registry s t := by
  obtain ⟨sourceSafe,active,saved,frames,aligned⟩ := safe
  generalize codesEq : s.codes = codes at aligned
  cases aligned with
  | nil => exact .inl rfl
  | @cons v codes values code same tail =>
    cases code with
    | copy =>
      cases v <;> simp only [DropCode.type,typeOf] at same <;> try contradiction
      exact .inr ⟨_,.copy frames codesEq⟩
    | «opaque» =>
      cases v <;> simp only [DropCode.type,typeOf] at same <;> try contradiction
      simp [NoOpaque,allOpaque,allValues,roots,frames,opaqueRights,List.flatMap_append] at noOpaque
    | pair ca cb =>
      cases v <;> simp only [DropCode.type,typeOf] at same <;> try contradiction
      exact .inr ⟨_,.pair frames codesEq⟩
    | sum ca cb =>
      cases v <;> simp only [DropCode.type,typeOf] at same <;> try contradiction
      · exact .inr ⟨_,.left frames codesEq⟩
      · exact .inr ⟨_,.right frames codesEq⟩
    | release schema =>
      cases v <;> simp only [DropCode.type,typeOf] at same <;> try contradiction
      rename_i actual h
      have schemaEq := Ty.rc.inj same
      subst actual
      by_cases last : s.resources.heap.ledger.counts h.object = 1
      · have typed := active_typed sourceSafe frames (.rc schema h) (by simp)
        obtain ⟨object,lookup,objectSchema⟩ := rc_identity typed
        have schemaLookup := (sourceSafe.1.2.2.1 _ _ lookup).1
        rw [objectSchema] at schemaLookup
        have schemaBound := (List.getElem?_eq_some_iff.mp schemaLookup).1
        obtain ⟨descriptor,member,sameSchema⟩ := registrySafe.2.2.2 schema schemaBound
        exact .inr ⟨_,.final frames codesEq last lookup member sameSchema⟩
      · exact .inr ⟨_,.shared frames codesEq last⟩

def weight : Val → Nat
  | .copy | .opaque _ | .rc _ _ => 1
  | .pair a b => 1 + weight a + weight b
  | .left _ a | .right _ a => 1 + weight a

def weights : List Val → Nat
  | [] => 0
  | v :: vs => weight v + weights vs

theorem weights_append : weights (xs ++ ys) = weights xs + weights ys := by
  induction xs with
  | nil => simp [weights]
  | cons x xs ih => simp [weights,ih,Nat.add_assoc]

theorem weights_perm (perm : xs.Perm ys) : weights xs = weights ys := by
  induction perm with
  | nil => rfl
  | cons _ _ ih => simp [weights,ih]
  | swap => simp [weights]; omega
  | trans _ _ iha ihb => exact iha.trans ihb

/-- All finite payload-tree nodes, including live stored payloads, form a
strictly decreasing measure. Recursive schema declarations need no depth cap. -/
def measure (s : State) : Nat := weights (allValues s.resources.values)

theorem step_decreases (step : Step registry s t) : measure t < measure s := by
  cases step with
  | copy frames _ | pair frames _ | left frames _ | right frames _ | shared frames _ _ =>
    simp only [measure,allValues,roots,payloads,frames,HeapRelease.pop,List.flatten_cons,
      List.cons_append,weights_append,weights,weight]
    omega
  | final frames _ _ lookup _ _ =>
    have moved := weights_perm (HeapRelease.retire_values frames lookup)
    simp only [weights,weight] at moved
    simp only [measure,allValues,roots,payloads,frames,HeapRelease.retire,List.flatten_cons,
      List.cons_append,weights_append,weights,weight] at moved ⊢
    omega

theorem no_opaque_preserved (noOpaque : NoOpaque s) (step : Step registry s t) : NoOpaque t := by
  cases step with
  | copy frames _ | pair frames _ | left frames _ | right frames _ | shared frames _ _ =>
    simpa only [NoOpaque,allOpaque,allValues,roots,payloads,frames,HeapRelease.pop,
      List.flatten_cons,List.cons_append,List.flatMap_append,List.flatMap_cons,
      opaqueRights,List.nil_append,List.append_assoc] using noOpaque
  | final frames _ _ lookup _ _ =>
    have perm := List.Perm.flatMap_right opaqueRights (HeapRelease.retire_values frames lookup)
    simp only [List.flatMap_cons,opaqueRights,List.nil_append] at perm
    have emptyBefore : allOpaque s.resources.values = [] := noOpaque
    change (allOpaque s.resources.values).Perm _ at perm
    rw [emptyBefore] at perm
    have emptyAfter := (List.Perm.nil_eq perm).symm
    simpa only [NoOpaque,allOpaque,allValues,roots,payloads,HeapRelease.retire,List.flatten_cons,
      List.cons_append,List.flatMap_append,List.flatMap_cons,opaqueRights,
      List.append_eq_nil_iff,and_assoc,and_left_comm,and_comm] using emptyAfter

inductive Execution (registry : List Descriptor) : State → State → Prop where
  | refl : Execution registry s s
  | next : Step registry s t → Execution registry t u → Execution registry s u

theorem schemas_preserved (step : Step registry s t) :
    t.resources.values.schemas = s.resources.values.schemas := by
  cases step <;> rfl

theorem execution_safe (registrySafe : RegistryValid s.resources.values.schemas registry)
    (safe : Safe s) (noOpaque : NoOpaque s) (run : Execution registry s t) :
    Safe t ∧ NoOpaque t ∧ (t.codes = [] ∨ ∃ u, Step registry t u) := by
  induction run with
  | refl => exact ⟨safe,noOpaque,progress registrySafe safe noOpaque⟩
  | next step _ ih =>
    have registrySafe' := registrySafe
    rw [← schemas_preserved step] at registrySafe'
    exact ih registrySafe' (step_safe registrySafe safe step) (no_opaque_preserved noOpaque step)

theorem terminates (registrySafe : RegistryValid s.resources.values.schemas registry)
    (safe : Safe s) (noOpaque : NoOpaque s) :
    ∃ t, Execution registry s t ∧ Safe t ∧ NoOpaque t ∧ t.codes = [] := by
  have go : ∀ n, ∀ s : State, measure s = n →
      RegistryValid s.resources.values.schemas registry → Safe s → NoOpaque s →
      ∃ t, Execution registry s t ∧ Safe t ∧ NoOpaque t ∧ t.codes = [] := by
    intro n
    induction n using Nat.strongRecOn with
    | ind n ih =>
      intro s size reg hs ho
      rcases progress reg hs ho with done | ⟨next,step⟩
      · exact ⟨s,.refl,hs,ho,done⟩
      · have smaller : measure next < n := by rw [← size]; exact step_decreases step
        have reg' : RegistryValid next.resources.values.schemas registry := by
          rw [schemas_preserved step]
          exact reg
        obtain ⟨t,run,safe,noOpaque,done⟩ := ih _ smaller next rfl reg'
          (step_safe reg hs step) (no_opaque_preserved ho step)
        exact ⟨t,.next step run,safe,noOpaque,done⟩
  exact go _ s rfl registrySafe safe noOpaque

theorem execution_protects (run : Execution registry s t) :
    t.resources.values.frames.tail = s.resources.values.frames.tail ∧
      t.resources.values.temporary = s.resources.values.temporary := by
  induction run with
  | refl => exact ⟨rfl,rfl⟩
  | next step _ ih =>
    have kept := protected_frames step
    exact ⟨ih.1.trans kept.1,ih.2.trans kept.2⟩

theorem completed_frame (safe : Safe s) (done : s.codes = []) :
    s.resources.values.frames.headD [] = [] := by
  obtain ⟨_,active,saved,frames,aligned⟩ := safe
  rw [done] at aligned
  cases aligned
  simp [frames]

/-- Entry suspends the caller's remaining stack, leaving the selected whole
operand alone in the active drop work frame. Source/saved/temp rights are moved,
not duplicated. Opaque ownership is rejected until a primitive is mapped. -/
def start (source : TypedHeap.State) (ledger : HeapSnapshot.Ledger)
    (registry : List Descriptor) (code : DropCode) : Option State := do
  if !HeapSnapshot.checkAll source ledger then none else do
    if !registryCheck source.schemas registry then none else do
      let (operand :: rest) :: saved := source.frames | none
      if code.type != typeOf operand || !(allOpaque source).isEmpty then none else
        some ⟨⟨{source with frames := [operand] :: rest :: saved},HeapSnapshot.accounting ledger⟩,[code]⟩

theorem entry_safe (done : start source ledger registry code = some state) :
    Safe state ∧ NoOpaque state ∧ RegistryValid state.resources.values.schemas registry := by
  by_cases checked : HeapSnapshot.checkAll source ledger = true
  · by_cases reg : registryCheck source.schemas registry = true
    · cases frames : source.frames with
      | nil => simp [start,checked,reg,frames] at done
      | cons active saved =>
        cases active with
        | nil => simp [start,checked,reg,frames] at done
        | cons operand rest =>
          by_cases codeEq : code.type = typeOf operand
          · by_cases empty : allOpaque source = []
            · simp [start,checked,reg,frames,codeEq,empty] at done
              subst state
              obtain ⟨valid,accounting,corr⟩ := HeapSnapshot.accepted_matches checked
              have moved := HeapRelease.reframe valid accounting corr
                (frames := [operand] :: rest :: saved) (temporary := source.temporary)
                (by simp [roots,frames,List.append_assoc])
              refine ⟨⟨moved,_,_,rfl,.cons codeEq .nil⟩,?_,registry_sound reg⟩
              simpa only [NoOpaque,allOpaque,allValues,roots,frames,List.flatten_cons,
                List.cons_append,List.flatMap_append,List.flatMap_cons,List.flatMap_nil,
                List.nil_append,List.append_assoc] using empty
            · simp [start,checked,reg,frames,codeEq,empty] at done
          · simp [start,checked,reg,frames,codeEq] at done
    · have bad : registryCheck source.schemas registry = false := by simpa using reg
      simp [start,checked,bad] at done
  · have bad : HeapSnapshot.checkAll source ledger = false := by simpa using checked
    simp [start,bad] at done

/-- Executable entry checks derive all typed-machine/registry premises. The
result protects the actual caller roots and has an empty callback work frame. -/
theorem checked_terminates (done : start source ledger registry code = some state) :
    ∃ result, Execution registry state result ∧ Safe result ∧ NoOpaque result ∧
      result.codes = [] ∧ result.resources.values.frames.headD [] = [] ∧
      result.resources.values.frames.tail = state.resources.values.frames.tail ∧
      result.resources.values.temporary = state.resources.values.temporary := by
  obtain ⟨safe,noOpaque,reg⟩ := entry_safe done
  obtain ⟨result,run,safe',noOpaque',empty⟩ := terminates reg safe noOpaque
  have kept := execution_protects run
  exact ⟨result,run,safe',noOpaque',empty,completed_frame safe' empty,kept⟩

/-- A finite recursive payload, including its stored child, is accepted by the
entry checker. Saved roots remain separately owned and cannot be drop operands. -/
def nestedRegistry : List Descriptor :=
  [⟨0,0,1,.sum .copy (.retain 0),.sum .copy (.release 0)⟩]

example : (start TypedHeap.nested HeapSnapshot.nestedLedger nestedRegistry (.release 0)).isSome = true := by decide
example : (start TypedHeap.nested HeapSnapshot.nestedLedger nestedRegistry (.release 1)).isSome = false := by decide
example : (start TypedHeap.nested HeapSnapshot.nestedLedger
    [⟨0,0,0,.sum .copy (.retain 0),.sum .copy (.release 0)⟩] (.release 0)).isSome = false := by decide

end Ownership.HeapDrop
