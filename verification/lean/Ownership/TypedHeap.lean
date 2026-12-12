/- Finite schema-indexed payloads and explicit operand permissions.
This checks concrete abstract states, not native callbacks or static CFGs. -/
import Ownership.PayloadTree
namespace Ownership.TypedHeap
open Ownership.RcCopy Ownership.PayloadTree

/-- Nominal schema IDs remain distinct even for equal payload layouts. -/
abbrev Schemas := List Ty
structure Object where
  schema : Nat
  payload : Val
  deriving DecidableEq, Repr

/-- Saved frames and callback temporaries are explicit roots. An absent object
slot is retired. Object identities remain stable across retirement. -/
structure State where
  schemas : Schemas
  objects : List (Option Object)
  frames : List (List Val)
  temporary : List Val
  deriving DecidableEq, Repr

def wellFormed (schemas : Schemas) : Ty → Bool
  | .copy | .opaque => true
  | .rc schema => schema < schemas.length
  | .pair a b | .sum a b => wellFormed schemas a && wellFormed schemas b

inductive Typed (schemas : Schemas) (heap : List (Option Object)) : Val → Ty → Prop where
  | copy : Typed schemas heap .copy .copy
  | opaque : Typed schemas heap (.opaque r) .opaque
  | rc : heap[h.object]? = some (some object) → object.schema = schema →
      schemas[schema]?.isSome = true →
      Typed schemas heap (.rc schema h) (.rc schema)
  | pair : Typed schemas heap a ta → Typed schemas heap b tb →
      Typed schemas heap (.pair a b) (.pair ta tb)
  | left : wellFormed schemas other = true → Typed schemas heap a ta →
      Typed schemas heap (.left other a) (.sum ta other)
  | right : wellFormed schemas other = true → Typed schemas heap b tb →
      Typed schemas heap (.right other b) (.sum other tb)

def checkValue (schemas : Schemas) (heap : List (Option Object)) : Val → Bool
  | .copy | .opaque _ => true
  | .rc schema h =>
      match heap[h.object]? with
      | some (some object) => object.schema == schema && (schemas[schema]?).isSome
      | _ => false
  | .pair a b => checkValue schemas heap a && checkValue schemas heap b
  | .left other a | .right other a => wellFormed schemas other && checkValue schemas heap a

theorem value_sound (checked : checkValue schemas heap v = true) :
    Typed schemas heap v (typeOf v) := by
  induction v with
  | copy => exact .copy
  | «opaque» r => exact .opaque
  | rc schema h =>
    cases lookup : heap[h.object]? with
    | none => simp [checkValue,lookup] at checked
    | some obj =>
      cases obj with
      | none => simp [checkValue,lookup] at checked
      | some obj =>
        have facts : obj.schema = schema ∧ (schemas[schema]?).isSome = true := by
          simpa [checkValue,lookup] using checked
        exact .rc lookup facts.1 facts.2
  | pair a b iha ihb =>
    have facts := Bool.and_eq_true_iff.mp checked
    exact .pair (iha facts.1) (ihb facts.2)
  | left other a ih =>
    have facts := Bool.and_eq_true_iff.mp checked
    exact .left facts.1 (ih facts.2)
  | right other b ih =>
    have facts := Bool.and_eq_true_iff.mp checked
    exact .right facts.1 (ih facts.2)

theorem value_type (typed : Typed schemas heap v ty) : typeOf v = ty := by
  induction typed <;> simp_all [typeOf]

theorem value_complete (typed : Typed schemas heap v ty) : checkValue schemas heap v = true := by
  induction typed <;> simp_all [checkValue]

/-- Every saved frame, temporary, and live payload contributes its rights. -/
def roots (s : State) : List Val := s.frames.flatten ++ s.temporary

def payloads (s : State) : List Val := s.objects.filterMap (fun o => o.map Object.payload)

def allValues (s : State) : List Val := roots s ++ payloads s

def allHandles (s : State) : List Handle := (allValues s).flatMap handles

def allOpaque (s : State) : List Nat := (allValues s).flatMap opaqueRights

/-- Independent concrete state validity; no safe-callback hypothesis. Rc and
opaque rights are separate identity spaces. Counts are derived below. -/
def Valid (s : State) : Prop :=
  (∀ ty ∈ s.schemas, wellFormed s.schemas ty = true) ∧
  (∀ v ∈ roots s, Typed s.schemas s.objects v (typeOf v)) ∧
  (∀ i object, s.objects[i]? = some (some object) →
    s.schemas[object.schema]? = some (typeOf object.payload) ∧
    Typed s.schemas s.objects object.payload (typeOf object.payload) ∧
    ∀ h ∈ handles object.payload, h.object < i) ∧
  ((allHandles s).map Handle.right).Nodup ∧ (allOpaque s).Nodup

def check (s : State) : Bool :=
  s.schemas.all (wellFormed s.schemas) &&
  (roots s).all (checkValue s.schemas s.objects) &&
  (s.objects.zipIdx).all (fun (entry,i) => match entry with
    | none => true
    | some object => s.schemas[object.schema]? == some (typeOf object.payload) &&
        checkValue s.schemas s.objects object.payload &&
        (handles object.payload).all (fun h => h.object < i)) &&
  decide (((allHandles s).map Handle.right).Nodup) && decide ((allOpaque s).Nodup)

theorem rc_identity (typed : Typed schemas heap (.rc schema h) ty) :
    ∃ object, heap[h.object]? = some (some object) ∧ object.schema = schema := by
  cases typed with
  | rc lookup same _ => exact ⟨_,lookup,same⟩

theorem reject_schema (lookup : heap[h.object]? = some (some object))
    (different : object.schema ≠ schema) : checkValue schemas heap (.rc schema h) = false := by
  simp [checkValue,lookup,different]

theorem reject_retired (lookup : heap[h.object]? = some none) :
    checkValue schemas heap (.rc schema h) = false := by simp [checkValue,lookup]
theorem checker_sound (checked : check s = true) : Valid s := by
  simp only [check, Bool.and_eq_true, decide_eq_true_eq] at checked
  obtain ⟨⟨⟨⟨schemas,rootCheck⟩,objects⟩,unique⟩,opaqueUnique⟩ := checked
  refine ⟨?_,?_,?_,unique,opaqueUnique⟩
  · simpa only [List.all_eq_true] using schemas
  · intro v member
    exact value_sound ((List.all_eq_true.mp rootCheck) v member)
  · intro i object lookup
    have member : (some object,i) ∈ s.objects.zipIdx := by
      exact List.mk_mem_zipIdx_iff_getElem?.mpr lookup
    have facts := (List.all_eq_true.mp objects) (some object,i) member
    simp only [Bool.and_eq_true, beq_iff_eq, List.all_eq_true,
      decide_eq_true_eq] at facts
    exact ⟨facts.1.1,value_sound facts.1.2,facts.2⟩

theorem checker_complete (valid : Valid s) : check s = true := by
  obtain ⟨schemas,rootCheck,objects,unique,opaqueUnique⟩ := valid
  simp only [check, Bool.and_eq_true, decide_eq_true_eq]
  refine ⟨⟨⟨⟨?_,?_⟩,?_⟩,unique⟩,opaqueUnique⟩
  · exact List.all_eq_true.mpr schemas
  · apply List.all_eq_true.mpr
    intro v member
    exact value_complete (rootCheck v member)
  · apply List.all_eq_true.mpr
    intro entry member
    obtain ⟨entry,i⟩ := entry
    have lookup := List.mk_mem_zipIdx_iff_getElem?.mp member
    cases entry with
    | none => rfl
    | some object =>
      obtain ⟨schema,typed,rank⟩ := objects i object lookup
      simp only [Bool.and_eq_true,beq_iff_eq,List.all_eq_true,decide_eq_true_eq]
      exact ⟨⟨schema,value_complete typed⟩,rank⟩


/-- Cloning changes rights, never the nominal schema or object of an Rc leaf. -/
theorem clone_typed (rule : CloneRule v n w k) (typed : Typed schemas heap v ty) :
    Typed schemas heap w ty := by
  induction rule generalizing ty with
  | copy => cases typed; exact .copy
  | rc => cases typed with
    | rc lookup same present => exact .rc lookup same present
  | pair _ _ iha ihb => cases typed with
    | pair ha hb => exact .pair (iha ha) (ihb hb)
  | left _ _ ih => cases typed with
    | left wf ha => exact .left wf (ih ha)
  | right _ _ ih => cases typed with
    | right wf hb => exact .right wf (ih hb)

/-- Only an exact whole root operand authorizes a read. The payload is obtained
from that operand's object. A child found in the heap is not an operand. -/
def operands (s : State) : List Val := s.frames.headD [] ++ s.temporary

theorem operand_root (member : v ∈ operands s) : v ∈ roots s := by
  simp only [operands,List.mem_append] at member
  rcases member with active | temporary
  · apply List.mem_append_left
    apply List.mem_flatten.mpr
    refine ⟨s.frames.headD [],?_,active⟩
    cases hs : s.frames with
    | nil => simp [hs] at active
    | cons frame rest => simp
  · exact List.mem_append_right _ temporary

def view (s : State) (operand : Val) : Option Val := do
  if !(operands s).contains operand then none else do
    match operand with
    | .rc schema h =>
      let some object ← s.objects[h.object]? | none
      if object.schema != schema then none else some object.payload
    | _ => none

inductive ViewRule (s : State) : Val → Val → Prop where
  | root : (.rc schema h) ∈ operands s →
      s.objects[h.object]? = some (some object) → object.schema = schema →
      ViewRule s (.rc schema h) object.payload

theorem view_sound (done : view s operand = some payload) : ViewRule s operand payload := by
  unfold view at done
  split at done
  · simp at done
  next member =>
    have root : operand ∈ operands s := by simpa using member
    cases operand with
    | copy | «opaque» | pair | left | right => simp at done
    | rc schema h =>
      cases lookup : s.objects[h.object]? with
      | none => simp [lookup] at done
      | some object =>
        cases object with
        | none => simp [lookup] at done
        | some object =>
          by_cases same : object.schema = schema
          · simp [lookup,same] at done
            subst payload
            exact .root root lookup same
          · simp [lookup,same] at done

theorem view_complete (rule : ViewRule s operand payload) : view s operand = some payload := by
  cases rule with
  | root member lookup same => simp [view,member,lookup,same]

/-- A valid checked state gives a typed view, rather than assuming it as a
precondition to a callback-safety theorem. -/
theorem checked_view_typed (checked : check s = true) (done : view s operand = some payload) :
    ∃ schema h object, operand = .rc schema h ∧
      s.objects[h.object]? = some (some object) ∧ object.payload = payload ∧
      s.schemas[schema]? = some (typeOf payload) ∧
      Typed s.schemas s.objects payload (typeOf payload) := by
  have valid := checker_sound checked
  cases view_sound done with
  | root member lookup same =>
    obtain ⟨schema,typed,_⟩ := valid.2.2.1 _ _ lookup
    exact ⟨_,_,_,rfl,lookup,rfl,by simpa [same] using schema,typed⟩

/-- Read's logical result contains the original operand, plus a type-specific
clone. Opaque owners cannot be read as arbitrary cloneable payloads. -/
def read (s : State) (operand : Val) (next : Nat) : Option (Val × Nat) := do
  let payload ← view s operand
  let (cloned,last) ← clone payload next
  return (.pair operand cloned,last)

inductive ReadRule (s : State) : Val → Nat → Val → Nat → Prop where
  | read : ViewRule s operand payload → CloneRule payload n cloned k →
      ReadRule s operand n (.pair operand cloned) k

theorem read_sound (done : read s operand n = some (result,k)) :
    ReadRule s operand n result k := by
  cases hv : view s operand with
  | none => simp [read,hv] at done
  | some payload =>
    cases hc : clone payload n with
    | none => simp [read,hv,hc] at done
    | some result =>
      obtain ⟨cloned,last⟩ := result
      simp [read,hv,hc] at done
      obtain ⟨rfl,rfl⟩ := done
      exact .read (view_sound hv) (clone_sound hc)

theorem read_complete (rule : ReadRule s operand n result k) :
    read s operand n = some (result,k) := by
  cases rule with
  | read hv hc => simp [read,view_complete hv,clone_algorithm hc]

/-- The read result threads the input owner unchanged and types the cloned
payload against the table/object correspondence established by the checker. -/
theorem read_result (checked : check s = true)
    (done : read s operand n = some (result,k)) :
    ∃ payload cloned, result = .pair operand cloned ∧
      ViewRule s operand payload ∧ CloneRule payload n cloned k ∧
      Typed s.schemas s.objects result (.pair (typeOf operand) (typeOf payload)) ∧
      ((handles cloned).map Handle.right).Nodup ∧
      (handles cloned).map Handle.object = (handles payload).map Handle.object := by
  cases read_sound done with
  | read hv hc =>
    have vd := view_complete hv
    obtain ⟨schema,h,object,eq,lookup,payloadEq,_,typed⟩ := checked_view_typed checked vd
    have operandTyped := (checker_sound checked).2.1 operand (by
      cases hv with | root member _ _ => exact operand_root member)
    exact ⟨_,_,rfl,hv,hc,.pair operandTyped (clone_typed hc typed),
      cloned_rights_unique hc,(clone_objects hc).symm⟩


/-- Check the explicit stored count vector against every handle in every root,
payload and temporary. Bounds and retired slots are checked separately; count
zero never reconstructs a lost type or permission. -/
structure Snapshot where
  state : State
  counts : List Nat
  deriving DecidableEq, Repr

def checkCounts (snapshot : Snapshot) : Bool :=
  snapshot.counts.length == snapshot.state.objects.length &&
  (snapshot.state.objects.zipIdx).all (fun (object,i) =>
    let n := snapshot.counts[i]?.getD 0
    n == count i (allHandles snapshot.state) &&
    match object with
    | none => n == 0
    | some _ => 0 < n)

def CountsValid (snapshot : Snapshot) : Prop :=
  snapshot.counts.length = snapshot.state.objects.length ∧
  ∀ i, i < snapshot.state.objects.length →
    snapshot.counts[i]?.getD 0 = count i (allHandles snapshot.state) ∧
    (snapshot.state.objects[i]? = some none → snapshot.counts[i]?.getD 0 = 0) ∧
    (∀ object, snapshot.state.objects[i]? = some (some object) →
      0 < snapshot.counts[i]?.getD 0)

theorem counts_sound (checked : checkCounts snapshot = true) : CountsValid snapshot := by
  simp only [checkCounts,Bool.and_eq_true,beq_iff_eq] at checked
  refine ⟨checked.1,?_⟩
  intro i bound
  let entry := snapshot.state.objects[i]
  have lookup : snapshot.state.objects[i]? = some entry := List.getElem?_eq_getElem bound
  have member : (entry,i) ∈ snapshot.state.objects.zipIdx :=
    List.mk_mem_zipIdx_iff_getElem?.mpr lookup
  have facts := List.all_eq_true.mp checked.2 _ member
  cases he : entry with
  | none =>
    simp only [he,Bool.and_eq_true,beq_iff_eq] at facts
    exact ⟨facts.1,fun _ => facts.2,by
      intro object other
      simp [lookup,he] at other⟩
  | some object =>
    simp only [he,Bool.and_eq_true,beq_iff_eq,decide_eq_true_eq] at facts
    exact ⟨facts.1,by
      intro retired
      simp [lookup,he] at retired,fun _ _ => facts.2⟩

/-- A checked state and a checked stored-count vector jointly give exact counts.
This does not infer counts from an observer that recorded no initializations. -/
theorem checked_count_accounting (stateChecked : check snapshot.state = true)
    (countsChecked : checkCounts snapshot = true) :
    Valid snapshot.state ∧ CountsValid snapshot :=
  ⟨checker_sound stateChecked,counts_sound countsChecked⟩

/-- Slot existence and schema checks cannot be replaced by handle membership. -/
def sameLayoutDifferentSchemas : State :=
  ⟨[.copy,.copy],[some ⟨0,.copy⟩],[[.rc 0 ⟨0,0⟩]],[]⟩

example : check sameLayoutDifferentSchemas = true := by decide
example : checkValue sameLayoutDifferentSchemas.schemas sameLayoutDifferentSchemas.objects
    (.rc 1 ⟨0,0⟩) = false := by decide

/-- Recursive declaration, finite acyclic heap: the outer object stores one
child right and the external frame owns the outer right. -/
def nested : State :=
  ⟨[.sum .copy (.rc 0)],
    [some ⟨0,.left (.rc 0) .copy⟩,
     some ⟨0,.right .copy (.rc 0 ⟨0,0⟩)⟩],
    [[.rc 0 ⟨1,1⟩]],[]⟩

example : check nested = true := by decide
example : checkCounts ⟨nested,[1,1]⟩ = true := by decide
example : checkCounts ⟨nested,[0,1]⟩ = false := by decide
example : view nested (.rc 0 ⟨0,0⟩) = none := by decide
example : read nested (.rc 0 ⟨1,1⟩) 2 =
    some (.pair (.rc 0 ⟨1,1⟩) (.right .copy (.rc 0 ⟨2,0⟩)),3) := by decide

/-- Duplicate rights across saved callers, payloads or callback temporaries
are rejected. Two distinct rights may legitimately share the same object. -/
example : check {nested with temporary := [.rc 0 ⟨0,0⟩]} = false := by decide
example : check {nested with frames := [[.rc 0 ⟨1,1⟩],[.rc 0 ⟨1,1⟩]]} = false := by decide
example : check {sameLayoutDifferentSchemas with frames := [[.rc 0 ⟨0,0⟩,.rc 0 ⟨1,0⟩]]} = true := by decide
example : check {nested with objects := [none,nested.objects[1]!]} = false := by decide


/-- Installing a cloned result as a callback temporary retains the original
operand in its frame. A later complete pair decomposition may transfer these
same two values; neither value is silently dropped. -/
def addClone (s : State) (cloned : Val) : State :=
  {s with temporary := cloned :: s.temporary}

theorem addClone_values : (allValues (addClone s cloned)).Perm (cloned :: allValues s) := by
  simpa only [allValues,addClone,roots,List.append_assoc,List.cons_append] using
    (List.perm_middle (l₁ := s.frames.flatten) (l₂ := s.temporary ++ payloads s) (a := cloned))

theorem addClone_handles : (allHandles (addClone s cloned)).Perm (handles cloned ++ allHandles s) := by
  exact List.Perm.flatMap_right handles addClone_values

theorem addClone_opaque : (allOpaque (addClone s cloned)).Perm (opaqueRights cloned ++ allOpaque s) := by
  exact List.Perm.flatMap_right opaqueRights addClone_values

/-- Typed read-result installation preserves the complete nominal/heap/right
state invariant. The fresh bound comes from accepted all-heap accounting, not
just the visible frame; stored and saved-frame rights are included. -/
theorem addClone_valid (valid : Valid s)
    (rule : CloneRule payload n cloned k)
    (typed : Typed s.schemas s.objects payload (typeOf payload))
    (oldBound : ∀ r ∈ (allHandles s).map Handle.right, r < n) :
    Valid (addClone s cloned) := by
  obtain ⟨schemas,rootsTyped,objects,unique,opaqueUnique⟩ := valid
  have clonedTyped := clone_typed rule typed
  have typedResult : Typed s.schemas s.objects cloned (typeOf cloned) := by
    rw [← clone_type rule]
    exact clonedTyped
  refine ⟨schemas,?_,objects,?_,?_⟩
  · intro v member
    have origin : v = cloned ∨ v ∈ roots s := by
      simpa [roots,addClone,List.mem_append,List.mem_cons,or_left_comm,or_assoc] using member
    rcases origin with rfl | old
    · exact typedResult
    · exact rootsTyped v old
  · apply (addClone_handles.map Handle.right).nodup_iff.mpr
    simp only [List.map_append]
    apply List.nodup_append.mpr
    refine ⟨cloned_rights_unique rule,unique,?_⟩
    intro fresh hf old ho same
    have lower := ((clone_fresh rule).2 fresh hf).1
    have upper := oldBound old ho
    omega
  · have noOpaque := (clone_no_opaque rule).2
    have perm := addClone_opaque (s := s) (cloned := cloned)
    rw [noOpaque,List.nil_append] at perm
    exact perm.nodup_iff.mpr opaqueUnique


theorem handle_count_append : count o (hs ++ ks) = count o hs + count o ks := by
  induction hs with
  | nil => simp [count]
  | cons h hs ih => simp [count,ih,Nat.add_assoc]

/-- A typed payload cannot contain a handle to a retired slot. -/
theorem typed_no_retired (typed : Typed schemas heap v ty)
    (retired : heap[i]? = some none) : count i (handles v) = 0 := by
  induction typed with
  | copy | «opaque» => rfl
  | rc lookup sameSchema existsSchema =>
    rename_i object schema h
    have different : h.object ≠ i := by
      intro same
      subst i
      simp [lookup] at retired
    simp [handles,count,different]
  | pair _ _ iha ihb =>
    simp only [handles]
    rw [handle_count_append,iha,ihb]
  | left _ _ ih | right _ _ ih => exact ih

end Ownership.TypedHeap
