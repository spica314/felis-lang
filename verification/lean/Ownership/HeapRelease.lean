/- Typed Rc leaf release. The final-release branch must move the stored typed
payload into a callback frame; this file develops its object-retirement lemmas. -/
import Ownership.HeapAllocation
namespace Ownership.HeapRelease
open Ownership.PayloadTree Ownership.TypedHeap Ownership.RcCopy

/-- Removing a slot preserves every type derivation whose value has no handle
to that slot. Nominal schemas and all other object identities are unchanged. -/
theorem typed_retire (typed : Typed schemas objects v ty)
    (absent : ∀ h ∈ handles v, h.object ≠ i) :
    Typed schemas (objects.set i none) v ty := by
  induction typed with
  | copy => exact .copy
  | «opaque» => exact .opaque
  | rc lookup same existsSchema =>
    rename_i object schema h
    have ne := absent h (by simp [handles])
    exact .rc (by simpa [List.getElem?_set,Ne.symm ne] using lookup) same existsSchema
  | pair _ _ iha ihb =>
    exact .pair (iha (by intro h hh; exact absent h (by simp [handles,hh])))
      (ihb (by intro h hh; exact absent h (by simp [handles,hh])))
  | left wf _ ih => exact .left wf (ih absent)
  | right wf _ ih => exact .right wf (ih absent)

/-- A zero exact count excludes every handle to the retired object, even when
the handle is nested in a value rather than itself a whole root. -/
theorem zero_excludes (safe : RcHeapAccounting.Invariant heap)
    (zero : heap.ledger.counts i = 0) (member : h ∈ heap.ledger.handles) : h.object ≠ i := by
  intro same
  have positive := RcCopy.count_positive member
  rw [← safe.1.2.1 h.object,same,zero] at positive
  omega

/-- A nonfinal release consumes the active handle but leaves every object
payload in storage, including its child rights. -/
def pop (s : TypedHeap.State) (rest : List Val) (saved : List (List Val)) : TypedHeap.State :=
  {s with frames := rest :: saved}

theorem pop_handles (frames : s.frames = (.rc schema h :: rest) :: saved) :
    allHandles s = h :: allHandles (pop s rest saved) := by
  simp [allHandles,allValues,roots,payloads,pop,frames,handles,List.flatMap_append,List.append_assoc]

theorem pop_valid (valid : Valid s) (frames : s.frames = (.rc schema h :: rest) :: saved) :
    Valid (pop s rest saved) := by
  obtain ⟨schemas,rootTyped,objects,unique,opaqueUnique⟩ := valid
  refine ⟨schemas,?_,objects,?_,?_⟩
  · intro v member
    apply rootTyped v
    simp only [roots,pop,frames,List.flatten_cons,List.cons_append,List.mem_append,List.mem_cons] at member ⊢
    exact .inr member
  · rw [pop_handles frames,List.map_cons] at unique
    exact (List.nodup_cons.mp unique).2
  · simpa [allOpaque,allValues,roots,pop,frames,opaqueRights,List.flatMap_append,List.append_assoc] using opaqueUnique

theorem pop_claims (frames : s.frames = (.rc schema h :: rest) :: saved) :
    HeapSnapshot.claims s = (h,none) :: HeapSnapshot.claims (pop s rest saved) := by
  simp [HeapSnapshot.claims,roots,pop,frames,handles,List.flatMap_append,List.map_append,List.append_assoc]

theorem release_nonfinal (valid : Valid s) (safe : RcHeapAccounting.Invariant a)
    (corr : HeapSnapshot.Matches s a)
    (frames : s.frames = (.rc schema h :: rest) :: saved)
    (nonfinal : a.ledger.counts h.object ≠ 1) :
    let remaining := allHandles (pop s rest saved)
    let target := RcHeapAccounting.release (RcHeapAccounting.reorder a (h :: remaining)) h remaining
    Valid (pop s rest saved) ∧ RcHeapAccounting.Invariant target ∧
      HeapSnapshot.Matches (pop s rest saved) target := by
  dsimp only
  have handles := pop_handles frames
  have perm : a.ledger.handles.Perm (h :: allHandles (pop s rest saved)) := by
    rw [← handles]
    exact corr.1
  have root : a.host h.right = none := corr.2.2.1 (h,none) (by simp [pop_claims frames])
  have safe' := RcHeapAccounting.release_preserves (RcHeapAccounting.reorder_preserves safe perm) rfl root
  refine ⟨pop_valid valid frames,safe',List.Perm.refl _,corr.2.1,?_,?_⟩
  · intro claim member
    have old := corr.2.2.1 claim (by rw [pop_claims frames]; exact .tail _ member)
    simpa [RcHeapAccounting.release,RcHeapAccounting.reorder,nonfinal] using old
  · intro i below
    have original := corr.2.2.2 i below
    constructor
    · intro object lookup
      have positive := original.1 object lookup
      by_cases same : i = h.object
      · subst i
        have after : 0 < a.ledger.counts h.object - 1 := by omega
        simpa [RcHeapAccounting.release,RcHeapAccounting.reorder,RcCopy.release] using after
      · simpa [RcHeapAccounting.release,RcHeapAccounting.reorder,RcCopy.release,same] using positive
    · intro retired
      have zero := original.2 retired
      simp [RcHeapAccounting.release,RcHeapAccounting.reorder,RcCopy.release,zero]

/-- Retiring one slot moves its payload to a callback temporary exactly once.
The retired slot remains at the same object index; other identities do not shift. -/
def retire (s : TypedHeap.State) (i : Nat) (payload : Val)
    (rest : List Val) (saved : List (List Val)) : TypedHeap.State :=
  {s with
    objects := s.objects.set i none
    frames := rest :: saved
    temporary := payload :: s.temporary}

theorem payloads_set {objects : List (Option Object)}
    (lookup : objects[i]? = some (some object)) :
    (objects.filterMap (fun o => o.map Object.payload)).Perm
      (object.payload :: (objects.set i none).filterMap (fun o => o.map Object.payload)) := by
  induction objects generalizing i with
  | nil => simp at lookup
  | cons entry objects ih =>
    cases i with
    | zero =>
      simp at lookup
      subst entry
      exact List.Perm.refl _
    | succ i =>
      have tail := ih (by simpa using lookup)
      cases entry with
      | none => simpa using tail
      | some head =>
        simpa using (List.Perm.cons head.payload tail).trans (List.Perm.swap _ _ _)

/-- The complete handle list loses precisely the released right; moving a
payload between storage and callback state neither clones nor drops children. -/
theorem retire_values (frames : s.frames = (.rc schema h :: rest) :: saved)
    (lookup : s.objects[h.object]? = some (some object)) :
    (allValues s).Perm (.rc schema h :: allValues (retire s h.object object.payload rest saved)) := by
  have moved := payloads_set lookup
  simp only [allValues,roots,frames,List.flatten_cons,List.cons_append,retire]
  apply List.Perm.cons
  have perm := List.Perm.append_left (rest ++ saved.flatten ++ s.temporary) moved
  simp only [payloads] at perm ⊢
  have swap := List.Perm.append_left (rest ++ saved.flatten)
    (List.perm_middle (l₁ := s.temporary)
      (l₂ := (s.objects.set h.object none).filterMap (fun o => o.map Object.payload))
      (a := object.payload))
  exact perm.trans (by simpa only [List.append_assoc,List.cons_append] using swap)

theorem retire_handles (frames : s.frames = (.rc schema h :: rest) :: saved)
    (lookup : s.objects[h.object]? = some (some object)) :
    (allHandles s).Perm (h :: allHandles (retire s h.object object.payload rest saved)) := by
  simpa only [allHandles,List.flatMap_cons,handles,List.singleton_append] using
    List.Perm.flatMap_right handles (retire_values frames lookup)

/-- Every value surviving final release loses access to the retired slot.
This derives the absence condition from exact counts, rather than assuming
that removing an object preserves arbitrary schema/type derivations. -/
theorem retire_valid (valid : Valid s) (safe' : RcHeapAccounting.Invariant a')
    (frames : s.frames = (.rc schema h :: rest) :: saved)
    (lookup : s.objects[h.object]? = some (some object))
    (perm : a'.ledger.handles.Perm (allHandles (retire s h.object object.payload rest saved)))
    (zero : a'.ledger.counts h.object = 0) :
    Valid (retire s h.object object.payload rest saved) := by
  let target := retire s h.object object.payload rest saved
  have absent : ∀ v ∈ allValues target, ∀ k ∈ handles v, k.object ≠ h.object := by
    intro v hv k hk
    exact zero_excludes safe' zero (perm.mem_iff.mpr (List.mem_flatMap.mpr ⟨v,hv,hk⟩))
  obtain ⟨schemas,rootTyped,objects,unique,opaqueUnique⟩ := valid
  refine ⟨schemas,?_,?_,?_,?_⟩
  · intro v member
    have oldTyped : Typed s.schemas s.objects v (typeOf v) := by
      simp only [roots,retire,List.flatten_cons,List.mem_append,List.mem_cons] at member
      rcases member with (remaining | callers) | (rfl | temporary)
      · apply rootTyped v
        simp [roots,frames,remaining]
      · apply rootTyped v
        simp [roots,frames,callers]
      · exact (objects _ _ lookup).2.1
      · apply rootTyped v
        simp [roots,temporary]
    exact typed_retire oldTyped (absent v (List.mem_append_left _ member))
  · intro i entry newLookup
    have different : i ≠ h.object := by
      intro same
      subst i
      simp [retire,List.getElem?_set] at newLookup
    have oldLookup : s.objects[i]? = some (some entry) := by
      simpa [retire,List.getElem?_set,Ne.symm different] using newLookup
    obtain ⟨schemaLookup,typed,rank⟩ := objects i entry oldLookup
    refine ⟨schemaLookup,typed_retire typed ?_,rank⟩
    apply absent entry.payload
    apply List.mem_append_right
    apply List.mem_filterMap.mpr
    exact ⟨some entry,List.mem_of_getElem? newLookup,rfl⟩
  · exact perm.map Handle.right |>.nodup_iff.mp safe'.1.1.unique
  · have opaquePerm := List.Perm.flatMap_right opaqueRights (retire_values frames lookup)
    have changed := opaquePerm.nodup_iff.mp opaqueUnique
    simpa only [List.flatMap_cons,opaqueRights,List.nil_append] using changed

/-- Final release retires the object slot and transfers its payload into the
callback temporary domain. Its child rights keep their identities and counts;
their hosts become roots. No typed payload is present in both places. -/
theorem release_final (valid : Valid s) (safe : RcHeapAccounting.Invariant a)
    (corr : HeapSnapshot.Matches s a)
    (frames : s.frames = (.rc schema h :: rest) :: saved)
    (lookup : s.objects[h.object]? = some (some object))
    (last : a.ledger.counts h.object = 1) :
    let values := retire s h.object object.payload rest saved
    let remaining := allHandles values
    let target := RcHeapAccounting.release (RcHeapAccounting.reorder a (h :: remaining)) h remaining
    Valid values ∧ RcHeapAccounting.Invariant target ∧ HeapSnapshot.Matches values target := by
  dsimp only
  have perm := corr.1.trans (retire_handles frames lookup)
  have root : a.host h.right = none := corr.2.2.1 (h,none) (by simp [pop_claims frames])
  have safe' := RcHeapAccounting.release_preserves (RcHeapAccounting.reorder_preserves safe perm) rfl root
  have zero : (RcHeapAccounting.release
      (RcHeapAccounting.reorder a (h :: allHandles (retire s h.object object.payload rest saved))) h
      (allHandles (retire s h.object object.payload rest saved))).ledger.counts h.object = 0 := by
    simp [RcHeapAccounting.release,RcHeapAccounting.reorder,RcCopy.release,last]
  have slotBound := (List.getElem?_eq_some_iff.mp lookup).1
  refine ⟨retire_valid valid safe' frames lookup (List.Perm.refl _) zero,safe',
    List.Perm.refl _,?_,?_,?_⟩
  · simpa [RcHeapAccounting.release,RcHeapAccounting.reorder,RcCopy.release,retire] using corr.2.1
  · intro claim member
    simp only [HeapSnapshot.claims,List.mem_append,List.mem_map,List.mem_flatMap] at member
    rcases member with rootClaim | storedClaim
    · obtain ⟨k,⟨v,hv,hk⟩,eq⟩ := rootClaim
      subst claim
      simp only [roots,retire,List.flatten_cons,List.mem_append,List.mem_cons] at hv
      rcases hv with (remaining | callers) | (rfl | temporary)
      · have old : (k,none) ∈ HeapSnapshot.claims s := by
          apply List.mem_append_left
          apply List.mem_map.mpr
          exact ⟨k,List.mem_flatMap.mpr ⟨v,by simp [roots,frames,remaining],hk⟩,rfl⟩
        have oldHost := corr.2.2.1 (k,none) old
        simp [RcHeapAccounting.release,RcHeapAccounting.reorder,oldHost]
      · have old : (k,none) ∈ HeapSnapshot.claims s := by
          apply List.mem_append_left
          apply List.mem_map.mpr
          exact ⟨k,List.mem_flatMap.mpr ⟨v,by simp [roots,frames,callers],hk⟩,rfl⟩
        have oldHost := corr.2.2.1 (k,none) old
        simp [RcHeapAccounting.release,RcHeapAccounting.reorder,oldHost]
      · have old : (k,some h.object) ∈ HeapSnapshot.claims s := by
          apply List.mem_append_right
          apply List.mem_flatMap.mpr
          refine ⟨(some object,h.object),List.mk_mem_zipIdx_iff_getElem?.mpr lookup,?_⟩
          exact List.mem_map.mpr ⟨k,hk,rfl⟩
        have oldHost := corr.2.2.1 (k,some h.object) old
        simp [RcHeapAccounting.release,RcHeapAccounting.reorder,last,oldHost]
      · have old : (k,none) ∈ HeapSnapshot.claims s := by
          apply List.mem_append_left
          apply List.mem_map.mpr
          exact ⟨k,List.mem_flatMap.mpr ⟨v,by simp [roots,temporary],hk⟩,rfl⟩
        have oldHost := corr.2.2.1 (k,none) old
        simp [RcHeapAccounting.release,RcHeapAccounting.reorder,oldHost]
    · obtain ⟨⟨entry,i⟩,he,inner⟩ := storedClaim
      have newLookup := List.mk_mem_zipIdx_iff_getElem?.mp he
      cases entry with
      | none => simp at inner
      | some entry =>
        obtain ⟨k,hk,eq⟩ := List.mem_map.mp inner
        subst claim
        have different : i ≠ h.object := by
          intro same
          subst i
          simp [retire,slotBound] at newLookup
        have oldLookup : s.objects[i]? = some (some entry) := by
          simpa [retire,List.getElem?_set,Ne.symm different] using newLookup
        have old : (k,some i) ∈ HeapSnapshot.claims s := by
          apply List.mem_append_right
          apply List.mem_flatMap.mpr
          refine ⟨(some entry,i),List.mk_mem_zipIdx_iff_getElem?.mpr oldLookup,?_⟩
          exact List.mem_map.mpr ⟨k,hk,rfl⟩
        have oldHost := corr.2.2.1 (k,some i) old
        simp [RcHeapAccounting.release,RcHeapAccounting.reorder,last,oldHost,different]
  · intro i below
    have oldBelow : i < s.objects.length := by simpa [retire] using below
    by_cases same : i = h.object
    · subst i
      constructor
      · intro entry impossible
        simp [retire,slotBound] at impossible
      · intro _
        exact zero
    · have original := corr.2.2.2 i oldBelow
      constructor
      · intro entry newLookup
        have oldLookup : s.objects[i]? = some (some entry) := by
          simpa [retire,List.getElem?_set,Ne.symm same] using newLookup
        simpa [RcHeapAccounting.release,RcHeapAccounting.reorder,RcCopy.release,same] using
          original.1 entry oldLookup
      · intro newRetired
        have oldRetired : s.objects[i]? = some none := by
          simpa [retire,List.getElem?_set,Ne.symm same] using newRetired
        simpa [RcHeapAccounting.release,RcHeapAccounting.reorder,RcCopy.release,same] using
          original.2 oldRetired

/-- Moving whole roots between active/saved frames and callback temporaries
preserves the all-heap invariant. It does not duplicate a root or grant read
permission to a saved operand: those remain separate operation rules. -/
theorem reframe (valid : Valid s) (safe : RcHeapAccounting.Invariant a)
    (corr : HeapSnapshot.Matches s a)
    (sameRoots : (roots s).Perm (frames.flatten ++ temporary)) :
    let target := {s with frames := frames,temporary := temporary}
    Valid target ∧ RcHeapAccounting.Invariant a ∧ HeapSnapshot.Matches target a := by
  dsimp only
  have values : (allValues s).Perm
      (allValues {s with frames := frames,temporary := temporary}) :=
    List.Perm.append_right _ sameRoots
  have handlePerm := List.Perm.flatMap_right handles values
  obtain ⟨schemas,rootTyped,objects,unique,opaqueUnique⟩ := valid
  refine ⟨⟨schemas,?_,objects,handlePerm.map Handle.right |>.nodup_iff.mp unique,
    (List.Perm.flatMap_right opaqueRights values).nodup_iff.mp opaqueUnique⟩,safe,
    corr.1.trans handlePerm,corr.2.1,?_,corr.2.2.2⟩
  · intro v member
    exact rootTyped v (sameRoots.mem_iff.mpr member)
  · intro claim member
    simp only [HeapSnapshot.claims,List.mem_append] at member
    apply corr.2.2.1 claim
    rcases member with root | stored
    · apply List.mem_append_left
      exact (List.Perm.flatMap_right handles sameRoots |>.map (fun h => (h,(none : Option Nat)))).mem_iff.mpr root
    · exact List.mem_append_right _ stored

/-- Structural callback instructions replace just the active work stack.
Their type derivations and exact leaf lists are local obligations; no destination
snapshot checker is used to recover validity. -/
theorem replace_active (valid : Valid s) (safe : RcHeapAccounting.Invariant a)
    (corr : HeapSnapshot.Matches s a) (framesEq : s.frames = before :: saved)
    (typed : ∀ v ∈ after, Typed s.schemas s.objects v (typeOf v))
    (handlesEq : before.flatMap handles = after.flatMap handles)
    (opaqueEq : before.flatMap opaqueRights = after.flatMap opaqueRights) :
    let target := {s with frames := after :: saved}
    Valid target ∧ RcHeapAccounting.Invariant a ∧ HeapSnapshot.Matches target a := by
  dsimp only
  have allHandlesEq : allHandles s = allHandles {s with frames := after :: saved} := by
    simp only [allHandles,allValues,roots,payloads,framesEq,List.flatten_cons,List.flatMap_append]
    rw [handlesEq]
  have allOpaqueEq : allOpaque s = allOpaque {s with frames := after :: saved} := by
    simp only [allOpaque,allValues,roots,payloads,framesEq,List.flatten_cons,List.flatMap_append]
    rw [opaqueEq]
  obtain ⟨schemas,rootTyped,objects,unique,opaqueUnique⟩ := valid
  refine ⟨⟨schemas,?_,objects,?_,?_⟩,safe,?_,corr.2.1,?_,corr.2.2.2⟩
  · intro v member
    simp only [roots,List.flatten_cons,List.mem_append] at member
    rcases member with (active | caller) | temporary
    · exact typed v active
    · apply rootTyped v
      simp [roots,framesEq,caller]
    · apply rootTyped v
      simp [roots,temporary]
  · rw [← allHandlesEq]
    exact unique
  · rw [← allOpaqueEq]
    exact opaqueUnique
  · rw [← allHandlesEq]
    exact corr.1
  · intro claim member
    apply corr.2.2.1 claim
    have claimsEq : HeapSnapshot.claims s = HeapSnapshot.claims {s with frames := after :: saved} := by
      simp only [HeapSnapshot.claims,roots,framesEq,List.flatten_cons,List.flatMap_append,List.map_append]
      rw [handlesEq]
    rw [claimsEq]
    exact member

end Ownership.HeapRelease
