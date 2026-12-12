/- Finite, executable validation of all-heap ledgers. Infinite functions in the
accounting specification are represented by finite vectors with fixed defaults. -/
import Ownership.TypedHeap
namespace Ownership.HeapSnapshot
open Ownership.RcCopy

structure Ledger where
  handles : List Handle
  deadRights : List Nat
  nextRight : Nat
  counts : List Nat
  deadObjects : List Nat
  hosts : List (Option Nat)
  deriving DecidableEq, Repr

def accounting (l : Ledger) : RcHeapAccounting.State :=
  ⟨⟨l.handles,l.deadRights,l.nextRight,fun o => l.counts[o]?.getD 0,
    l.counts.length,l.deadObjects⟩,fun r => l.hosts[r]?.getD none⟩

def check (l : Ledger) : Bool :=
  decide ((l.handles.map Handle.right).Nodup) && decide l.deadRights.Nodup &&
  l.handles.all (fun h => h.right < l.nextRight) &&
  l.deadRights.all (fun r => r < l.nextRight) &&
  l.handles.all (fun h => !(l.deadRights.contains h.right)) &&
  (List.range l.nextRight).all (fun r => (l.handles.map Handle.right).contains r || l.deadRights.contains r) &&
  l.handles.all (fun h => h.object < l.counts.length) &&
  (List.range l.counts.length).all (fun o => l.counts[o]?.getD 0 == count o l.handles) &&
  decide l.deadObjects.Nodup &&
  l.deadObjects.all (fun o => o < l.counts.length && l.counts[o]?.getD 0 == 0) &&
  (List.range l.counts.length).all (fun o => 0 < l.counts[o]?.getD 0 || l.deadObjects.contains o) &&
  l.handles.all (fun h => match l.hosts[h.right]?.getD none with
    | none => true
    | some p => h.object < p && p < l.counts.length && 0 < l.counts[p]?.getD 0)

theorem count_above (bound : ∀ h ∈ hs, h.object < n) (above : n ≤ o) : count o hs = 0 := by
  induction hs with
  | nil => rfl
  | cons h hs ih =>
    have hb := bound h (by simp)
    have ne : h.object ≠ o := by omega
    have tail := ih (by intro k hk; exact bound k (by simp [hk]))
    simp [count,ne,tail]

theorem checker_sound (checked : check l = true) : RcHeapAccounting.Invariant (accounting l) := by
  simp only [check,Bool.and_eq_true,decide_eq_true_eq,List.all_eq_true,
    Bool.not_eq_true',
    Bool.or_eq_true,List.contains_iff,beq_iff_eq,List.mem_range] at checked
  obtain ⟨⟨⟨⟨⟨⟨⟨⟨⟨⟨⟨unique,deadUnique⟩,bound⟩,deadBound⟩,separated⟩,complete⟩,
    objectBound⟩,counts⟩,deadObjectUnique⟩,dead⟩,objectComplete⟩,hosts⟩ := checked
  refine ⟨⟨⟨unique,deadUnique,?_,deadBound,?_,complete⟩,?_,objectBound,
    deadObjectUnique,dead,objectComplete⟩,?_⟩
  · intro r hr
    obtain ⟨h,hh,rfl⟩ := List.mem_map.mp hr
    exact bound h hh
  · intro r hr
    obtain ⟨h,hh,rfl⟩ := List.mem_map.mp hr
    have no := separated h hh
    intro member
    have yes := List.contains_iff.mpr member
    change l.deadRights.contains h.right = true at yes
    rw [no] at yes
    contradiction
  · intro o
    by_cases below : o < l.counts.length
    · exact counts o below
    · have above : l.counts.length ≤ o := by omega
      have zero := count_above objectBound above
      simp only [accounting]
      rw [List.getElem?_eq_none (by omega),Option.getD_none,zero]
  · intro h hh p hp
    have fact := hosts h hh
    change l.hosts[h.right]?.getD none = some p at hp
    simpa only [hp,Bool.and_eq_true,decide_eq_true_eq,accounting,and_assoc] using fact

/-- Root and payload host claims retain their actual value-tree location. -/
def claims (s : TypedHeap.State) : List (Handle × Option Nat) :=
  ((TypedHeap.roots s).flatMap PayloadTree.handles).map (fun h => (h,none)) ++
  s.objects.zipIdx.flatMap (fun (entry,i) =>
    match entry with
    | none => []
    | some object => (PayloadTree.handles object.payload).map (fun h => (h,some i)))

/-- Correspondence is checked independently of the untyped ledger invariant.
The first condition retains every root/frame/temporary and every payload leaf. -/
def Corresponds (s : TypedHeap.State) (l : Ledger) : Prop :=
  l.handles.Perm (TypedHeap.allHandles s) ∧
  l.counts.length = s.objects.length ∧
  (∀ claim ∈ claims s, (accounting l).host claim.1.right = claim.2) ∧
  TypedHeap.CountsValid ⟨s,l.counts⟩

def checkCorrespondence (s : TypedHeap.State) (l : Ledger) : Bool :=
  decide (l.handles.Perm (TypedHeap.allHandles s)) &&
  (l.counts.length == s.objects.length) &&
  (claims s).all (fun (h,host) => (l.hosts[h.right]?.getD none) == host) &&
  TypedHeap.checkCounts ⟨s,l.counts⟩

theorem correspondence_sound (checked : checkCorrespondence s l = true) : Corresponds s l := by
  have pair := Bool.and_eq_true_iff.mp checked
  have core : (l.handles.Perm (TypedHeap.allHandles s) ∧ l.counts.length = s.objects.length) ∧
      (∀ claim ∈ claims s, (accounting l).host claim.1.right = claim.2) := by
    simpa only [checkCorrespondence,accounting,Bool.and_eq_true,
      decide_eq_true_eq,beq_iff_eq,List.all_eq_true] using pair.1
  exact ⟨core.1.1,core.1.2,core.2,TypedHeap.counts_sound pair.2⟩

/-- All three obligations are derived from acceptance: typed finite heap,
all-heap count/right safety, and exact location correspondence. -/
def checkAll (s : TypedHeap.State) (l : Ledger) : Bool :=
  TypedHeap.check s && check l && checkCorrespondence s l

theorem accepted (checked : checkAll s l = true) :
    TypedHeap.Valid s ∧ RcHeapAccounting.Invariant (accounting l) ∧ Corresponds s l := by
  have facts : (TypedHeap.check s = true ∧ check l = true) ∧
      checkCorrespondence s l = true := by simpa only [checkAll,Bool.and_eq_true] using checked
  exact ⟨TypedHeap.checker_sound facts.1.1,checker_sound facts.1.2,correspondence_sound facts.2⟩


/-- A live object's stored payload contributes all of its handles to the full
state. Membership in the root list is deliberately a separate condition. -/
theorem payload_handles {s : TypedHeap.State} {object : TypedHeap.Object} {i : Nat} (lookup : s.objects[i]? = some (some object))
    (member : h ∈ PayloadTree.handles object.payload) : h ∈ TypedHeap.allHandles s := by
  apply List.mem_flatMap.mpr
  refine ⟨object.payload,?_,member⟩
  apply List.mem_append_right
  apply List.mem_filterMap.mpr
  exact ⟨some object,List.mem_of_getElem? lookup,rfl⟩

theorem root_handles (member : v ∈ TypedHeap.roots s)
    (leaf : h ∈ PayloadTree.handles v) : h ∈ TypedHeap.allHandles s := by
  apply List.mem_flatMap.mpr
  exact ⟨v,List.mem_append_left _ member,leaf⟩

/-- General form of correspondence, also usable for the accounting result of
a semantic operation before serializing it into another finite snapshot. -/
def LiveObjects (s : TypedHeap.State) (a : RcHeapAccounting.State) : Prop :=
  ∀ i, i < s.objects.length →
    (∀ object, s.objects[i]? = some (some object) → 0 < a.ledger.counts i) ∧
    (s.objects[i]? = some none → a.ledger.counts i = 0)

def Matches (s : TypedHeap.State) (a : RcHeapAccounting.State) : Prop :=
  a.ledger.handles.Perm (TypedHeap.allHandles s) ∧
  a.ledger.nextObject = s.objects.length ∧
  (∀ claim ∈ claims s, a.host claim.1.right = claim.2) ∧ LiveObjects s a

/-- Entry snapshot acceptance establishes the semantic correspondence used
between operations; later preservation need not re-run the snapshot checker. -/
theorem accepted_matches (checked : checkAll s l = true) :
    TypedHeap.Valid s ∧ RcHeapAccounting.Invariant (accounting l) ∧ Matches s (accounting l) := by
  obtain ⟨valid,safe,corr⟩ := accepted checked
  refine ⟨valid,safe,corr.1,corr.2.1,corr.2.2.1,?_⟩
  intro i bound
  have counts := corr.2.2.2.2 i bound
  exact ⟨counts.2.2,counts.2.1⟩

/-- A checked read threads the parent operand and performs exactly the retains
specified by the typed payload clone in the actual all-heap accounting model.
No safe-state, safe-callback, schema or location hypothesis replaces acceptance. -/
theorem read_retention (_valid : TypedHeap.Valid s) (safe : RcHeapAccounting.Invariant a)
    (corr : Matches s a)
    (done : TypedHeap.read s operand a.ledger.nextRight = some (result,k)) :
    ∃ payload cloned t,
      result = .pair operand cloned ∧
      TypedHeap.ViewRule s operand payload ∧
      PayloadTree.CloneRule payload a.ledger.nextRight cloned k ∧
      RcHeapAccounting.Invariant t ∧
      RetainBatch.run (PayloadTree.handles payload) a =
        some (t,PayloadTree.handles cloned) ∧
      (∀ o, t.ledger.counts o = a.ledger.counts o + count o (PayloadTree.handles payload)) ∧
      ((PayloadTree.handles cloned).map Handle.right).Nodup ∧
      (∀ r ∈ (PayloadTree.handles payload).map Handle.right,
        r ∉ (PayloadTree.handles cloned).map Handle.right) := by
  cases TypedHeap.read_sound done with
  | read viewRule cloneRule =>
    rename_i payload cloned
    have members : ∀ h ∈ PayloadTree.handles payload, h ∈ a.ledger.handles := by
      intro h member
      cases viewRule with
      | root _ lookup _ =>
        exact corr.1.mem_iff.mpr (payload_handles lookup member)
    obtain ⟨t,added,run⟩ := RetainBatch.run_complete members
    obtain ⟨_,rights,objects⟩ := RetainBatch.run_layout run
    have sameRights : added.map Handle.right =
        (PayloadTree.handles cloned).map Handle.right :=
      rights.trans (PayloadTree.clone_right_sequence cloneRule).symm
    have sameObjects : added.map Handle.object =
        (PayloadTree.handles cloned).map Handle.object :=
      objects.trans (PayloadTree.clone_objects cloneRule)
    have same := PayloadRetainBridge.handle_list_ext sameRights sameObjects
    subst added
    refine ⟨_,_,t,rfl,viewRule,cloneRule,RetainBatch.run_preserves safe run,run,
      RetainBatch.run_counts run,PayloadTree.cloned_rights_unique cloneRule,?_⟩
    apply PayloadTree.cloned_rights_disjoint cloneRule
    intro r member
    obtain ⟨h,hh,rfl⟩ := List.mem_map.mp member
    exact safe.1.1.below _ (List.mem_map.mpr ⟨h,members h hh,rfl⟩)

theorem checked_read_retention (checked : checkAll s l = true)
    (done : TypedHeap.read s operand l.nextRight = some (result,k)) :
    ∃ payload cloned t,
      result = .pair operand cloned ∧
      TypedHeap.ViewRule s operand payload ∧
      PayloadTree.CloneRule payload l.nextRight cloned k ∧
      RcHeapAccounting.Invariant t ∧
      RetainBatch.run (PayloadTree.handles payload) (accounting l) =
        some (t,PayloadTree.handles cloned) ∧
      (∀ o, t.ledger.counts o = (accounting l).ledger.counts o + count o (PayloadTree.handles payload)) ∧
      ((PayloadTree.handles cloned).map Handle.right).Nodup ∧
      (∀ r ∈ (PayloadTree.handles payload).map Handle.right,
        r ∉ (PayloadTree.handles cloned).map Handle.right) := by
  obtain ⟨valid,safe,corr⟩ := accepted_matches checked
  exact read_retention valid safe corr done

/-- The root-only counterexample is now rejected despite exact count equality. -/
def nestedLedger : Ledger :=
  ⟨[⟨1,1⟩,⟨0,0⟩],[],2,[1,1],[],[some 1,none]⟩

example : checkAll TypedHeap.nested nestedLedger = true := by decide
example : check {nestedLedger with counts := [0,1]} = false := by decide
example : checkCorrespondence TypedHeap.nested {nestedLedger with hosts := [none,none]} = false := by decide
example : checkAll TypedHeap.nested {nestedLedger with handles := [⟨1,1⟩],counts := [0,1]} = false := by decide
example : checkAll TypedHeap.nested {nestedLedger with hosts := [some 0,none]} = false := by decide
example : check {nestedLedger with deadRights := [0]} = false := by decide


theorem claim_member (member : claim ∈ claims s) : claim.1 ∈ TypedHeap.allHandles s := by
  simp only [claims,List.mem_append,List.mem_map,List.mem_flatMap] at member
  rcases member with root | stored
  · obtain ⟨h,⟨v,hv,hh⟩,eq⟩ := root
    subst claim
    exact root_handles hv hh
  · obtain ⟨⟨entry,i⟩,he,inner⟩ := stored
    cases entry with
    | none => simp at inner
    | some object =>
      simp only [List.mem_map] at inner
      obtain ⟨h,hh,eq⟩ := inner
      subst claim
      exact payload_handles (List.mk_mem_zipIdx_iff_getElem?.mp he) hh

theorem claims_addClone : (claims (TypedHeap.addClone s cloned)).Perm
    ((PayloadTree.handles cloned).map (fun h => (h,none)) ++ claims s) := by
  have rootValues : (TypedHeap.roots (TypedHeap.addClone s cloned)).Perm
      (cloned :: TypedHeap.roots s) := by
    simpa only [TypedHeap.roots,TypedHeap.addClone] using
      (List.perm_middle (l₁ := s.frames.flatten) (l₂ := s.temporary) (a := cloned))
  have rootHandles := List.Perm.flatMap_right PayloadTree.handles rootValues
  have rootClaims := rootHandles.map (fun h => (h,(none : Option Nat)))
  let stored := s.objects.zipIdx.flatMap (fun (entry,i) =>
    match entry with
    | none => []
    | some object => (PayloadTree.handles object.payload).map (fun h => (h,some i)))
  have composed := List.Perm.append_right stored rootClaims
  simpa only [stored,claims,TypedHeap.addClone,List.flatMap_cons,List.map_append,List.append_assoc] using composed

/-- A checked read can install its result while retaining full typed state
validity, all-heap count safety, exact root/host correspondence and the original
parent operand. This proves one operation, not arbitrary callback/CFG code. -/
theorem read_state (valid : TypedHeap.Valid s) (safe : RcHeapAccounting.Invariant a)
    (corr : Matches s a)
    (done : TypedHeap.read s operand a.ledger.nextRight = some (result,k)) :
    ∃ payload cloned t,
      result = .pair operand cloned ∧
      TypedHeap.ViewRule s operand payload ∧
      PayloadTree.CloneRule payload a.ledger.nextRight cloned k ∧
      TypedHeap.Valid (TypedHeap.addClone s cloned) ∧
      RcHeapAccounting.Invariant t ∧
      Matches (TypedHeap.addClone s cloned) t ∧
      RetainBatch.run (PayloadTree.handles payload) a =
        some (t,PayloadTree.handles cloned) := by
  obtain ⟨payload,cloned,t,resultEq,viewRule,cloneRule,safe',run,_,_,_⟩ :=
    read_retention valid safe corr done
  have oldBound : ∀ r ∈ (TypedHeap.allHandles s).map Handle.right, r < a.ledger.nextRight := by
    intro r member
    obtain ⟨h,hh,rfl⟩ := List.mem_map.mp member
    exact safe.1.1.below _ (List.mem_map.mpr ⟨h,corr.1.mem_iff.mpr hh,rfl⟩)
  have typed : TypedHeap.Typed s.schemas s.objects payload (PayloadTree.typeOf payload) := by
    obtain ⟨_,_,_,_,_,_,_,typed⟩ :=
      TypedHeap.checked_view_typed (TypedHeap.checker_complete valid)
        (TypedHeap.view_complete viewRule)
    exact typed
  have valid' := TypedHeap.addClone_valid valid cloneRule typed oldBound
  refine ⟨payload,cloned,t,resultEq,viewRule,cloneRule,valid',safe',?_,run⟩
  refine ⟨?_,?_,?_,?_⟩
  · exact (RetainBatch.run_handles run).trans
      ((List.Perm.append_left _ corr.1).trans TypedHeap.addClone_handles.symm)
  · exact (RetainBatch.run_nextObject run).trans corr.2.1
  · intro claim member
    have origin := claims_addClone.mem_iff.mp member
    simp only [List.mem_append,List.mem_map] at origin
    rcases origin with new | old
    · obtain ⟨h,hh,rfl⟩ := new
      exact RetainBatch.run_new_roots run h hh
    · have oldMember := claim_member old
      have bound := oldBound claim.1.right (List.mem_map.mpr ⟨claim.1,oldMember,rfl⟩)
      exact (RetainBatch.run_old_hosts run bound).trans (corr.2.2.1 claim old)
  · intro i below
    have initialCounts := corr.2.2.2 i below
    have counts := RetainBatch.run_counts run i
    constructor
    · intro object lookup
      have positive := initialCounts.1 object lookup
      rw [counts]
      change 0 < a.ledger.counts i + count i (PayloadTree.handles payload)
      omega
    · intro retired
      have zero := initialCounts.2 retired
      have noPayload := TypedHeap.typed_no_retired typed retired
      simp only [counts,zero,noPayload,Nat.add_zero]

theorem checked_read_state (checked : checkAll s l = true)
    (done : TypedHeap.read s operand l.nextRight = some (result,k)) :
    ∃ payload cloned t,
      result = .pair operand cloned ∧
      TypedHeap.ViewRule s operand payload ∧
      PayloadTree.CloneRule payload l.nextRight cloned k ∧
      TypedHeap.Valid (TypedHeap.addClone s cloned) ∧
      RcHeapAccounting.Invariant t ∧
      Matches (TypedHeap.addClone s cloned) t ∧
      RetainBatch.run (PayloadTree.handles payload) (accounting l) =
        some (t,PayloadTree.handles cloned) := by
  obtain ⟨valid,safe,corr⟩ := accepted_matches checked
  exact read_state valid safe corr done

/-- With complete location correspondence, every accounting root is a real
frame/temporary root. A stored payload leaf cannot masquerade as a root. -/
theorem root_origin (corr : Matches s a) (member : h ∈ a.ledger.handles)
    (root : a.host h.right = none) : h ∈ (TypedHeap.roots s).flatMap PayloadTree.handles := by
  have actual := corr.1.mem_iff.mp member
  obtain ⟨v,hv,hh⟩ := List.mem_flatMap.mp actual
  simp only [TypedHeap.allValues,List.mem_append] at hv
  rcases hv with realRoot | stored
  · exact List.mem_flatMap.mpr ⟨v,realRoot,hh⟩
  · obtain ⟨entry,he,payloadEq⟩ := List.mem_filterMap.mp stored
    cases entry with
    | none => simp at payloadEq
    | some object =>
      simp only [Option.map_some,Option.some.injEq] at payloadEq
      subst v
      obtain ⟨i,lookup⟩ := List.mem_iff_getElem?.mp he
      have claim : (h,some i) ∈ claims s := by
        apply List.mem_append_right
        apply List.mem_flatMap.mpr
        refine ⟨(some object,i),List.mk_mem_zipIdx_iff_getElem?.mpr lookup,?_⟩
        exact List.mem_map.mpr ⟨h,hh,rfl⟩
      have host := corr.2.2.1 (h,some i) claim
      rw [root] at host
      contradiction

end Ownership.HeapSnapshot
