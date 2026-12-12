/- Explicit move of one active payload root into a fresh nominal Rc object.
Schemas are finite and may be recursive; allocating a value never unfolds one. -/
import Ownership.HeapSnapshot
namespace Ownership.HeapAllocation
open Ownership.PayloadTree Ownership.TypedHeap Ownership.RcCopy

/-- The active frame supplies the complete payload. Saved frames and callback
temporaries remain outside the allocation operand. -/
def allocate (s : TypedHeap.State) (schema next : Nat) : Option TypedHeap.State := do
  let (payload :: rest) :: saved := s.frames | none
  if s.schemas[schema]? != some (typeOf payload) then none else
    some {s with
      objects := s.objects ++ [some ⟨schema,payload⟩]
      frames := (.rc schema ⟨next,s.objects.length⟩ :: rest) :: saved}

inductive Rule : TypedHeap.State → Nat → Nat → TypedHeap.State → Prop where
  | allocate : s.frames = (payload :: rest) :: saved →
      s.schemas[schema]? = some (typeOf payload) →
      Rule s schema next {s with
        objects := s.objects ++ [some ⟨schema,payload⟩]
        frames := (.rc schema ⟨next,s.objects.length⟩ :: rest) :: saved}

theorem allocation_sound (done : allocate s schema next = some t) : Rule s schema next t := by
  cases frameEq : s.frames with
  | nil => simp [allocate,frameEq] at done
  | cons frame saved =>
    cases frame with
    | nil => simp [allocate,frameEq] at done
    | cons payload rest =>
      simp only [allocate,frameEq] at done
      by_cases same : s.schemas[schema]? = some (typeOf payload)
      · simp [same] at done
        subst t
        exact .allocate frameEq same
      · simp [same] at done

theorem allocation_complete (rule : Rule s schema next t) : allocate s schema next = some t := by
  cases rule with
  | allocate frames schema => simp [allocate,frames,schema]

/-- Existing values retain their target-object/schema correspondence when the
heap grows. New storage cannot reinterpret an old nominal identity. -/
theorem typed_extend (typed : Typed schemas heap v ty) :
    Typed schemas (heap ++ [entry]) v ty := by
  induction typed with
  | copy => exact .copy
  | «opaque» => exact .opaque
  | rc lookup same existsSchema =>
    apply Typed.rc (object := _) ?_ same existsSchema
    have bound := (List.getElem?_eq_some_iff.mp lookup).1
    simpa only [List.getElem?_append_left bound] using lookup
  | pair _ _ iha ihb => exact .pair iha ihb
  | left wf _ ih => exact .left wf ih
  | right wf _ ih => exact .right wf ih

/-- The object payload is transferred from the active root into the heap. All
old rights remain exactly once; only the new object's handle right is added. -/
theorem allocation_values (rule : Rule s schema next t) :
    (allValues t).Perm (.rc schema ⟨next,s.objects.length⟩ :: allValues s) := by
  cases rule with
  | allocate frames schemaProof =>
    rename_i payload rest saved
    simp only [allValues,roots,payloads,frames,List.flatten_cons,List.filterMap_append,
      List.filterMap_cons,List.filterMap_nil,Option.map_some,
      List.cons_append,List.append_assoc]
    apply List.Perm.cons
    simpa only [List.append_assoc,List.singleton_append] using
      (List.perm_append_comm (l₁ := rest ++ saved.flatten ++ s.temporary ++ payloads s) (l₂ := [payload]))

/-- Rc object creation preserves the finite typed heap and complete right
partition. Its all-heap fresh-counter premise is supplied by ledger acceptance. -/
theorem allocation_valid (valid : Valid s) (rule : Rule s schema next t)
    (fresh : ∀ r ∈ (allHandles s).map Handle.right, r < next)
    (objectBound : ∀ h ∈ allHandles s, h.object < s.objects.length) : Valid t := by
  obtain ⟨schemas,rootTyped,objects,unique,opaqueUnique⟩ := valid
  cases rule with
  | allocate frames schemaLookup =>
    rename_i payload rest saved
    have payloadMember : payload ∈ roots s := by simp [roots,frames]
    have payloadTyped := rootTyped payload payloadMember
    have newSchema : (s.schemas[schema]?).isSome = true := by simp [schemaLookup]
    have extendedPayload := typed_extend (entry := some ⟨schema,payload⟩) payloadTyped
    have handleTyped : Typed s.schemas (s.objects ++ [some ⟨schema,payload⟩])
        (.rc schema ⟨next,s.objects.length⟩) (.rc schema) := by
      apply Typed.rc (object := ⟨schema,payload⟩) ?_ rfl newSchema
      simp
    refine ⟨schemas,?_,?_,?_,?_⟩
    · intro v member
      have origin : v = .rc schema ⟨next,s.objects.length⟩ ∨ v ∈ roots s := by
        simp only [roots,frames,List.flatten_cons,List.mem_append,List.mem_cons] at member ⊢
        rcases member with ((same | old) | savedMember) | temporary
        · exact .inl same
        · exact .inr (.inl (.inl (.inr old)))
        · exact .inr (.inl (.inr savedMember))
        · exact .inr (.inr temporary)
      rcases origin with rfl | old
      · exact handleTyped
      · exact typed_extend (rootTyped v old)
    · intro i object lookup
      change (s.objects ++ [some ⟨schema,payload⟩])[i]? = some (some object) at lookup
      by_cases before : i < s.objects.length
      · rw [List.getElem?_append_left before] at lookup
        obtain ⟨schema,typed,rank⟩ := objects i object lookup
        exact ⟨schema,typed_extend typed,rank⟩
      · have index : i = s.objects.length := by
          have bound := (List.getElem?_eq_some_iff.mp lookup).1
          simp only [List.length_append,List.length_cons,List.length_nil] at bound
          omega
        subst i
        simp at lookup
        subst object
        refine ⟨schemaLookup,extendedPayload,?_⟩
        intro h hh
        exact objectBound h (HeapSnapshot.root_handles payloadMember hh)
    · have perm := (List.Perm.flatMap_right handles
        (allocation_values (Rule.allocate (next := next) frames schemaLookup))).map Handle.right
      apply perm.nodup_iff.mpr
      simp only [List.flatMap_cons,handles,List.map_cons,
        List.singleton_append,List.nodup_cons]
      refine ⟨?_,unique⟩
      intro member
      have bound := fresh next member
      omega
    · have perm := List.Perm.flatMap_right opaqueRights
        (allocation_values (Rule.allocate (next := next) frames schemaLookup))
      apply perm.nodup_iff.mpr
      simpa only [List.flatMap_cons,opaqueRights,List.nil_append] using opaqueUnique

/-- A checked active-root allocation obtains its premises from the accepted
full heap. Moving child handles into the new payload does not retain them. -/
theorem allocate_preserves (valid : Valid s) (safe : RcHeapAccounting.Invariant a)
    (corr : HeapSnapshot.Matches s a)
    (done : allocate s schema a.ledger.nextRight = some t) :
    Valid t ∧ ∃ payload rest saved,
      s.frames = (payload :: rest) :: saved ∧
      RcHeapAccounting.Invariant
        (RcHeapAccounting.fresh a ((handles payload).map Handle.right)) ∧
      (RcHeapAccounting.fresh a ((handles payload).map Handle.right)).ledger.handles.Perm
        (allHandles t) ∧
      (∀ h ∈ handles payload,
        (RcHeapAccounting.fresh a ((handles payload).map Handle.right)).host h.right =
          some s.objects.length) ∧
      (∀ o, o < s.objects.length →
        (RcHeapAccounting.fresh a ((handles payload).map Handle.right)).ledger.counts o =
          a.ledger.counts o) := by
  have bound : ∀ r ∈ (allHandles s).map Handle.right, r < a.ledger.nextRight := by
    intro r member
    obtain ⟨h,hh,rfl⟩ := List.mem_map.mp member
    exact safe.1.1.below _ (List.mem_map.mpr ⟨h,corr.1.mem_iff.mpr hh,rfl⟩)
  have objectBound : ∀ h ∈ allHandles s, h.object < s.objects.length := by
    intro h member
    rw [← corr.2.1]
    exact safe.1.2.2.1 h (corr.1.mem_iff.mpr member)
  have valid' := allocation_valid valid (allocation_sound done) bound objectBound
  refine ⟨valid',?_⟩
  cases allocation_sound done with
  | allocate frames schemaLookup =>
    rename_i payload rest saved
    have member : payload ∈ roots s := by simp [roots,frames]
    have rootHost : ∀ h ∈ handles payload, a.host h.right = none := by
      intro h hh
      apply corr.2.2.1 (h,none)
      apply List.mem_append_left
      apply List.mem_map.mpr
      exact ⟨h,List.mem_flatMap.mpr ⟨payload,member,hh⟩,rfl⟩
    have selectedRoots : ∀ h ∈ a.ledger.handles,
        h.right ∈ (handles payload).map Handle.right → a.host h.right = none := by
      intro h _ selected
      obtain ⟨k,hk,eq⟩ := List.mem_map.mp selected
      rw [← eq]
      exact rootHost k hk
    refine ⟨payload,rest,saved,frames,RcHeapAccounting.fresh_preserves safe selectedRoots,?_,?_,?_⟩
    · have perm := List.Perm.flatMap_right handles
        (allocation_values (Rule.allocate (next := a.ledger.nextRight) frames schemaLookup))
      simp only [List.flatMap_cons,handles,List.singleton_append] at perm
      exact (List.Perm.cons _ corr.1).trans (by simpa [corr.2.1] using perm.symm)
    · intro h hh
      have old : h ∈ allHandles s := HeapSnapshot.root_handles member hh
      have below := bound h.right (List.mem_map.mpr ⟨h,old,rfl⟩)
      have different : h.right ≠ a.ledger.nextRight := by omega
      have selected : h.right ∈ (handles payload).map Handle.right := List.mem_map.mpr ⟨h,hh,rfl⟩
      simp only [RcHeapAccounting.fresh,if_neg different,if_pos selected,corr.2.1]
    · intro o below
      have different : o ≠ a.ledger.nextObject := by
        rw [corr.2.1]
        omega
      simp [RcHeapAccounting.fresh,RcCopy.fresh,different]

theorem checked_allocate (checked : HeapSnapshot.checkAll s l = true)
    (done : allocate s schema l.nextRight = some t) :
    Valid t ∧ ∃ payload rest saved,
      s.frames = (payload :: rest) :: saved ∧
      RcHeapAccounting.Invariant
        (RcHeapAccounting.fresh (HeapSnapshot.accounting l) ((handles payload).map Handle.right)) ∧
      (RcHeapAccounting.fresh (HeapSnapshot.accounting l) ((handles payload).map Handle.right)).ledger.handles.Perm
        (allHandles t) ∧
      (∀ h ∈ handles payload,
        (RcHeapAccounting.fresh (HeapSnapshot.accounting l) ((handles payload).map Handle.right)).host h.right =
          some s.objects.length) ∧
      (∀ o, o < s.objects.length →
        (RcHeapAccounting.fresh (HeapSnapshot.accounting l) ((handles payload).map Handle.right)).ledger.counts o =
          (HeapSnapshot.accounting l).ledger.counts o) := by
  obtain ⟨valid,safe,corr⟩ := HeapSnapshot.accepted_matches checked
  exact allocate_preserves valid safe corr done

/-- Host claims after allocation split into the new root, unchanged remaining
roots, old stored claims, and the moved payload's claims at its new host. -/
theorem allocation_claims {s : TypedHeap.State} :
    HeapSnapshot.claims {s with
      objects := s.objects ++ [some ⟨schema,payload⟩]
      frames := (.rc schema ⟨next,s.objects.length⟩ :: rest) :: saved} =
    (⟨next,s.objects.length⟩,none) ::
      (((rest ++ saved.flatten ++ s.temporary).flatMap handles).map (fun h => (h,none)) ++
        (s.objects.zipIdx.flatMap (fun (entry,i) => match entry with
          | none => []
          | some object => (handles object.payload).map (fun h => (h,some i)))) ++
        (handles payload).map (fun h => (h,some s.objects.length))) := by
  simp [HeapSnapshot.claims,roots,List.zipIdx_append,List.flatMap_append,
    handles,List.map_append,List.append_assoc]
  <;> rfl

/-- A remaining root cannot carry any moved payload right. This follows from
full-state uniqueness, including saved frames and callback temporaries. -/
theorem remaining_disjoint (valid : Valid s)
    (frames : s.frames = (payload :: rest) :: saved)
    (member : h ∈ (rest ++ saved.flatten ++ s.temporary).flatMap handles) :
    h.right ∉ (handles payload).map Handle.right := by
  have unique := valid.2.2.2.1
  have split : allHandles s = handles payload ++
      (rest ++ saved.flatten ++ s.temporary).flatMap handles ++ (payloads s).flatMap handles := by
    simp [allHandles,allValues,roots,frames,List.flatMap_append,List.append_assoc]
  rw [split,List.map_append,List.map_append] at unique
  have disjoint := (List.nodup_append.mp (List.nodup_append.mp unique).1).2.2
  intro selected
  exact disjoint h.right selected h.right
    (List.mem_map.mpr ⟨h,member,rfl⟩) rfl

/-- Full post-allocation correspondence: the new handle is a root, only the
selected payload rights change host, old roots/storage keep their locations, and
live/retired slots agree with exact all-heap counts. -/
theorem allocate_matches (valid : Valid s) (safe : RcHeapAccounting.Invariant a)
    (corr : HeapSnapshot.Matches s a)
    (done : allocate s schema a.ledger.nextRight = some t) :
    ∃ payload rest saved,
      s.frames = (payload :: rest) :: saved ∧
      Valid t ∧
      RcHeapAccounting.Invariant
        (RcHeapAccounting.fresh a ((handles payload).map Handle.right)) ∧
      HeapSnapshot.Matches t
        (RcHeapAccounting.fresh a ((handles payload).map Handle.right)) := by
  obtain ⟨valid',payload,rest,saved,frames,safe',perm,moved,counts⟩ := allocate_preserves valid safe corr done
  have rule := allocation_sound done
  have target : t = {s with
      objects := s.objects ++ [some ⟨schema,payload⟩]
      frames := (.rc schema ⟨a.ledger.nextRight,s.objects.length⟩ :: rest) :: saved} := by
    cases rule with
    | allocate otherFrames schemaLookup =>
      simp only [frames,List.cons.injEq] at otherFrames
      obtain ⟨⟨rfl,rfl⟩,rfl⟩ := otherFrames
      rfl
  subst t
  refine ⟨payload,rest,saved,frames,valid',safe',perm,?_,?_,?_⟩
  · simp [RcHeapAccounting.fresh,RcCopy.fresh,corr.2.1]
  · intro claim member
    rw [allocation_claims] at member
    simp only [List.mem_cons,List.mem_append,List.mem_map] at member
    have oldBelow : ∀ h ∈ allHandles s, h.right ≠ a.ledger.nextRight := by
      intro h hh
      have bound := safe.1.1.below h.right (List.mem_map.mpr ⟨h,corr.1.mem_iff.mpr hh,rfl⟩)
      omega
    rcases member with new | ((remaining | stored) | selected)
    · subst claim
      simp [RcHeapAccounting.fresh,]
    · obtain ⟨h,hh,rfl⟩ := remaining
      have oldRoot : h ∈ (roots s).flatMap handles := by
        simp only [roots,frames,List.flatten_cons,List.cons_append,List.flatMap_cons,
          List.flatMap_append,List.mem_append] at hh ⊢
        exact Or.inr hh
      have oldClaim : (h,none) ∈ HeapSnapshot.claims s :=
        List.mem_append_left _ (List.mem_map.mpr ⟨h,oldRoot,rfl⟩)
      have neq := oldBelow h (HeapSnapshot.claim_member oldClaim)
      have notSelected := remaining_disjoint valid frames hh
      simpa only [RcHeapAccounting.fresh,if_neg neq,if_neg notSelected] using
        corr.2.2.1 (h,none) oldClaim
    · obtain ⟨⟨entry,i⟩,he,inner⟩ := List.mem_flatMap.mp stored
      have oldClaim : claim ∈ HeapSnapshot.claims s :=
        List.mem_append_right _ (List.mem_flatMap.mpr ⟨(entry,i),he,inner⟩)
      have neq := oldBelow claim.1 (HeapSnapshot.claim_member oldClaim)
      cases entry with
      | none => simp at inner
      | some object =>
        obtain ⟨h,hh,eq⟩ := List.mem_map.mp inner
        subst claim
        have oldHost := corr.2.2.1 (h,some i) oldClaim
        have notSelected : h.right ∉ (handles payload).map Handle.right := by
          intro selected
          obtain ⟨k,hk,same⟩ := List.mem_map.mp selected
          have rootClaim : (k,none) ∈ HeapSnapshot.claims s := by
            apply List.mem_append_left
            apply List.mem_map.mpr
            exact ⟨k,List.mem_flatMap.mpr ⟨payload,by simp [roots,frames],hk⟩,rfl⟩
          have rootHost := corr.2.2.1 (k,none) rootClaim
          rw [same] at rootHost
          rw [rootHost] at oldHost
          contradiction
        simpa only [RcHeapAccounting.fresh,if_neg neq,if_neg notSelected] using oldHost
    · obtain ⟨h,hh,rfl⟩ := selected
      exact moved h hh
  · intro i bound
    change i < (s.objects ++ [some (⟨schema,payload⟩ : TypedHeap.Object)]).length at bound
    simp only [List.length_append,List.length_cons,List.length_nil] at bound
    by_cases before : i < s.objects.length
    · have original := corr.2.2.2 i before
      constructor
      · intro object lookup
        rw [List.getElem?_append_left before] at lookup
        rw [counts i before]
        exact original.1 object lookup
      · intro retired
        rw [List.getElem?_append_left before] at retired
        rw [counts i before]
        exact original.2 retired
    · have index : i = s.objects.length := by omega
      subst i
      constructor
      · intro object _
        simp [RcHeapAccounting.fresh,RcCopy.fresh,corr.2.1]
      · intro retired
        simp at retired

theorem checked_allocate_matches (checked : HeapSnapshot.checkAll s l = true)
    (done : allocate s schema l.nextRight = some t) :
    ∃ payload rest saved,
      s.frames = (payload :: rest) :: saved ∧
      Valid t ∧
      RcHeapAccounting.Invariant
        (RcHeapAccounting.fresh (HeapSnapshot.accounting l) ((handles payload).map Handle.right)) ∧
      HeapSnapshot.Matches t
        (RcHeapAccounting.fresh (HeapSnapshot.accounting l) ((handles payload).map Handle.right)) := by
  obtain ⟨valid,safe,corr⟩ := HeapSnapshot.accepted_matches checked
  exact allocate_matches valid safe corr done

end Ownership.HeapAllocation
