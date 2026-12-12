/- Non-owning ordered payload cursors. Cursor selection is not an owning root. -/
import Ownership.HeapSnapshot
namespace Ownership.ReadCursor
open Ownership.PayloadTree Ownership.TypedHeap Ownership.HeapSnapshot Ownership.RcCopy

inductive Path where
  | root
  | first (rest : Path)
  | second (rest : Path)
  | left (rest : Path)
  | right (rest : Path)
  deriving DecidableEq, Repr

def project : Path → Val → Option Val
  | .root,v => some v
  | .first rest,.pair a _ => project rest a
  | .second rest,.pair _ b => project rest b
  | .left rest,.left _ a => project rest a
  | .right rest,.right _ b => project rest b
  | _,_ => none

inductive Projection : Path → Val → Val → Prop where
  | root : Projection .root v v
  | first : Projection path a selected → Projection (.first path) (.pair a b) selected
  | second : Projection path b selected → Projection (.second path) (.pair a b) selected
  | left : Projection path a selected → Projection (.left path) (.left other a) selected
  | right : Projection path b selected → Projection (.right path) (.right other b) selected

theorem sound (done : project path v = some selected) : Projection path v selected := by
  induction path generalizing v with
  | root => cases done; exact .root
  | first rest ih =>
    cases v <;> simp [project] at done
    exact .first (ih done)
  | second rest ih =>
    cases v <;> simp [project] at done
    exact .second (ih done)
  | left rest ih =>
    cases v <;> simp [project] at done
    exact .left (ih done)
  | right rest ih =>
    cases v <;> simp [project] at done
    exact .right (ih done)

theorem typed (projection : Projection path v selected)
    (source : Typed schemas heap v (typeOf v)) : Typed schemas heap selected (typeOf selected) := by
  induction projection with
  | root => exact source
  | first _ ih => cases source with | pair a _ => exact ih a
  | second _ ih => cases source with | pair _ b => exact ih b
  | left _ ih => cases source with | left _ a => exact ih a
  | right _ ih => cases source with | right _ b => exact ih b

theorem handles_subset (projection : Projection path v selected) :
    ∀ h ∈ handles selected, h ∈ handles v := by
  induction projection with
  | root => exact fun _ member => member
  | first _ ih => intro h hh; exact List.mem_append_left _ (ih h hh)
  | second _ ih => intro h hh; exact List.mem_append_right _ (ih h hh)
  | left _ ih | right _ ih => exact ih

/-- The cursor itself carries no new owning right. Its selected child stays
hosted in the parent, even when its shape is an Rc handle. -/
theorem cursor_keeps_host (corr : HeapSnapshot.Matches s a)
    (view : ViewRule s (.rc schema parent) payload)
    (projection : Projection path payload selected) (member : h ∈ handles selected) :
    a.host h.right = some parent.object := by
  cases view with
  | root _ lookup _ =>
    apply corr.2.2.1 (h,some parent.object)
    apply List.mem_append_right
    apply List.mem_flatMap.mpr
    refine ⟨(_,parent.object),List.mk_mem_zipIdx_iff_getElem?.mpr lookup,?_⟩
    exact List.mem_map.mpr ⟨h,handles_subset projection h member,rfl⟩

example : project (.right .root) (.right .copy (.rc 0 ⟨0,0⟩)) = some (.rc 0 ⟨0,0⟩) := by decide
example : project (.left .root) (.right .copy (.rc 0 ⟨0,0⟩)) = none := by decide
example : Ownership.TypedHeap.check {Ownership.TypedHeap.nested with temporary := [.rc 0 ⟨0,0⟩]} = false := by decide

/-- Atomic selected-subtree clone lemma used only at Copy/Rc leaf microsteps
in ReadFrame. It never promotes the selected old rights into roots. -/
theorem clone_cursor (valid : Valid s) (safe : Ownership.RcHeapAccounting.Invariant a)
    (corr : HeapSnapshot.Matches s a) (view : ViewRule s (.rc schema parent) payload)
    (projection : Projection path payload selected)
    (cloneRule : CloneRule selected a.ledger.nextRight cloned k) :
    ∃ result, Ownership.RetainBatch.run (handles selected) a = some (result,handles cloned) ∧
      Valid (addClone s cloned) ∧ Ownership.RcHeapAccounting.Invariant result ∧
      HeapSnapshot.Matches (addClone s cloned) result := by
  have selectedTyped : Typed s.schemas s.objects selected (typeOf selected) := by
    cases view with
    | root _ lookup _ => exact typed projection (valid.2.2.1 _ _ lookup).2.1
  have members : ∀ h ∈ handles selected, h ∈ a.ledger.handles := by
    intro h hh
    cases view with
    | root _ lookup _ =>
      exact corr.1.mem_iff.mpr (payload_handles lookup (handles_subset projection h hh))
  obtain ⟨result,added,run⟩ := Ownership.RetainBatch.run_complete members
  obtain ⟨_,rights,objects⟩ := Ownership.RetainBatch.run_layout run
  have sameRights : added.map Handle.right = (handles cloned).map Handle.right :=
    rights.trans (clone_right_sequence cloneRule).symm
  have sameObjects : added.map Handle.object = (handles cloned).map Handle.object :=
    objects.trans (clone_objects cloneRule)
  have same := Ownership.PayloadRetainBridge.handle_list_ext sameRights sameObjects
  subst added
  have oldBound : ∀ r ∈ (allHandles s).map Handle.right, r < a.ledger.nextRight := by
    intro r member
    obtain ⟨h,hh,rfl⟩ := List.mem_map.mp member
    exact safe.1.1.below _ (List.mem_map.mpr ⟨h,corr.1.mem_iff.mpr hh,rfl⟩)
  refine ⟨result,run,addClone_valid valid cloneRule selectedTyped oldBound,
    Ownership.RetainBatch.run_preserves safe run,?_,?_,?_,?_⟩
  · exact (Ownership.RetainBatch.run_handles run).trans
      ((List.Perm.append_left _ corr.1).trans addClone_handles.symm)
  · exact (Ownership.RetainBatch.run_nextObject run).trans corr.2.1
  · intro claim member
    have origin := claims_addClone.mem_iff.mp member
    simp only [List.mem_append,List.mem_map] at origin
    rcases origin with new | old
    · obtain ⟨h,hh,rfl⟩ := new
      exact Ownership.RetainBatch.run_new_roots run h hh
    · have bound := oldBound claim.1.right
        (List.mem_map.mpr ⟨claim.1,claim_member old,rfl⟩)
      exact (Ownership.RetainBatch.run_old_hosts run bound).trans (corr.2.2.1 claim old)
  · intro i below
    have initial := corr.2.2.2 i below
    have counts := Ownership.RetainBatch.run_counts run i
    constructor
    · intro object lookup
      have positive := initial.1 object lookup
      rw [counts]
      omega
    · intro retired
      have zero := initial.2 retired
      have noPayload := typed_no_retired selectedTyped retired
      simp only [counts,zero,noPayload,Nat.add_zero]

end Ownership.ReadCursor
