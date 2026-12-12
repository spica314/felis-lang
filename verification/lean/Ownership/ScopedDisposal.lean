/- Permission-scoped accounting disposal. A callback may release its pending
rights; caller/saved-frame roots are savedRoots. This is not native callback CFG
verification. Typed payload/schema checks are provided by HeapSnapshot. -/
import Ownership.PayloadCallbacks
namespace Ownership.ScopedDisposal
open Ownership.RcCopy Ownership.RcHeapAccounting

/-- `pending` is the current drop callback's exact ownership domain. A release
may expose a zero-count parent's children into that domain. Other root rights
are savedRoots; a stored child never becomes pending just from being live. -/
structure State where
  heap : RcHeapAccounting.State
  pending : List Handle
  savedRoots : List Handle

/-- Registry order is independent of operand/field order. Every root belongs
to precisely one callback or caller domain; hosted rights belong to neither. -/
def Scoped (s : State) : Prop :=
  RcHeapAccounting.Invariant s.heap ∧
  s.pending.Nodup ∧ s.savedRoots.Nodup ∧
  (∀ h ∈ s.pending, h ∉ s.savedRoots) ∧
  (∀ h ∈ s.pending ++ s.savedRoots,
    h ∈ s.heap.ledger.handles ∧ s.heap.host h.right = none) ∧
  (∀ h ∈ s.heap.ledger.handles, s.heap.host h.right = none → h ∈ s.pending ++ s.savedRoots)

/-- The newly exposed list is exactly the parent's stored child rights. -/
def children (s : RcHeapAccounting.State) (parent : Nat) : List Handle :=
  s.ledger.handles.filter (fun h => s.host h.right == some parent)

def exposed (s : RcHeapAccounting.State) (h : Handle) : List Handle :=
  if s.ledger.counts h.object = 1 then children s h.object else []

inductive Step : State → State → Prop where
  | release : s.pending = h :: rest →
      List.Perm s.heap.ledger.handles (h :: hs) → s.heap.host h.right = none →
      Step s ⟨RcHeapAccounting.release (reorder s.heap (h :: hs)) h hs,
        exposed s.heap h ++ rest,s.savedRoots⟩

/-- A callback step never removes, replaces or reorders savedRoots caller roots. -/
theorem savedRoots_unchanged (step : Step s t) : t.savedRoots = s.savedRoots := by
  cases step
  rfl

theorem pending_operand (step : Step s t) :
    ∃ h rest, s.pending = h :: rest ∧ s.heap.host h.right = none := by
  cases step with
  | release stack _ root => exact ⟨_,_,stack,root⟩

theorem step_heap_safe (safe : RcHeapAccounting.Invariant s.heap) (step : Step s t) :
    RcHeapAccounting.Invariant t.heap := by
  cases step with
  | release _ perm root =>
    exact RcHeapAccounting.release_preserves (reorder_preserves safe perm) rfl root

theorem step_decreases (step : Step s t) : t.heap.ledger.handles.length < s.heap.ledger.handles.length := by
  cases step with
  | release _ perm _ =>
    have length := perm.length_eq
    simp only [RcHeapAccounting.release,RcCopy.release,List.length_cons] at *
    omega

/-- Membership of an unchanged right also preserves its host through reordering
and a release, unless that parent is being retired and exposing the right. -/
theorem old_root_stays_root {s : RcHeapAccounting.State} {k : Handle} (root : s.host k.right = none) :
    (RcHeapAccounting.release (reorder s handles) h hs).host k.right = none := by
  simp [RcHeapAccounting.release,reorder,root]

theorem right_unique (safe : RcHeapAccounting.Invariant s)
    (hmember : h ∈ s.ledger.handles) (kmember : k ∈ s.ledger.handles)
    (same : h.right = k.right) : h = k := by
  have go : ∀ hs : List Handle, (hs.map Handle.right).Nodup →
      ∀ h ∈ hs, ∀ k ∈ hs, h.right = k.right → h = k := by
    intro hs
    induction hs with
    | nil => simp
    | cons a rest ih =>
      intro unique h hh k hk eq
      have facts := List.nodup_cons.mp unique
      simp only [List.mem_cons] at hh hk
      rcases hh with rfl | hh
      · rcases hk with rfl | hk
        · rfl
        · exact False.elim (facts.1 (List.mem_map.mpr ⟨k,hk,eq.symm⟩))
      · rcases hk with rfl | hk
        · exact False.elim (facts.1 (List.mem_map.mpr ⟨h,hh,eq⟩))
        · exact ih facts.2 h hh k hk eq
  exact go _ safe.1.1.unique h hmember k kmember same

/-- Protected caller rights cannot be the released callback operand. -/
theorem savedRoots_not_operand (scopeSafe : Scoped s) (step : Step s t) :
    ∃ h hs, List.Perm s.heap.ledger.handles (h :: hs) ∧
      (∀ k ∈ s.savedRoots, k ∈ hs) := by
  cases step with
  | release pending perm root =>
    refine ⟨_,_,perm,?_⟩
    intro k member
    have old := (scopeSafe.2.2.2.2.1 k (List.mem_append_right _ member)).1
    have new := perm.mem_iff.mp old
    simp only [List.mem_cons] at new
    rcases new with same | tail
    · subst k
      exact False.elim ((scopeSafe.2.2.2.1 _ (by simp [pending])) member)
    · exact tail

/-- Every stored child is disjoint from the pending/savedRoots roots. -/
theorem child_not_root (scopeSafe : Scoped s)
    (stored : h ∈ children s.heap parent) : h ∉ s.pending ++ s.savedRoots := by
  simp only [children,List.mem_filter,beq_iff_eq] at stored
  intro member
  have root := (scopeSafe.2.2.2.2.1 h member).2
  rw [stored.2] at root
  contradiction

/-- Newly exposed rights preserve their identity and count; they are moved,
never cloned or retired by the act of exposing a payload. -/
theorem exposed_rights {s : RcHeapAccounting.State}
    (perm : s.ledger.handles.Perm (h :: hs)) (root : s.host h.right = none)
    (member : k ∈ exposed s h) :
    k ∈ (RcHeapAccounting.release (reorder s (h :: hs)) h hs).ledger.handles ∧
    (RcHeapAccounting.release (reorder s (h :: hs)) h hs).host k.right = none := by
  unfold exposed at member
  split at member
  next last =>
    simp only [children,List.mem_filter,beq_iff_eq] at member
    have different : k ≠ h := by
      intro same
      subst k
      rw [root] at member
      simp at member
    have inTail : k ∈ hs := by
      have old := perm.mem_iff.mp member.1
      simp only [List.mem_cons] at old
      exact old.resolve_left different
    exact ⟨inTail,by simp [RcHeapAccounting.release,reorder,last,member.2]⟩
  next => simp at member

inductive Execution : State → State → Prop where
  | refl : Execution s s
  | next : Step s t → Execution t u → Execution s u

theorem execution_heap_safe (execution : Execution s t) (safe : RcHeapAccounting.Invariant s.heap) :
    RcHeapAccounting.Invariant t.heap := by
  induction execution with
  | refl => exact safe
  | next step _ ih => exact ih (step_heap_safe safe step)

theorem execution_protects (execution : Execution s t) : t.savedRoots = s.savedRoots := by
  induction execution with
  | refl => rfl
  | next step _ ih => exact ih.trans (savedRoots_unchanged step)

/-- A new callback root is either an old root or a child of the just-retired
object. No other live payload can be raided by the callback. -/
theorem release_root_origin {s : RcHeapAccounting.State} {k : Handle}
    (newRoot : (RcHeapAccounting.release (reorder s handles) h hs).host k.right = none) :
    s.host k.right = none ∨
      s.ledger.counts h.object = 1 ∧ s.host k.right = some h.object := by
  by_cases root : s.host k.right = none
  · exact .inl root
  · apply Or.inr
    by_cases last : s.ledger.counts h.object = 1
    · by_cases child : s.host k.right = some h.object
      · exact ⟨last,child⟩
      · simp [RcHeapAccounting.release,reorder,last,child] at newRoot
        contradiction
    · simp [RcHeapAccounting.release,reorder,last] at newRoot
      contradiction

theorem step_scoped (scopeSafe : Scoped s) (step : Step s t) : Scoped t := by
  have safe := scopeSafe.1
  have handleUnique : s.heap.ledger.handles.Nodup :=
    List.Pairwise.of_map Handle.right (fun _ _ ne eq => ne (congrArg Handle.right eq)) safe.1.1.unique
  cases step with
  | release pending perm root =>
    rename_i h rest hs
    have allUnique : (h :: hs).Nodup := perm.nodup_iff.mp handleUnique
    have tailUnique := List.nodup_cons.mp allUnique
    have pendingUnique : (h :: rest).Nodup := by simpa [pending] using scopeSafe.2.1
    have restUnique := (List.nodup_cons.mp pendingUnique).2
    have exposedUnique : (exposed s.heap h).Nodup := by
      unfold exposed
      split
      · exact List.Pairwise.filter _ handleUnique
      · simp
    have disjoint : ∀ k ∈ exposed s.heap h, k ∉ s.pending ++ s.savedRoots := by
      intro k member
      unfold exposed at member
      split at member
      · exact child_not_root scopeSafe member
      · simp at member
    have oldTail : ∀ k ∈ rest ++ s.savedRoots,
        k ∈ hs ∧ s.heap.host k.right = none := by
      intro k member
      have oldMember : k ∈ s.pending ++ s.savedRoots := by
        simpa [pending,List.mem_append,List.mem_cons,or_assoc] using
          (Or.inr member : k = h ∨ k ∈ rest ++ s.savedRoots)
      obtain ⟨old,host⟩ := scopeSafe.2.2.2.2.1 k oldMember
      have different : k ≠ h := by
        intro same
        subst k
        simp only [List.mem_append] at member
        rcases member with inRest | inSaved
        · exact (List.nodup_cons.mp pendingUnique).1 inRest
        · exact (scopeSafe.2.2.2.1 _ (by simp [pending])) inSaved
      have new := perm.mem_iff.mp old
      simp only [List.mem_cons] at new
      exact ⟨new.resolve_left different,host⟩
    refine ⟨step_heap_safe safe (.release pending perm root),?_,scopeSafe.2.2.1,?_,?_,?_⟩
    · apply List.nodup_append.mpr
      refine ⟨exposedUnique,restUnique,?_⟩
      intro a ha b hb same
      subst b
      exact disjoint a ha (by simp [pending,hb])
    · intro k member inSaved
      simp only [List.mem_append] at member
      rcases member with new | old
      · exact disjoint k new (List.mem_append_right _ inSaved)
      · exact (scopeSafe.2.2.2.1 k (by simp [pending,old])) inSaved
    · intro k member
      simp only [List.mem_append] at member
      rcases member with (new | old) | saved
      · exact exposed_rights perm root new
      · obtain ⟨tail,oldRoot⟩ := oldTail k (List.mem_append_left _ old)
        exact ⟨tail,old_root_stays_root oldRoot⟩
      · obtain ⟨tail,oldRoot⟩ := oldTail k (List.mem_append_right _ saved)
        exact ⟨tail,old_root_stays_root oldRoot⟩
    · intro k member newRoot
      change k ∈ hs at member
      have oldMember : k ∈ s.heap.ledger.handles := perm.mem_iff.mpr (by simp [member])
      have origin := release_root_origin newRoot
      rcases origin with oldRoot | ⟨last,child⟩
      · have old := scopeSafe.2.2.2.2.2 k oldMember oldRoot
        simp only [pending,List.mem_append,List.mem_cons] at old
        rcases old with (same | tail) | saved
        · subst k
          exact False.elim (tailUnique.1 member)
        · exact List.mem_append_left _ (List.mem_append_right _ tail)
        · exact List.mem_append_right _ saved
      · have childMember : k ∈ exposed s.heap h := by
          simp [exposed,last,children,oldMember,child]
        exact List.mem_append_left _ (List.mem_append_left _ childMember)

/-- Scope, exact counts, and all caller roots are preserved for every finite
execution, including any number of callback microsteps. -/
theorem execution_scoped (execution : Execution s t) (scopeSafe : Scoped s) : Scoped t := by
  induction execution with
  | refl => exact scopeSafe
  | next step _ ih => exact ih (step_scoped scopeSafe step)

theorem progress (scopeSafe : Scoped s) : s.pending = [] ∨ ∃ t, Step s t := by
  cases pending : s.pending with
  | nil => exact .inl rfl
  | cons h rest =>
    have facts := scopeSafe.2.2.2.2.1 h (by simp [pending])
    obtain ⟨before,after,eq⟩ := List.mem_iff_append.mp facts.1
    have perm : s.heap.ledger.handles.Perm (h :: (before ++ after)) := by
      rw [eq]
      exact List.perm_middle
    exact .inr ⟨_,.release pending perm facts.2⟩

/-- This scoped disposal terminates by all remaining handle rights. Each step
releases one right; exposing children moves existing rights, so it adds no fuel
or hidden fixed-depth limit. Caller roots need not be disposed. -/
theorem terminates (scopeSafe : Scoped s) :
    ∃ t, Execution s t ∧ Scoped t ∧ t.pending = [] ∧ t.savedRoots = s.savedRoots := by
  have go : ∀ n, ∀ s : State, s.heap.ledger.handles.length = n → Scoped s →
      ∃ t, Execution s t ∧ Scoped t ∧ t.pending = [] ∧ t.savedRoots = s.savedRoots := by
    intro n
    induction n using Nat.strongRecOn with
    | ind n ih =>
      intro s len scopeSafe
      rcases progress scopeSafe with empty | ⟨t,step⟩
      · exact ⟨s,.refl,scopeSafe,empty,rfl⟩
      · have smaller : t.heap.ledger.handles.length < n := by
          rw [← len]
          exact step_decreases step
        obtain ⟨u,rest,scopeSafe',empty,saved⟩ := ih _ smaller t rfl (step_scoped scopeSafe step)
        exact ⟨u,.next step rest,scopeSafe',empty,saved.trans (savedRoots_unchanged step)⟩
  exact go _ s rfl scopeSafe

/-- At callback completion, every external root is a protected caller/result
right. The heap reachability theorem therefore cannot hide unrelated roots. -/
theorem completion_roots (scopeSafe : Scoped s) (done : s.pending = [])
    (member : h ∈ s.heap.ledger.handles) (root : s.heap.host h.right = none) :
    h ∈ s.savedRoots := by
  simpa [done] using scopeSafe.2.2.2.2.2 h member root


/-- Explicit finite scope check. Complete root partition and protected-root
separation are checked; callers do not supply a `Scoped` proof. -/
def checkScope (l : HeapSnapshot.Ledger) (pending saved : List Handle) : Bool :=
  HeapSnapshot.check l && decide pending.Nodup && decide saved.Nodup &&
  pending.all (fun h => !(saved.contains h)) &&
  (pending ++ saved).all (fun h => l.handles.contains h &&
    ((HeapSnapshot.accounting l).host h.right == none)) &&
  l.handles.all (fun h => if (HeapSnapshot.accounting l).host h.right == none then
    (pending ++ saved).contains h else true)

theorem checkScope_sound (checked : checkScope l pending saved = true) :
    Scoped ⟨HeapSnapshot.accounting l,pending,saved⟩ := by
  simp only [checkScope,Bool.and_eq_true,decide_eq_true_eq,List.all_eq_true,
    Bool.not_eq_true',List.contains_iff,beq_iff_eq] at checked
  obtain ⟨⟨⟨⟨⟨safe,pu⟩,su⟩,sep⟩,roots⟩,complete⟩ := checked
  refine ⟨HeapSnapshot.checker_sound safe,pu,su,?_,roots,?_⟩
  · intro h hh member
    have no := sep h hh
    have yes : saved.contains h = true := List.contains_iff.mpr member
    rw [no] at yes
    contradiction
  · intro h member root
    change (HeapSnapshot.accounting l).host h.right = none at root
    have found := complete h member
    simpa [root] using found

/-- Acceptance of the full schema/location ledger and scope checks yields a
terminating callback accounting execution protecting all other callers. This
still leaves native callback/typed-CFG translation as a separate obligation. -/
theorem accepted_disposal (checked : HeapSnapshot.checkAll typed l = true)
    (scopeChecked : checkScope l pending saved = true) :
    TypedHeap.Valid typed ∧ HeapSnapshot.Corresponds typed l ∧
    ∃ t, Execution ⟨HeapSnapshot.accounting l,pending,saved⟩ t ∧
      Scoped t ∧ t.pending = [] ∧ t.savedRoots = saved := by
  have facts := HeapSnapshot.accepted checked
  exact ⟨facts.1,facts.2.2,terminates (checkScope_sound scopeChecked)⟩

/-- A final parent release moves the stored child into its callback domain;
completing it cannot consume an unrelated caller handle. -/
def exampleLedger : HeapSnapshot.Ledger :=
  ⟨[⟨2,2⟩,⟨1,1⟩,⟨0,0⟩],[],3,[1,1,1],[],[some 1,none,none]⟩

example : checkScope exampleLedger [⟨1,1⟩] [⟨2,2⟩] = true := by decide
example : checkScope exampleLedger [⟨0,0⟩] [⟨1,1⟩,⟨2,2⟩] = false := by decide
example : checkScope exampleLedger [⟨1,1⟩,⟨2,2⟩] [⟨2,2⟩] = false := by decide
example : checkScope exampleLedger [⟨1,1⟩] [] = false := by decide

end Ownership.ScopedDisposal
