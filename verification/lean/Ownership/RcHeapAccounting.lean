/- Object/handle/location accounting, not a typed payload/callback checker.
All stored handles participate in count equality; the schema/value mapping and
permission for a payload read are intentionally separate obligations. -/
import Ownership.RcCopy
namespace Ownership.RcHeapAccounting
open Ownership.RcCopy
/-- The ledger contains every handle, including handles stored in live payloads.
A host is an owning object; `none` denotes an external or callback root. -/
structure State where
  ledger : RcCopy.State
  host : Nat → Option Nat

def Invariant (s : State) : Prop :=
  RcCopy.Invariant s.ledger ∧
  ∀ h ∈ s.ledger.handles, ∀ p, s.host h.right = some p →
    h.object < p ∧ p < s.ledger.nextObject ∧ 0 < s.ledger.counts p

def fresh (s : State) (selected : List Nat) : State :=
  ⟨RcCopy.fresh s.ledger, fun r =>
    if r = s.ledger.nextRight then none
    else if r ∈ selected then some s.ledger.nextObject else s.host r⟩

theorem fresh_preserves (hi : Invariant s)
    (_selectedRoots : ∀ h ∈ s.ledger.handles, h.right ∈ selected → s.host h.right = none) :
    Invariant (fresh s selected) := by
  obtain ⟨safe,hosts⟩ := hi
  refine ⟨RcCopy.fresh_preserves safe,?_⟩
  intro h hh p hp
  simp only [fresh,RcCopy.fresh,List.mem_cons] at hh
  rcases hh with rfl | hh
  · simp [fresh] at hp
  · have bound := safe.2.2.1 h hh
    by_cases hn : h.right = s.ledger.nextRight
    · simp [fresh,hn] at hp
    · by_cases chosen : h.right ∈ selected
      · have eq : p = s.ledger.nextObject := by simpa [fresh,hn,chosen] using hp.symm
        subst p
        exact ⟨bound,by simp [fresh,RcCopy.fresh],by simp [fresh,RcCopy.fresh]⟩
      · have old : s.host h.right = some p := by simpa [fresh,hn,chosen] using hp
        obtain ⟨below,pbound,pos⟩ := hosts h hh p old
        refine ⟨below,by simp only [fresh,RcCopy.fresh]; omega,?_⟩
        have ne : p ≠ s.ledger.nextObject := by omega
        simpa [fresh,RcCopy.fresh,ne] using pos

/-- Cloning a payload's child keeps its stored right and creates a root right.
The caller must separately establish the typed read/callback contract. -/
def share (s : State) (h : Handle) (hs : List Handle) : State :=
  ⟨RcCopy.share h hs s.ledger, fun r => if r = s.ledger.nextRight then none else s.host r⟩

theorem share_preserves (hi : Invariant s) (old : s.ledger.handles = h :: hs) :
    Invariant (share s h hs) := by
  obtain ⟨safe,hosts⟩ := hi
  refine ⟨RcCopy.share_preserves old safe,?_⟩
  intro k hk p hp
  simp only [share,RcCopy.share,List.mem_cons] at hk
  rcases hk with rfl | hk
  · simp [share] at hp
  · have root : k ∈ s.ledger.handles := by simpa [old] using hk
    by_cases hn : k.right = s.ledger.nextRight
    · simp [share,hn] at hp
    · have oldHost : s.host k.right = some p := by simpa [share,hn] using hp
      obtain ⟨below,bound,pos⟩ := hosts k root p oldHost
      refine ⟨below,bound,?_⟩
      simp only [share,RcCopy.share]
      split <;> omega

/-- Releasing the final root exposes stored children as callback roots, without
retiring or copying any of their rights. Each child is subsequently released. -/
def release (s : State) (h : Handle) (hs : List Handle) : State :=
  ⟨RcCopy.release h hs s.ledger, fun r =>
    if s.ledger.counts h.object = 1 && s.host r == some h.object then none else s.host r⟩

theorem release_preserves (hi : Invariant s) (old : s.ledger.handles = h :: hs)
    (_root : s.host h.right = none) : Invariant (release s h hs) := by
  obtain ⟨safe,hosts⟩ := hi
  refine ⟨RcCopy.release_preserves old safe,?_⟩
  intro k hk p hp
  have member : k ∈ s.ledger.handles := by simp only [release,RcCopy.release] at hk; simp [old,hk]
  by_cases last : s.ledger.counts h.object = 1
  · by_cases hosted : s.host k.right = some h.object
    · simp [release,last,hosted] at hp
    · have oldHost : s.host k.right = some p := by simpa [release,last,hosted] using hp
      obtain ⟨below,bound,pos⟩ := hosts k member p oldHost
      have ne : p ≠ h.object := by intro e; subst p; contradiction
      exact ⟨below,bound,by simpa [release,RcCopy.release,ne] using pos⟩
  · have oldHost : s.host k.right = some p := by simpa [release,last] using hp
    obtain ⟨below,bound,pos⟩ := hosts k member p oldHost
    refine ⟨below,bound,?_⟩
    by_cases he : p = h.object
    · subst p
      have positive := RcCopy.head_positive old safe.2.1
      simp only [release,RcCopy.release,ite_true]
      omega
    · simpa [release,RcCopy.release,he] using pos

inductive Reachable (s : State) : Nat → Prop where
  | root : h ∈ s.ledger.handles → s.host h.right = none → Reachable s h.object
  | child : h ∈ s.ledger.handles → s.host h.right = some p → Reachable s p → Reachable s h.object

theorem count_witness {hs : List Handle} (positive : 0 < count o hs) :
    ∃ h ∈ hs, h.object = o := by
  induction hs with
  | nil => simp [count] at positive
  | cons h hs ih =>
    by_cases eq : h.object = o
    · exact ⟨h,by simp,eq⟩
    · obtain ⟨k,hk,he⟩ := ih (by simpa [count,eq] using positive)
      exact ⟨k,by simp [hk],he⟩

theorem live_reachable (hi : Invariant s) :
    ∀ o, 0 < s.ledger.counts o → Reachable s o := by
  obtain ⟨safe,hosts⟩ := hi
  have ranked : ∀ n, ∀ o, s.ledger.nextObject - o ≤ n →
      0 < s.ledger.counts o → Reachable s o := by
    intro n
    induction n with
    | zero =>
      intro o dist pos
      have bound : s.ledger.nextObject ≤ o := by omega
      have zero := RcCopy.count_zero safe.2.2.1 bound
      have exactCount := safe.2.1 o
      omega
    | succ n ih =>
      intro o dist pos
      obtain ⟨h,hh,eq⟩ := count_witness (by rw [← safe.2.1]; exact pos)
      subst o
      cases hp : s.host h.right with
      | none => exact .root hh hp
      | some p =>
        obtain ⟨below,bound,positive⟩ := hosts h hh p hp
        exact .child hh hp (ih p (by omega) positive)
  intro o pos
  exact ranked s.ledger.nextObject o (by omega) pos

/-- Every positive-count object reaches a root, so an entirely rootless
finite heap cannot contain a live object. Callback work counts as roots. -/
theorem no_unrooted_heap (hi : Invariant s)
    (noRoots : ∀ h ∈ s.ledger.handles, (s.host h.right).isSome = true) :
    ∀ o, o < s.ledger.nextObject → o ∈ s.ledger.deadObjects := by
  have noReachable : ∀ o, Reachable s o → False := by
    intro o reached
    induction reached with
    | root member host =>
      have root := noRoots _ member
      simp [host] at root
    | child _ _ _ ih => exact ih
  intro o bound
  rcases hi.1.2.2.2.2.2 o bound with live | dead
  · exact False.elim (noReachable o (live_reachable hi o live))
  · exact dead

/-- A release microstep strictly decreases all remaining rights, including
those still inside payloads. Exposing children never creates new rights. -/
theorem release_decreases (old : s.ledger.handles = h :: hs) :
    (release s h hs).ledger.handles.length < s.ledger.handles.length := by
  simp [release,RcCopy.release,old]
inductive Step : State → State → Prop where
  | fresh : (∀ h ∈ s.ledger.handles, h.right ∈ selected → s.host h.right = none) →
      Step s (fresh s selected)
  | shareRoot : s.ledger.handles = h :: hs → s.host h.right = none →
      Step s (share s h hs)
  | retainStoredRight : s.ledger.handles = h :: hs → s.host h.right = some parent →
      Step s (share s h hs)
  | release : s.ledger.handles = h :: hs → s.host h.right = none →
      Step s (release s h hs)

theorem step_preserves (h : Step s t) (hi : Invariant s) : Invariant t := by
  cases h with
  | fresh roots => exact fresh_preserves hi roots
  | shareRoot old _ => exact share_preserves hi old
  | retainStoredRight old _ => exact share_preserves hi old
  | release old root => exact release_preserves hi old root

def initial : State := ⟨RcCopy.initial,fun _ => none⟩
theorem initial_safe : Invariant initial := by
  exact ⟨RcCopy.initial_safe,by simp [initial,RcCopy.initial]⟩
inductive Prefix : State → State → Prop where
  | refl : Prefix s s
  | next : Prefix s t → Step t u → Prefix s u

theorem finite_prefix_safety (h : Prefix s t) (hi : Invariant s) : Invariant t := by
  induction h with
  | refl => exact hi
  | next _ step ih => exact step_preserves step ih

theorem prefix_count_accounting (h : Prefix initial t) :
    (∀ o, t.ledger.counts o = count o t.ledger.handles) ∧
    (∀ o, 0 < t.ledger.counts o → Reachable t o) := by
  have safe := finite_prefix_safety h initial_safe
  exact ⟨safe.1.2.1,live_reachable safe⟩

/-- No callback work roots may be hidden when applying this zero-root result.
Normal returned values require a separate root-to-value correspondence. -/
theorem zero_root_completion (h : Prefix initial t)
    (noRoots : ∀ k ∈ t.ledger.handles, (t.host k.right).isSome = true) :
    ∀ o, o < t.ledger.nextObject → o ∈ t.ledger.deadObjects :=
  no_unrooted_heap (finite_prefix_safety h initial_safe) noRoots

/-- One child root is transferred into a newly allocated parent payload. -/
def parentChild : State := fresh (fresh initial []) [0]
example : Invariant parentChild := by
  apply fresh_preserves
  · apply fresh_preserves initial_safe
    simp
  · intro h hh selected
    simp [fresh,initial] at *
example : parentChild.ledger.counts 0 = 1 := by decide
example : parentChild.host 0 = some 1 := by decide
example : parentChild.host 1 = none := by decide
/-- Final parent release exposes, rather than retires, the child right. -/
def exposedChild : State := release parentChild ⟨1,1⟩ [⟨0,0⟩]
example : exposedChild.host 0 = none := by decide
example : exposedChild.ledger.counts 0 = 1 := by decide
example : exposedChild.ledger.counts 1 = 0 := by decide
/-- Accounting transitions witness the parent/child example without assuming
its final invariant. The child retains its count while stored in the parent. -/
theorem parent_child_prefix : Prefix initial parentChild := by
  apply Prefix.next (Prefix.next .refl (.fresh (selected := []) (by simp)))
  apply Step.fresh
  intro h hh selected
  simp [fresh,initial] at *

theorem exposed_child_prefix : Prefix initial exposedChild := by
  apply Prefix.next parent_child_prefix
  apply Step.release
  · rfl
  · rfl

theorem stored_child_stays_live :
    parentChild.ledger.counts 0 = 1 ∧ parentChild.host 0 = some 1 ∧
    Reachable parentChild 0 := by
  refine ⟨by decide,by decide,?_⟩
  apply live_reachable (finite_prefix_safety parent_child_prefix initial_safe)
  decide

def finished : State := release exposedChild ⟨0,0⟩ []
theorem finished_prefix : Prefix initial finished := by
  apply Prefix.next exposed_child_prefix
  apply Step.release
  · rfl
  · rfl
example : Invariant finished := finite_prefix_safety finished_prefix initial_safe
example : finished.ledger.deadObjects = [0,1] := by decide
example : finished.ledger.handles = [] := by decide
/-- A proposed self-host edge violates the strict heap rank, regardless of a
positive stored count. Count equality alone does not establish acyclicity. -/
theorem no_self_host (hi : Invariant s) (hh : h ∈ s.ledger.handles) :
    s.host h.right ≠ some h.object := by
  intro hs
  have below := (hi.2 h hh h.object hs).1
  omega
/-- A finite nonempty acyclic ledger always has an external/callback root.
This is accounting progress; it does not establish a typed callback body. -/
theorem root_exists (hi : Invariant s) (nonempty : s.ledger.handles ≠ []) :
    ∃ h ∈ s.ledger.handles, s.host h.right = none := by
  classical
  by_cases roots : ∃ h ∈ s.ledger.handles, s.host h.right = none
  · exact roots
  apply False.elim
  have allHosted : ∀ h ∈ s.ledger.handles, (s.host h.right).isSome = true := by
    intro h hh
    cases he : s.host h.right with
    | none => exact False.elim (roots ⟨h,hh,he⟩)
    | some p => rfl
  have dead := no_unrooted_heap hi allHosted
  cases he : s.ledger.handles with
  | nil => contradiction
  | cons h hs =>
    have hh : h ∈ s.ledger.handles := by simp [he]
    have bound := hi.1.2.2.1 h hh
    have isDead := dead h.object bound
    have zero := (hi.1.2.2.2.2.1 h.object isDead).2
    have pos := RcCopy.head_positive he hi.1.2.1
    omega

/-- Registry order is not payload field order. Moving a selected root to the
head preserves exact counts and the identity/location partition. -/
theorem count_perm (perm : List.Perm hs ks) (o : Nat) : count o hs = count o ks := by
  induction perm with
  | nil => rfl
  | cons h _ ih => simp [count,ih]
  | swap a b hs => simp [count,Nat.add_left_comm]
  | trans _ _ ih₁ ih₂ => exact ih₁.trans ih₂

def reorder (s : State) (handles : List Handle) : State :=
  {s with ledger := {s.ledger with handles := handles}}

theorem reorder_preserves (hi : Invariant s) (perm : List.Perm s.ledger.handles hs) :
    Invariant (reorder s hs) := by
  obtain ⟨⟨safe,counts,bound,unique,dead,complete⟩,hosts⟩ := hi
  refine ⟨⟨?_,?_,?_,unique,dead,complete⟩,?_⟩
  · exact Ownership.safe_perm safe (perm.map Handle.right)
  · intro o
    exact (counts o).trans (count_perm perm o)
  · intro h hh
    exact bound h (perm.mem_iff.mpr hh)
  · intro h hh p hp
    exact hosts h (perm.mem_iff.mpr hh) p hp

/-- A root selection is an explicit permutation, never a duplication of the
root or a destructive reordering of payload field values. -/
inductive DropStep : State → State → Prop where
  | root : List.Perm s.ledger.handles (h :: hs) → s.host h.right = none →
      DropStep s (release (reorder s (h :: hs)) h hs)

theorem drop_step_preserves (hi : Invariant s) (step : DropStep s t) : Invariant t := by
  cases step with
  | root perm root => exact release_preserves (reorder_preserves hi perm) rfl root

theorem drop_step_decreases (step : DropStep s t) : t.ledger.handles.length < s.ledger.handles.length := by
  cases step with
  | root perm _ =>
    have len := perm.length_eq
    simp only [release,RcCopy.release,List.length_cons] at *
    omega

theorem drop_progress (hi : Invariant s) : s.ledger.handles = [] ∨ ∃ t, DropStep s t := by
  by_cases empty : s.ledger.handles = []
  · exact .inl empty
  · obtain ⟨h,hh,root⟩ := root_exists hi empty
    obtain ⟨before,after,eq⟩ := List.mem_iff_append.mp hh
    have perm : List.Perm s.ledger.handles (h :: (before ++ after)) := by
      rw [eq]
      exact List.perm_middle
    exact .inr ⟨_,.root perm root⟩
inductive DropExecution : State → State → Prop where
  | refl : DropExecution s s
  | next : DropStep s t → DropExecution t u → DropExecution s u

/-- Disposing all roots with these accounting microsteps terminates without a
fixed recursion-depth limit. This is not a theorem about native callback code. -/
theorem disposal_terminates (hi : Invariant s) :
    ∃ t, DropExecution s t ∧ Invariant t ∧ t.ledger.handles = [] := by
  have go : ∀ n, ∀ s : State, s.ledger.handles.length = n → Invariant s →
      ∃ t, DropExecution s t ∧ Invariant t ∧ t.ledger.handles = [] := by
    intro n
    induction n using Nat.strongRecOn with
    | ind n ih =>
      intro s len safe
      rcases drop_progress safe with empty | ⟨u,step⟩
      · exact ⟨s,.refl,safe,empty⟩
      · have decrease : u.ledger.handles.length < n := by
          rw [← len]
          exact drop_step_decreases step
        obtain ⟨t,rest,safe',empty⟩ := ih _ decrease u rfl (drop_step_preserves safe step)
        exact ⟨t,.next step rest,safe',empty⟩
  exact go _ s rfl hi

theorem disposal_retires_all (hi : Invariant s) :
    ∃ t, DropExecution s t ∧ Invariant t ∧ t.ledger.handles = [] ∧
      ∀ o, o < t.ledger.nextObject → o ∈ t.ledger.deadObjects := by
  obtain ⟨t,steps,safe,empty⟩ := disposal_terminates hi
  exact ⟨t,steps,safe,empty,no_unrooted_heap safe (by simp [empty])⟩
end Ownership.RcHeapAccounting
