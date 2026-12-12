import Ownership.RcHeapAccounting
namespace Ownership.PayloadTree
open Ownership.RcCopy
inductive Ty where
  | copy | opaque | rc (schema : Nat)
  | pair (a b : Ty) | sum (a b : Ty)
  deriving DecidableEq, Repr
inductive Val where
  | copy | opaque (right : Nat) | rc (schema : Nat) (handle : Handle)
  | pair (a b : Val) | left (other : Ty) (value : Val) | right (other : Ty) (value : Val)
  deriving DecidableEq, Repr

def typeOf : Val → Ty
  | .copy => .copy
  | .opaque _ => .opaque
  | .rc schema _ => .rc schema
  | .pair a b => .pair (typeOf a) (typeOf b)
  | .left other a => .sum (typeOf a) other
  | .right other b => .sum other (typeOf b)

def cloneable : Ty → Bool
  | .copy | .rc _ => true
  | .opaque => false
  | .pair a b | .sum a b => cloneable a && cloneable b

def handles : Val → List Handle
  | .copy | .opaque _ => []
  | .rc _ h => [h]
  | .pair a b => handles a ++ handles b
  | .left _ a | .right _ a => handles a

def opaqueRights : Val → List Nat
  | .copy | .rc _ _ => []
  | .opaque n => [n]
  | .pair a b => opaqueRights a ++ opaqueRights b
  | .left _ a | .right _ a => opaqueRights a

/-- This constructs the typed clone tree and the exact new Rc rights to be
retained. It does not perform retentions or prove callback permissions. -/
def clone (v : Val) (next : Nat) : Option (Val × Nat)
  := match v with
  | .copy => some (.copy,next)
  | .opaque _ => none
  | .rc schema h => some (.rc schema ⟨next,h.object⟩,next+1)
  | .pair a b => do
    let (a,n) ← clone a next
    let (b,n) ← clone b n
    return (.pair a b,n)
  | .left other a => do
    if !cloneable other then none else do
      let (a,n) ← clone a next
      return (.left other a,n)
  | .right other b => do
    if !cloneable other then none else do
      let (b,n) ← clone b next
      return (.right other b,n)

inductive CloneRule : Val → Nat → Val → Nat → Prop where
  | copy : CloneRule .copy n .copy n
  | rc : CloneRule (.rc schema h) n (.rc schema ⟨n,h.object⟩) (n+1)
  | pair : CloneRule a n a' m → CloneRule b m b' k →
      CloneRule (.pair a b) n (.pair a' b') k
  | left : cloneable other = true → CloneRule a n a' k →
      CloneRule (.left other a) n (.left other a') k
  | right : cloneable other = true → CloneRule b n b' k →
      CloneRule (.right other b) n (.right other b') k

theorem clone_sound (h : clone v n = some (w,k)) : CloneRule v n w k := by
  induction v generalizing n w k with
  | copy => cases h; exact .copy
  | «opaque» => simp [clone] at h
  | rc schema handle => cases h; exact .rc
  | pair a b iha ihb =>
    cases ha : clone a n with
    | none => simp [clone,ha] at h
    | some value =>
      obtain ⟨a',m⟩ := value
      cases hb : clone b m with
      | none => simp [clone,ha,hb] at h
      | some value =>
        obtain ⟨b',last⟩ := value
        simp [clone,ha,hb] at h
        obtain ⟨rfl,rfl⟩ := h
        exact .pair (iha ha) (ihb hb)
  | left other a ih =>
    cases hc : cloneable other with
    | false => simp [clone,hc] at h
    | true =>
      cases ha : clone a n with
      | none => simp [clone,hc,ha] at h
      | some value =>
        obtain ⟨a',last⟩ := value
        simp [clone,hc,ha] at h
        obtain ⟨rfl,rfl⟩ := h
        exact .left hc (ih ha)
  | right other b ih =>
    cases hc : cloneable other with
    | false => simp [clone,hc] at h
    | true =>
      cases hb : clone b n with
      | none => simp [clone,hc,hb] at h
      | some value =>
        obtain ⟨b',last⟩ := value
        simp [clone,hc,hb] at h
        obtain ⟨rfl,rfl⟩ := h
        exact .right hc (ih hb)

theorem clone_type (h : CloneRule v n w k) : typeOf v = typeOf w := by
  induction h <;> simp_all [typeOf]

theorem clone_rule_cloneable (rule : CloneRule v n w k) : cloneable (typeOf v) = true := by
  induction rule <;> simp_all [cloneable,typeOf]

theorem clone_complete (h : cloneable (typeOf v) = true) : ∃ w k, CloneRule v n w k := by
  induction v generalizing n with
  | copy => exact ⟨_,_,.copy⟩
  | «opaque» => simp [cloneable,typeOf] at h
  | rc schema handle => exact ⟨_,_,.rc⟩
  | pair a b iha ihb =>
    have hs : cloneable (typeOf a) = true ∧ cloneable (typeOf b) = true := by simpa [cloneable,typeOf] using h
    obtain ⟨a',m,ha⟩ := iha hs.1 (n := n)
    obtain ⟨b',k,hb⟩ := ihb hs.2 (n := m)
    exact ⟨_,_,.pair ha hb⟩
  | left other a ih =>
    have hs : cloneable (typeOf a) = true ∧ cloneable other = true := by simpa [cloneable,typeOf] using h
    obtain ⟨a',k,ha⟩ := ih hs.1 (n := n)
    exact ⟨_,_,.left hs.2 ha⟩
  | right other b ih =>
    have hs : cloneable other = true ∧ cloneable (typeOf b) = true := by simpa [cloneable,typeOf] using h
    obtain ⟨b',k,hb⟩ := ih hs.2 (n := n)
    exact ⟨_,_,.right hs.1 hb⟩

theorem clone_no_opaque (h : CloneRule v n w k) : opaqueRights v = [] ∧ opaqueRights w = [] := by
  induction h <;> simp_all [opaqueRights]

theorem clone_objects (h : CloneRule v n w k) :
    (handles v).map Handle.object = (handles w).map Handle.object := by
  induction h <;> simp_all [handles,List.map_append]

/-- Every generated right is fresh, and there are exactly as many new rights
as Rc leaves. A later ledger integration must perform these actual retentions. -/
theorem clone_fresh (h : CloneRule v n w k) :
    k = n + (handles v).length ∧
    ∀ r ∈ (handles w).map Handle.right, n ≤ r ∧ r < k := by
  induction h with
  | copy => simp [handles]
  | rc => simp [handles]
  | pair ha hb iha ihb =>
    obtain ⟨lena,ba⟩ := iha
    obtain ⟨lenb,bb⟩ := ihb
    refine ⟨by simp_all [handles,List.length_append]; omega,?_⟩
    intro r hr
    simp only [handles,List.map_append,List.mem_append] at hr
    rcases hr with hr | hr
    · obtain ⟨lo,hi⟩ := ba r hr
      exact ⟨lo,by omega⟩
    · obtain ⟨lo,hi⟩ := bb r hr
      exact ⟨by omega,hi⟩
  | left _ _ ih | right _ _ ih => simpa [handles] using ih
end Ownership.PayloadTree
namespace Ownership.PayloadTree
open Ownership.RcCopy

theorem clone_algorithm (h : CloneRule v n w k) : clone v n = some (w,k) := by
  induction h <;> simp_all [clone]

theorem cloned_rights_unique (h : CloneRule v n w k) :
    ((handles w).map Handle.right).Nodup := by
  induction h with
  | copy => simp [handles]
  | rc => simp [handles]
  | pair ha hb iha ihb =>
    simp only [handles,List.map_append,List.nodup_append]
    refine ⟨iha,ihb,?_⟩
    intro r hr other otherMem eq
    obtain ⟨_,hi⟩ := (clone_fresh ha).2 r hr
    obtain ⟨lo,_⟩ := (clone_fresh hb).2 other otherMem
    omega
  | left _ _ ih | right _ _ ih => simpa [handles] using ih

/-- Old and returned payload rights are disjoint when the original state
established the ordinary fresh-counter bound. -/
theorem cloned_rights_disjoint (h : CloneRule v n w k)
    (oldBound : ∀ r ∈ (handles v).map Handle.right, r < n) :
    ∀ r ∈ (handles v).map Handle.right, r ∉ (handles w).map Handle.right := by
  intro r old fresh
  have bound := oldBound r old
  have lo := ((clone_fresh h).2 r fresh).1
  omega

example : clone (.opaque 0) 1 = none := by decide
example : clone (.left .opaque .copy) 1 = none := by decide
example : clone (.pair (.rc 0 ⟨0,0⟩) (.rc 0 ⟨1,0⟩)) 2 =
    some (.pair (.rc 0 ⟨2,0⟩) (.rc 0 ⟨3,0⟩),4) := by decide
end Ownership.PayloadTree
namespace Ownership.PayloadTree
open Ownership.RcCopy
theorem clone_right_sequence (h : CloneRule v n w k) :
    (handles w).map Handle.right = List.range' n (handles v).length := by
  induction h with
  | copy => simp [handles]
  | rc => simp [handles,List.range'_succ]
  | pair ha hb iha ihb =>
    simp only [handles,List.map_append,iha,ihb,List.length_append]
    rw [(clone_fresh ha).1]
    exact List.range'_append_1
  | left _ _ ih | right _ _ ih => simpa [handles] using ih
end Ownership.PayloadTree

namespace Ownership.RetainBatch
open Ownership.RcCopy Ownership.RcHeapAccounting
abbrev State := RcHeapAccounting.State
abbrev Invariant := RcHeapAccounting.Invariant
local instance : BEq Handle := ⟨fun a b => decide (a = b)⟩
local instance : LawfulBEq Handle where
  eq_of_beq := by intro a b h; exact of_decide_eq_true h
  rfl := by intro a; simp [BEq.beq]

def retainOne (s : State) (h : Handle) : State :=
  RcHeapAccounting.share (reorder s (h :: s.ledger.handles.erase h)) h (s.ledger.handles.erase h)

theorem retainOne_preserves (hi : Invariant s) (member : h ∈ s.ledger.handles) :
    Invariant (retainOne s h) := by
  apply RcHeapAccounting.share_preserves (reorder_preserves hi (List.perm_cons_erase member))
  rfl

theorem retainOne_contains (member : k ∈ s.ledger.handles) :
    k ∈ (retainOne s h).ledger.handles := by
  simp only [retainOne,RcHeapAccounting.share,RcCopy.share,List.mem_cons]
  by_cases same : k = h
  · exact .inr (.inl same)
  · exact .inr (.inr (List.mem_erase_of_ne same |>.mpr member))

/-- A batch retains only handles actually present in the all-heap ledger. -/
def run : List Handle → State → Option (State × List Handle)
  | [],s => some (s,[])
  | h :: hs,s =>
    if h ∈ s.ledger.handles then do
      let added : Handle := ⟨s.ledger.nextRight,h.object⟩
      let (t,more) ← run hs (retainOne s h)
      return (t,added :: more)
    else none

theorem run_preserves (hi : Invariant s) (done : run hs s = some (t,added)) :
    Invariant t := by
  induction hs generalizing s t added with
  | nil => cases done; exact hi
  | cons h hs ih =>
    by_cases member : h ∈ s.ledger.handles
    · cases tail : run hs (retainOne s h) with
      | none => simp [run,member,tail] at done
      | some result =>
        obtain ⟨u,more⟩ := result
        simp [run,member,tail] at done
        obtain ⟨rfl,rfl⟩ := done
        exact ih (retainOne_preserves hi member) tail
    · simp [run,member] at done

theorem run_complete (members : ∀ h ∈ hs, h ∈ s.ledger.handles) :
    ∃ t added, run hs s = some (t,added) := by
  induction hs generalizing s with
  | nil => exact ⟨s,[],rfl⟩
  | cons h hs ih =>
    have member := members h (by simp)
    obtain ⟨t,added,tail⟩ := ih (s := retainOne s h) (by
      intro k hk; exact retainOne_contains (members k (by simp [hk])))
    exact ⟨t,⟨s.ledger.nextRight,h.object⟩ :: added,by simp [run,member,tail]⟩

theorem run_counts (done : run hs s = some (t,added)) :
    ∀ o, t.ledger.counts o = s.ledger.counts o + count o hs := by
  induction hs generalizing s t added with
  | nil => cases done; simp [count]
  | cons h hs ih =>
    by_cases member : h ∈ s.ledger.handles
    · cases tail : run hs (retainOne s h) with
      | none => simp [run,member,tail] at done
      | some result =>
        obtain ⟨u,more⟩ := result
        simp [run,member,tail] at done
        obtain ⟨rfl,rfl⟩ := done
        intro o
        have rest := ih tail o
        by_cases eq : o = h.object
        · subst o
          simpa [retainOne,RcHeapAccounting.share,RcCopy.share,reorder,count,Nat.add_assoc,Nat.add_comm,Nat.add_left_comm] using rest
        · simpa [retainOne,RcHeapAccounting.share,RcCopy.share,reorder,count,eq,Ne.symm eq] using rest
    · simp [run,member] at done
end Ownership.RetainBatch
namespace Ownership.RetainBatch
open Ownership.RcCopy Ownership.RcHeapAccounting
local instance : BEq Handle := ⟨fun a b => decide (a = b)⟩
local instance : LawfulBEq Handle where
  eq_of_beq := by intro a b h; exact of_decide_eq_true h
  rfl := by intro a; simp [BEq.beq]
theorem run_layout (done : run hs s = some (t,added)) :
    t.ledger.nextRight = s.ledger.nextRight + hs.length ∧
    added.map Handle.right = List.range' s.ledger.nextRight hs.length ∧
    added.map Handle.object = hs.map Handle.object := by
  induction hs generalizing s t added with
  | nil => cases done; simp
  | cons h hs ih =>
    by_cases member : h ∈ s.ledger.handles
    · cases tail : run hs (retainOne s h) with
      | none => simp [run,member,tail] at done
      | some result =>
        obtain ⟨u,more⟩ := result
        simp [run,member,tail] at done
        obtain ⟨rfl,rfl⟩ := done
        obtain ⟨hn,hr,ho⟩ := ih tail
        refine ⟨?_,?_,?_⟩
        · simpa [retainOne,RcHeapAccounting.share,RcCopy.share,reorder,Nat.add_assoc,Nat.add_comm,Nat.add_left_comm] using hn
        · simpa [List.range'_succ,retainOne,RcHeapAccounting.share,RcCopy.share,reorder] using congrArg (List.cons s.ledger.nextRight) hr
        · simpa using congrArg (List.cons h.object) ho
    · simp [run,member] at done
end Ownership.RetainBatch
namespace Ownership.PayloadRetainBridge
open Ownership.RcCopy
open Ownership.PayloadTree

theorem handle_list_ext {xs ys : List Handle} (rights : xs.map Handle.right = ys.map Handle.right)
    (objects : xs.map Handle.object = ys.map Handle.object) : xs = ys := by
  induction xs generalizing ys with
  | nil => cases ys <;> simp_all
  | cons h hs ih =>
    cases ys with
    | nil => simp at rights
    | cons k ks =>
      rcases h with ⟨hr,ho⟩
      rcases k with ⟨kr,ko⟩
      simp only [List.map_cons,List.cons.injEq] at rights objects
      obtain ⟨rfl,rights⟩ := rights
      obtain ⟨rfl,objects⟩ := objects
      exact congrArg (List.cons _) (ih rights objects)

/-- A typed finite tree clone corresponds to actual all-heap ledger retentions,
not just to a synthetic list of fresh IDs. A caller must still establish the
schema/host/permission mapping for the source payload and runtime callback. -/
theorem clone_retention_exists (safe : RcHeapAccounting.Invariant s)
    (canClone : cloneable (typeOf v) = true)
    (members : ∀ h ∈ handles v, h ∈ s.ledger.handles) :
    ∃ w t, typeOf w = typeOf v ∧ RcHeapAccounting.Invariant t ∧
      RetainBatch.run (handles v) s = some (t,handles w) ∧
      (∀ o, t.ledger.counts o = s.ledger.counts o + count o (handles v)) ∧
      ((handles w).map Handle.right).Nodup ∧ opaqueRights w = [] := by
  obtain ⟨w,k,clone⟩ := clone_complete (n := s.ledger.nextRight) canClone
  obtain ⟨t,added,done⟩ := RetainBatch.run_complete members
  obtain ⟨_,newRights,newObjects⟩ := RetainBatch.run_layout done
  have rightMatch : added.map Handle.right = (handles w).map Handle.right := by
    rw [newRights,clone_right_sequence clone]
  have objectMatch : added.map Handle.object = (handles w).map Handle.object :=
    newObjects.trans (clone_objects clone)
  have same : added = handles w := handle_list_ext rightMatch objectMatch
  subst added
  exact ⟨w,t,(clone_type clone).symm,RetainBatch.run_preserves safe done,
    done,RetainBatch.run_counts done,cloned_rights_unique clone,(clone_no_opaque clone).2⟩
end Ownership.PayloadRetainBridge

namespace Ownership.RetainBatch
open Ownership.RcCopy Ownership.RcHeapAccounting
local instance : BEq Handle := ⟨fun a b => decide (a = b)⟩
local instance : LawfulBEq Handle where
  eq_of_beq := by intro a b h; exact of_decide_eq_true h
  rfl := by intro a; simp [BEq.beq]

/-- All original handles remain in the registry and exactly the returned
fresh handles are added. Registry permutations are not payload permutations. -/
theorem run_handles (done : run hs s = some (t,added)) :
    t.ledger.handles.Perm (added ++ s.ledger.handles) := by
  induction hs generalizing s t added with
  | nil => cases done; exact .refl _
  | cons h hs ih =>
    by_cases member : h ∈ s.ledger.handles
    · cases tail : run hs (retainOne s h) with
      | none => simp [run,member,tail] at done
      | some result =>
        obtain ⟨u,more⟩ := result
        simp [run,member,tail] at done
        obtain ⟨rfl,rfl⟩ := done
        have old : (retainOne s h).ledger.handles.Perm
            (⟨s.ledger.nextRight,h.object⟩ :: s.ledger.handles) := by
          exact .cons _ (List.perm_cons_erase member).symm
        have composed := (ih tail).trans (List.Perm.append_left more old)
        simpa [List.cons_append] using composed.trans List.perm_middle
    · simp [run,member] at done

/-- Every old right's host is unchanged. This includes stored payload rights,
protected caller frames and the parent operand used to authorize a read. -/
theorem run_old_hosts (done : run hs s = some (t,added)) (below : r < s.ledger.nextRight) :
    t.host r = s.host r := by
  induction hs generalizing s t added with
  | nil => cases done; rfl
  | cons h hs ih =>
    by_cases member : h ∈ s.ledger.handles
    · cases tail : run hs (retainOne s h) with
      | none => simp [run,member,tail] at done
      | some result =>
        obtain ⟨u,more⟩ := result
        simp [run,member,tail] at done
        obtain ⟨rfl,rfl⟩ := done
        have nextBelow : r < (retainOne s h).ledger.nextRight := by
          simp only [retainOne,RcHeapAccounting.share,RcCopy.share,reorder]
          omega
        have old := ih tail nextBelow
        have different : r ≠ s.ledger.nextRight := by omega
        simpa [retainOne,RcHeapAccounting.share,reorder,different] using old
    · simp [run,member] at done

/-- All returned retained rights are external/callback roots, including earlier
retentions followed by any number of later retentions in the same batch. -/
theorem run_new_roots (done : run hs s = some (t,added)) :
    ∀ h ∈ added, t.host h.right = none := by
  induction hs generalizing s t added with
  | nil => cases done; simp
  | cons h hs ih =>
    by_cases member : h ∈ s.ledger.handles
    · cases tail : run hs (retainOne s h) with
      | none => simp [run,member,tail] at done
      | some result =>
        obtain ⟨u,more⟩ := result
        simp [run,member,tail] at done
        obtain ⟨rfl,rfl⟩ := done
        intro k hk
        simp only [List.mem_cons] at hk
        rcases hk with rfl | rest
        · have below : s.ledger.nextRight < (retainOne s h).ledger.nextRight := by
            simp [retainOne,RcHeapAccounting.share,RcCopy.share,reorder]
          have old := run_old_hosts tail below
          simpa [retainOne,RcHeapAccounting.share,reorder] using old
        · exact ih tail k rest
    · simp [run,member] at done
theorem run_nextObject (done : run hs s = some (t,added)) :
    t.ledger.nextObject = s.ledger.nextObject := by
  induction hs generalizing s t added with
  | nil => cases done; rfl
  | cons h hs ih =>
    by_cases member : h ∈ s.ledger.handles
    · cases tail : run hs (retainOne s h) with
      | none => simp [run,member,tail] at done
      | some result =>
        obtain ⟨u,more⟩ := result
        simp [run,member,tail] at done
        obtain ⟨rfl,rfl⟩ := done
        have next := ih tail
        simpa only [retainOne,RcHeapAccounting.share,RcCopy.share,reorder] using next
    · simp [run,member] at done
end Ownership.RetainBatch
