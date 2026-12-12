/- Copy-payload Rc rights/count model. Copy payload data are erased; read
retains its input handle. This is not a recursive heap model. -/
import Ownership.Resources
namespace Ownership.RcCopy
structure Handle where
  right : Nat
  object : Nat
  deriving DecidableEq, Repr

def count (o : Nat) : List Handle → Nat
  | [] => 0
  | h :: hs => (if h.object = o then 1 else 0) + count o hs
structure State where
  handles : List Handle
  deadRights : List Nat
  nextRight : Nat
  counts : Nat → Nat
  nextObject : Nat
  deadObjects : List Nat

def Invariant (s : State) : Prop :=
  Ownership.Safe (s.handles.map Handle.right) s.deadRights s.nextRight ∧
  (∀ o, s.counts o = count o s.handles) ∧
  (∀ h ∈ s.handles, h.object < s.nextObject) ∧
  s.deadObjects.Nodup ∧
  (∀ o ∈ s.deadObjects, o < s.nextObject ∧ s.counts o = 0) ∧
  (∀ o, o < s.nextObject → s.counts o > 0 ∨ o ∈ s.deadObjects)

def share (h : Handle) (hs : List Handle) (s : State) : State :=
  { s with handles := ⟨s.nextRight,h.object⟩ :: h :: hs,
           nextRight := s.nextRight+1,
           counts := fun o => if o = h.object then s.counts o+1 else s.counts o }

theorem share_counts (h : Handle) (hs : List Handle) (s : State)
    (old : s.handles = h :: hs) (hi : ∀ o, s.counts o = count o s.handles) :
    ∀ o, (share h hs s).counts o = count o (share h hs s).handles := by
  intro o
  by_cases he : o = h.object
  · subst o
    simp [share, count, hi, old, Nat.add_comm]
  · simp [share, count, he, Ne.symm he, hi, old]

/-- Last release exposes no Linear payload in this Copy-only model. The
recursive-payload extension must instead transfer payload rights, not drop them. -/
def release (h : Handle) (hs : List Handle) (s : State) : State :=
  { s with handles := hs,
           deadRights := h.right :: s.deadRights,
           counts := fun o => if o = h.object then s.counts o-1 else s.counts o,
           deadObjects := if s.counts h.object = 1 then h.object :: s.deadObjects else s.deadObjects }

theorem release_counts (h : Handle) (hs : List Handle) (s : State)
    (old : s.handles = h :: hs) (hi : ∀ o, s.counts o = count o s.handles) :
    ∀ o, (release h hs s).counts o = count o (release h hs s).handles := by
  intro o
  by_cases he : o = h.object
  · subst o
    simp [release, count, hi, old]
  · simp [release, count, he, Ne.symm he, hi, old]

theorem head_positive {s : State} {h : Handle} {hs : List Handle} (old : s.handles = h :: hs)
    (hc : ∀ o, s.counts o = count o s.handles) : 0 < s.counts h.object := by
  simp [hc, old, count]; omega

theorem share_preserves (old : s.handles = h :: hs) (hi : Invariant s) :
    Invariant (share h hs s) := by
  rcases hi with ⟨safe,hc,hb,hu,hd,complete⟩
  have positive := head_positive old hc
  refine ⟨?_,share_counts h hs s old hc,?_,hu,?_,?_⟩
  · simpa [share, old] using Ownership.Resources.safe_fresh safe
  · intro k hk
    simp only [share, List.mem_cons] at hk
    have headBound := hb h (by simp [old])
    rcases hk with rfl | rfl | hk
    · exact headBound
    · exact headBound
    · exact hb k (by simp [old,hk])
  · intro o ho
    obtain ⟨bound,zero⟩ := hd o ho
    refine ⟨bound,?_⟩
    have ne : o ≠ h.object := by intro e; subst o; omega
    simp [share,ne,zero]
  · intro o bound
    by_cases e : o = h.object
    · subst o; exact .inl (by simp [share])
    · simpa [share,e] using complete o bound

theorem release_preserves (old : s.handles = h :: hs) (hi : Invariant s) :
    Invariant (release h hs s) := by
  rcases hi with ⟨safe,hc,hb,hu,hd,complete⟩
  have positive := head_positive old hc
  have notDead : h.object ∉ s.deadObjects := by
    intro hh; have := (hd _ hh).2; omega
  refine ⟨?_,release_counts h hs s old hc,?_,?_,?_,?_⟩
  · apply Ownership.Resources.safe_drop
    simpa [old] using safe
  · intro k hk; exact hb k (by simp [old, release] at hk ⊢; exact .inr hk)
  · simp only [release]
    split
    · exact List.nodup_cons.mpr ⟨notDead,hu⟩
    · exact hu
  · intro o ho
    simp only [release] at ho ⊢
    split at ho
    next last =>
      simp only [List.mem_cons] at ho
      rcases ho with rfl | ho
      · exact ⟨hb h (by simp [old]),by simp [last]⟩
      · obtain ⟨bound,zero⟩ := hd o ho
        have ne : o ≠ h.object := by intro e; subst o; contradiction
        exact ⟨bound,by simp [ne,zero]⟩
    next =>
      obtain ⟨bound,zero⟩ := hd o ho
      have ne : o ≠ h.object := by intro e; subst o; contradiction
      exact ⟨bound,by simp [ne,zero]⟩
  · intro o bound
    by_cases e : o = h.object
    · subst o
      by_cases last : s.counts h.object = 1
      · exact .inr (by simp [release,last])
      · exact .inl (by simp [release]; omega)
    · rcases complete o bound with pos | dead
      · exact .inl (by simpa [release,e] using pos)
      · exact .inr (by simp [release]; split <;> simp [dead])


def fresh (s : State) : State :=
  { s with handles := ⟨s.nextRight,s.nextObject⟩ :: s.handles,
           nextRight := s.nextRight+1, nextObject := s.nextObject+1,
           counts := fun o => if o = s.nextObject then 1 else s.counts o }

theorem count_zero (bound : ∀ h ∈ hs, h.object < n) (ge : n ≤ o) : count o hs = 0 := by
  induction hs with
  | nil => rfl
  | cons h hs ih =>
    have ne : h.object ≠ o := by have := bound h (by simp); omega
    simp only [count,if_neg ne,Nat.zero_add]
    exact ih (fun h hh => bound h (by simp [hh]))

theorem fresh_preserves (hi : Invariant s) : Invariant (fresh s) := by
  rcases hi with ⟨safe,hc,hb,hu,hd,complete⟩
  refine ⟨?_,?_,?_,hu,?_,?_⟩
  · simpa [fresh] using Ownership.Resources.safe_fresh safe
  · intro o
    by_cases e : o = s.nextObject
    · subst o
      simp [fresh,count,count_zero hb (Nat.le_refl _)]
    · simp [fresh,count,e,Ne.symm e,hc]
  · intro h hh
    simp only [fresh,List.mem_cons] at hh
    rcases hh with rfl | hh
    · simp only [fresh]; omega
    · have := hb h hh; simp only [fresh]; omega
  · intro o ho
    obtain ⟨bound,zero⟩ := hd o ho
    have ne : o ≠ s.nextObject := by omega
    exact ⟨by simp only [fresh]; omega,by simp [fresh,ne,zero]⟩
  · intro o bound
    by_cases e : o = s.nextObject
    · subst o; exact .inl (by simp [fresh])
    · have lt : o < s.nextObject := by simp only [fresh] at bound; omega
      simpa [fresh,e] using complete o lt

inductive Op where
  | fresh | share | read | release | swap
  deriving Repr

def run (op : Op) (s : State) : Option State :=
  match op,s.handles with
  | .fresh,_ => some (fresh s)
  | .share,h :: hs => some (share h hs s)
  | .read,_ :: _ => some s
  | .release,h :: hs => some (release h hs s)
  | .swap,a :: b :: hs => some {s with handles := b :: a :: hs}
  | _,_ => none

inductive Step : Op → State → State → Prop where
  | fresh : Step .fresh s (fresh s)
  | share : s.handles = h :: hs → Step .share s (share h hs s)
  | read : s.handles = h :: hs → Step .read s s
  | release : s.handles = h :: hs → Step .release s (release h hs s)
  | swap : s.handles = a :: b :: hs → Step .swap s {s with handles := b :: a :: hs}

theorem run_sound (h : run op s = some t) : Step op s t := by
  cases op with
  | fresh => cases h; exact .fresh
  | share | read | release =>
    cases he : s.handles with
    | nil => simp [run,he] at h
    | cons a hs => simp only [run,he] at h; cases h; constructor; exact he
  | swap =>
    cases he : s.handles with
    | nil => simp [run,he] at h
    | cons a hs => cases hs with
      | nil => simp [run,he] at h
      | cons b hs => simp only [run,he] at h; cases h; exact .swap he

theorem step_preserves (h : Step op s t) (hi : Invariant s) : Invariant t := by
  cases h with
  | fresh => exact fresh_preserves hi
  | share old => exact share_preserves old hi
  | read => exact hi
  | release old => exact release_preserves old hi
  | swap old =>
    rcases hi with ⟨safe,hc,hb,hu,hd,complete⟩
    refine ⟨?_,?_,?_,hu,hd,complete⟩
    · apply Ownership.safe_perm safe
      simp only [old,List.map_cons]
      exact List.Perm.swap _ _ _
    · intro o
      simp only [old,count] at hc
      simpa [count,Nat.add_assoc,Nat.add_comm,Nat.add_left_comm] using hc o
    · intro h hh
      apply hb h
      simp only [old,List.mem_cons] at hh ⊢
      rcases hh with hh | hh | hh
      · exact .inr (.inl hh)
      · exact .inl hh
      · exact .inr (.inr hh)

def initial : State := ⟨[],[],0,fun _ => 0,0,[]⟩
theorem initial_safe : Invariant initial := by
  refine ⟨?_,?_,?_,?_,?_,?_⟩ <;> simp [initial,count]
  constructor <;> simp <;> omega
inductive Prefix : State → State → Prop where
  | refl : Prefix s s
  | next : Prefix s t → Step op t u → Prefix s u
theorem finite_prefix_safety (h : Prefix s t) (hi : Invariant s) : Invariant t := by
  induction h with
  | refl => exact hi
  | next _ step ih => exact step_preserves step ih

theorem count_positive {hs : List Handle} (root : h ∈ hs) : 0 < count h.object hs := by
  induction hs with
  | nil => simp at root
  | cons k hs ih =>
    simp only [List.mem_cons] at root
    rcases root with rfl | root
    · simp only [count,ite_true]; omega
    · have tail := ih root
      simp only [count]; omega

theorem no_retired_read (hi : Invariant s) (root : h ∈ s.handles) :
    0 < s.counts h.object ∧ h.object ∉ s.deadObjects := by
  have pos := count_positive root
  rw [← hi.2.1 h.object] at pos
  exact ⟨pos,fun dead => by have := (hi.2.2.2.2.1 _ dead).2; omega⟩

/-- With Copy payloads, an empty root set accounts for every allocated object
as retired. This statement must change when handles can be stored in payloads. -/
theorem normal_return_no_leak (hi : Invariant s) (empty : s.handles = []) :
    ∀ o, o < s.nextObject → o ∈ s.deadObjects := by
  intro o bound
  rcases hi.2.2.2.2.2 o bound with live | dead
  · have := hi.2.1 o
    simp [empty,count] at this
    omega
  · exact dead
end Ownership.RcCopy


namespace Ownership.RcCopy
/-- Static handle-stack typing, independent of dynamic identity/count state. -/
inductive Rule : Op → Nat → Nat → Prop where
  | fresh : Rule .fresh n (n+1)
  | share : Rule .share (n+1) (n+2)
  | read : Rule .read (n+1) (n+1)
  | release : Rule .release (n+1) n
  | swap : Rule .swap (n+2) (n+2)
def check : Op → Nat → Option Nat
  | .fresh,n => some (n+1)
  | .share,n+1 => some (n+2)
  | .read,n+1 => some (n+1)
  | .release,n+1 => some n
  | .swap,n+2 => some (n+2)
  | _,_ => none
theorem check_sound (h : check op n = some m) : Rule op n m := by
  cases op with
  | fresh => cases h; exact .fresh
  | share | read | release =>
    cases n with
    | zero => simp [check] at h
    | succ n => simp only [check] at h; cases h; constructor
  | swap =>
    cases n with
    | zero => simp [check] at h
    | succ n => cases n with
      | zero => simp [check] at h
      | succ n => simp only [check] at h; cases h; exact .swap

theorem check_complete (h : Rule op n m) : check op n = some m := by
  cases h <;> rfl

def checkCode : List Op → Nat → Option Nat
  | [],n => some n
  | op :: ops,n => (check op n).bind (checkCode ops)
inductive CodeRule : List Op → Nat → Nat → Prop where
  | nil : CodeRule [] n n
  | cons : Rule op n m → CodeRule ops m k → CodeRule (op :: ops) n k

theorem checkCode_sound (h : checkCode ops n = some k) : CodeRule ops n k := by
  induction ops generalizing n with
  | nil => cases h; exact .nil
  | cons op ops ih =>
    cases hc : check op n with
    | none => simp [checkCode,hc] at h
    | some m => exact .cons (check_sound hc) (ih (by simpa [checkCode,hc] using h))

theorem step_check (h : Step op s t) : check op s.handles.length = some t.handles.length := by
  cases h <;> simp_all [check,fresh,share,release]
theorem step_length (h : Step op s t) (rule : Rule op s.handles.length m) : t.handles.length = m := by
  exact Option.some.inj ((step_check h).symm.trans (check_complete rule))

theorem progress (rule : Rule op s.handles.length m) : ∃ t, Step op s t := by
  cases op with
  | fresh => exact ⟨_,.fresh⟩
  | share | read | release =>
    cases he : s.handles with
    | nil => simp only [he,List.length_nil] at rule; cases rule
    | cons h hs => exact ⟨_,by constructor; exact he⟩
  | swap =>
    cases he : s.handles with
    | nil => simp only [he,List.length_nil] at rule; cases rule
    | cons a hs => cases hs with
      | nil => simp only [he,List.length_cons,List.length_nil] at rule; cases rule
      | cons b hs => exact ⟨_,.swap he⟩

structure Machine where
  code : List Op
  state : State
inductive Execution : Machine → Machine → Prop where
  | refl : Execution s s
  | next : Execution s ⟨op :: ops,t⟩ → Step op t u → Execution s ⟨ops,u⟩

theorem checked_execution_safe (hc : checkCode ops 0 = some k)
    (he : Execution ⟨ops,initial⟩ ⟨rest,t⟩) :
    Invariant t ∧ CodeRule rest t.handles.length k := by
  have initialRule : CodeRule ops initial.handles.length k := checkCode_sound hc
  generalize hs : (⟨ops,initial⟩ : Machine) = start at he
  generalize ht : (⟨rest,t⟩ : Machine) = finish at he
  induction he generalizing rest t with
  | refl => cases hs; cases ht; exact ⟨initial_safe,initialRule⟩
  | next prev step ih =>
    obtain ⟨safe,rules⟩ := ih rfl
    cases ht
    cases rules with
    | cons head tail =>
      have len := step_length step head
      exact ⟨step_preserves step safe,by simpa [len] using tail⟩

/-- Successful checked completion has exactly the declared root handles.
For zero-root completion every allocated Copy-payload object is retired. -/
theorem checked_normal_return (hc : checkCode ops 0 = some 0)
    (he : Execution ⟨ops,initial⟩ ⟨[],t⟩) :
    Invariant t ∧ t.handles = [] ∧ (∀ o, o < t.nextObject → o ∈ t.deadObjects) := by
  obtain ⟨safe,rules⟩ := checked_execution_safe hc he
  have len : t.handles.length = 0 := by
    generalize hn : t.handles.length = n at rules
    cases rules
    rfl
  have empty : t.handles = [] := List.length_eq_zero_iff.mp len
  exact ⟨safe,empty,normal_return_no_leak safe empty⟩
/-- Checked continuation rules imply operational progress, without assuming
that an attempted use of an empty handle stack is a successful halt. -/
theorem checked_progress (hc : checkCode ops 0 = some k)
    (he : Execution ⟨ops,initial⟩ ⟨rest,t⟩) :
    rest = [] ∨ ∃ op tail u, rest = op :: tail ∧ Step op t u := by
  obtain ⟨_,rules⟩ := checked_execution_safe hc he
  cases rest with
  | nil => exact .inl rfl
  | cons op tail =>
    cases rules with
    | cons head _ =>
      obtain ⟨u,step⟩ := progress head
      exact .inr ⟨op,tail,u,rfl,step⟩

theorem checked_no_consumed_reuse (hc : checkCode ops 0 = some k)
    (he : Execution ⟨ops,initial⟩ ⟨rest,t⟩) :
    ∀ h ∈ t.handles, h.right ∉ t.deadRights ∧ h.object ∉ t.deadObjects := by
  have safe := (checked_execution_safe hc he).1
  intro h hh
  exact ⟨safe.1.separated h.right (List.mem_map.mpr ⟨h,hh,rfl⟩),(no_retired_read safe hh).2⟩

/-- At general completion the entire remaining list is the declared result
root stack. The zero-root theorem additionally retires every object. -/
theorem checked_completion (hc : checkCode ops 0 = some k)
    (he : Execution ⟨ops,initial⟩ ⟨[],t⟩) :
    Invariant t ∧ t.handles.length = k := by
  obtain ⟨safe,rules⟩ := checked_execution_safe hc he
  refine ⟨safe,?_⟩
  generalize hn : t.handles.length = n at rules
  cases rules
  rfl
end Ownership.RcCopy
