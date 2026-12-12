import Ownership.Model

namespace Ownership.Resources
inductive Ty where
  | copy | owner
  | pair (a b : Ty)
  | sum (a b : Ty)
  deriving DecidableEq, Repr
inductive Val where
  | copy | owner (identity : Nat)
  | pair (a b : Val)
  | left (other : Ty) (value : Val)
  | right (other : Ty) (value : Val)
  deriving DecidableEq, Repr

def typeOf : Val → Ty
  | .copy => .copy
  | .owner _ => .owner
  | .pair a b => .pair (typeOf a) (typeOf b)
  | .left b a => .sum (typeOf a) b
  | .right a b => .sum a (typeOf b)
inductive Typed : Val → Ty → Prop where
  | copy : Typed .copy .copy
  | owner : Typed (.owner n) .owner
  | pair : Typed a ta → Typed b tb → Typed (.pair a b) (.pair ta tb)
  | left : Typed a ta → Typed (.left tb a) (.sum ta tb)
  | right : Typed b tb → Typed (.right ta b) (.sum ta tb)
theorem typeOf_sound (v : Val) : Typed v (typeOf v) := by
  induction v with
  | copy => exact .copy
  | owner => exact .owner
  | pair _ _ ha hb => exact .pair ha hb
  | left _ _ ha => exact .left ha
  | right _ _ hb => exact .right hb
theorem typeOf_complete (h : Typed v t) : typeOf v = t := by
  induction h <;> simp_all [typeOf]

def copyable : Ty → Bool
  | .copy => true
  | .owner => false
  | .pair a b | .sum a b => copyable a && copyable b
def rights : Val → List Nat
  | .copy => []
  | .owner n => [n]
  | .pair a b => rights a ++ rights b
  | .left _ a | .right _ a => rights a
theorem copyable_no_rights (v : Val) (h : copyable (typeOf v) = true) : rights v = [] := by
  induction v with
  | copy => rfl
  | owner => simp [copyable, typeOf] at h
  | pair a b ha hb =>
    simp only [copyable, typeOf, Bool.and_eq_true] at h
    simp [rights, ha h.1, hb h.2]
  | left b a ha =>
    simp only [copyable, typeOf, Bool.and_eq_true] at h
    exact ha h.1
  | right a b hb =>
    simp only [copyable, typeOf, Bool.and_eq_true] at h
    exact hb h.2

def roots : List Val → List Nat
  | [] => []
  | v :: vs => rights v ++ roots vs
structure State where
  values : List Val
  retired : List Nat
  next : Nat
  deriving Repr
def Invariant (s : State) : Prop := Safe (roots s.values) s.retired s.next
inductive Op where
  | copy | fresh | drop | pack | unpack | swap | discard
  | left (other : Ty) | right (other : Ty)
  | unleft | unright | projectLeft | projectRight
  deriving Repr
/-- The executable checker never reconstructs an owner on a failed match. -/
def run (op : Op) (s : State) : Option State :=
  match op, s.values with
  | .swap, a :: b :: vs => some {s with values := b :: a :: vs}
  | .discard, a :: vs => if copyable (typeOf a) then some {s with values := vs} else none
  | .copy, vs => some {s with values := .copy :: vs}
  | .fresh, vs => some {s with values := .owner s.next :: vs, next := s.next + 1}
  | .drop, .owner n :: vs => some {s with values := vs, retired := n :: s.retired}
  | .pack, a :: b :: vs => some {s with values := .pair a b :: vs}
  | .unpack, .pair a b :: vs => some {s with values := a :: b :: vs}
  | .left t, a :: vs => some {s with values := .left t a :: vs}
  | .right t, a :: vs => some {s with values := .right t a :: vs}
  | .unleft, .left _ a :: vs => some {s with values := a :: vs}
  | .unright, .right _ a :: vs => some {s with values := a :: vs}
  | .projectLeft, .pair a b :: vs =>
    if copyable (typeOf a) then some {s with values := a :: .pair a b :: vs} else none
  | .projectRight, .pair a b :: vs =>
    if copyable (typeOf b) then some {s with values := b :: .pair a b :: vs} else none
  | _, _ => none
/-- Independent declarative execution: assembly and decomposition consume
source stack entries; only Copy projection retains its parent. -/
inductive Step : Op → State → State → Prop where
  | swap : Step .swap ⟨a :: b :: vs,d,n⟩ ⟨b :: a :: vs,d,n⟩
  | discard : copyable (typeOf a) = true → Step .discard ⟨a :: vs,d,n⟩ ⟨vs,d,n⟩
  | copy : Step .copy ⟨vs,d,n⟩ ⟨.copy :: vs,d,n⟩
  | fresh : Step .fresh ⟨vs,d,n⟩ ⟨.owner n :: vs,d,n+1⟩
  | drop : Step .drop ⟨.owner i :: vs,d,n⟩ ⟨vs,i :: d,n⟩
  | pack : Step .pack ⟨a :: b :: vs,d,n⟩ ⟨.pair a b :: vs,d,n⟩
  | unpack : Step .unpack ⟨.pair a b :: vs,d,n⟩ ⟨a :: b :: vs,d,n⟩
  | left : Step (.left t) ⟨a :: vs,d,n⟩ ⟨.left t a :: vs,d,n⟩
  | right : Step (.right t) ⟨a :: vs,d,n⟩ ⟨.right t a :: vs,d,n⟩
  | unleft : Step .unleft ⟨.left t a :: vs,d,n⟩ ⟨a :: vs,d,n⟩
  | unright : Step .unright ⟨.right t a :: vs,d,n⟩ ⟨a :: vs,d,n⟩
  | projectLeft : copyable (typeOf a) = true →
      Step .projectLeft ⟨.pair a b :: vs,d,n⟩ ⟨a :: .pair a b :: vs,d,n⟩
  | projectRight : copyable (typeOf b) = true →
      Step .projectRight ⟨.pair a b :: vs,d,n⟩ ⟨b :: .pair a b :: vs,d,n⟩
theorem run_sound (h : run op s = some t) : Step op s t := by
  rcases s with ⟨vs,d,n⟩
  cases op with
  | copy => cases h; exact .copy
  | fresh => cases h; exact .fresh
  | pack | swap =>
    cases vs with
    | nil => simp [run] at h
    | cons a vs => cases vs with
      | nil => simp [run] at h
      | cons b vs => cases h; constructor
  | left other =>
    cases vs with
    | nil => simp [run] at h
    | cons a vs => cases h; exact .left
  | right other =>
    cases vs with
    | nil => simp [run] at h
    | cons a vs => cases h; exact .right
  | discard =>
    cases vs with
    | nil => simp [run] at h
    | cons a vs =>
      simp only [run] at h
      split at h
      next hc => cases h; exact .discard hc
      next => contradiction
  | drop | unpack | unleft | unright | projectLeft | projectRight =>
    cases vs with
    | nil => simp [run] at h
    | cons a vs =>
      cases a <;> simp only [run] at h
      all_goals first
        | contradiction
        | (cases h; constructor)
        | (split at h
           next hc => cases h; constructor; exact hc
           next => contradiction)

theorem safe_fresh (h : Safe ids dead n) : Safe (n :: ids) dead (n+1) := by
  constructor
  · exact List.nodup_cons.mpr ⟨by intro hi; have := h.below n hi; omega, h.unique⟩
  · exact h.retiredUnique
  · intro i hi; simp only [List.mem_cons] at hi; rcases hi with rfl | hi
    · omega
    · have := h.below i hi; omega
  · intro i hi; have := h.retiredBelow i hi; omega
  · intro i hi hd; simp only [List.mem_cons] at hi; rcases hi with rfl | hi
    · have := h.retiredBelow _ hd; omega
    · exact h.separated i hi hd
  · intro i hi
    by_cases he : i = n
    · exact .inl (by simp [he])
    · exact (h.complete i (by omega)).imp_left (List.mem_cons_of_mem _)
theorem safe_drop (h : Safe (i :: ids) dead n) : Safe ids (i :: dead) n := by
  constructor
  · exact (List.nodup_cons.mp h.unique).2
  · exact List.nodup_cons.mpr ⟨h.separated i (by simp), h.retiredUnique⟩
  · intro j hj; exact h.below j (by simp [hj])
  · intro j hj; simp only [List.mem_cons] at hj; rcases hj with rfl | hj
    · exact h.below _ (by simp)
    · exact h.retiredBelow j hj
  · intro j hj hd; simp only [List.mem_cons] at hd; rcases hd with rfl | hd
    · exact (List.nodup_cons.mp h.unique).1 hj
    · exact h.separated j (by simp [hj]) hd
  · intro j hj
    rcases h.complete j hj with hl | hd
    · simp only [List.mem_cons] at hl
      rcases hl with rfl | hl
      · exact .inr (by simp)
      · exact .inl hl
    · exact .inr (by simp [hd])
theorem step_preserves (h : Step op s t) (hi : Invariant s) : Invariant t := by
  cases h with
  | swap =>
    apply safe_perm hi
    simp only [roots]
    simpa [List.append_assoc] using (List.perm_append_comm (l₁ := rights _) (l₂ := rights _)).append_right (roots _)
  | discard hc => simpa [Invariant, roots, copyable_no_rights _ hc] using hi
  | fresh => exact safe_fresh hi
  | drop => exact safe_drop hi
  | projectLeft hc => simpa [Invariant, roots, rights, copyable_no_rights _ hc] using hi
  | projectRight hc => simpa [Invariant, roots, rights, copyable_no_rights _ hc] using hi
  | _ => simpa [Invariant, roots, rights, List.append_assoc] using hi
inductive Prefix : State → State → Prop where
  | refl : Prefix s s
  | next : Prefix s t → Step op t u → Prefix s u
theorem finite_prefix_safety (h : Prefix s t) (hi : Invariant s) : Invariant t := by
  induction h with
  | refl => exact hi
  | next _ step ih => exact step_preserves step ih
theorem no_consumed_reuse (h : Prefix s t) (hi : Invariant s) :
    ∀ i ∈ roots t.values, i ∉ t.retired := (finite_prefix_safety h hi).separated
theorem no_double_consumption (h : Prefix s t) (hi : Invariant s) :
    t.retired.Nodup := (finite_prefix_safety h hi).retiredUnique
/-- No cleanup postcondition is imposed on trap/exit or infinite execution. -/
def NormalReturn (s : State) (v : Val) : Prop := s.values = [v]
theorem normal_return_no_leak (h : NormalReturn s v) : roots s.values = rights v := by
  simp [NormalReturn] at h
  simp [h, roots]
theorem embed_owner (i : Nat) : rights (.owner i) = [i] := rfl
/-- A separate static checker; a selected wrong sum tag is a runtime trap,
not a type error. The runtime checker above retains that distinction. -/
def check (op : Op) (ts : List Ty) : Except String (List Ty) :=
  match op, ts with
  | .copy, ts => .ok (.copy :: ts)
  | .fresh, ts => .ok (.owner :: ts)
  | .drop, .owner :: ts => .ok ts
  | .swap, a :: b :: ts => .ok (b :: a :: ts)
  | .discard, a :: ts => if copyable a then .ok ts else .error "ownership"
  | .pack, a :: b :: ts => .ok (.pair a b :: ts)
  | .unpack, .pair a b :: ts => .ok (a :: b :: ts)
  | .left t, a :: ts => .ok (.sum a t :: ts)
  | .right t, a :: ts => .ok (.sum t a :: ts)
  | .unleft, .sum a _ :: ts => .ok (a :: ts)
  | .unright, .sum _ b :: ts => .ok (b :: ts)
  | .projectLeft, .pair a b :: ts =>
    if copyable a then .ok (a :: .pair a b :: ts) else .error "ownership"
  | .projectRight, .pair a b :: ts =>
    if copyable b then .ok (b :: .pair a b :: ts) else .error "ownership"
  | _, _ => .error "structure"

/-- Declarative typing rules for the static stack transformation. These rules
are independent of `check`; they include the Copy-only projection premise. -/
inductive Rule : Op → List Ty → List Ty → Prop where
  | copy : Rule .copy ts (.copy :: ts)
  | fresh : Rule .fresh ts (.owner :: ts)
  | drop : Rule .drop (.owner :: ts) ts
  | swap : Rule .swap (a :: b :: ts) (b :: a :: ts)
  | discard : copyable a = true → Rule .discard (a :: ts) ts
  | pack : Rule .pack (a :: b :: ts) (.pair a b :: ts)
  | unpack : Rule .unpack (.pair a b :: ts) (a :: b :: ts)
  | left : Rule (.left t) (a :: ts) (.sum a t :: ts)
  | right : Rule (.right t) (a :: ts) (.sum t a :: ts)
  | unleft : Rule .unleft (.sum a b :: ts) (a :: ts)
  | unright : Rule .unright (.sum a b :: ts) (b :: ts)
  | projectLeft : copyable a = true → Rule .projectLeft (.pair a b :: ts) (a :: .pair a b :: ts)
  | projectRight : copyable b = true → Rule .projectRight (.pair a b :: ts) (b :: .pair a b :: ts)

theorem check_sound (h : check op ts = .ok us) : Rule op ts us := by
  cases op with
  | copy => cases h; exact .copy
  | fresh => cases h; exact .fresh
  | pack | swap =>
    cases ts with
    | nil => simp [check] at h
    | cons a ts => cases ts with
      | nil => simp [check] at h
      | cons b ts => cases h; constructor
  | left other | right other =>
    cases ts with
    | nil => simp [check] at h
    | cons a ts => cases h; constructor
  | discard =>
    cases ts with
    | nil => simp [check] at h
    | cons a ts =>
      simp only [check] at h
      split at h
      next hc => cases h; exact .discard hc
      next => contradiction
  | drop | unpack | unleft | unright | projectLeft | projectRight =>
    cases ts with
    | nil => simp [check] at h
    | cons a ts =>
      cases a <;> simp only [check] at h
      all_goals first
        | contradiction
        | (cases h; constructor)
        | (split at h
           next hc => cases h; constructor; exact hc
           next => contradiction)

theorem check_complete (h : Rule op ts us) : check op ts = .ok us := by
  cases h <;> simp_all [check]

/-- A wrong binary-sum tag is the only stuck runtime operation after static
acceptance. It corresponds to VariantUnpack's explicit tag trap. -/
inductive TagTrap : Op → State → Prop where
  | unleft : TagTrap .unleft ⟨.right ty v :: vs,d,n⟩
  | unright : TagTrap .unright ⟨.left ty v :: vs,d,n⟩

theorem checked_progress (h : check op (s.values.map typeOf) = .ok us) :
    (∃ t, run op s = some t) ∨ TagTrap op s := by
  rcases s with ⟨vs,d,n⟩
  cases op with
  | copy | fresh => exact .inl ⟨_,rfl⟩
  | pack | swap =>
    cases vs with
    | nil => simp [check] at h
    | cons a vs => cases vs with
      | nil => simp [check] at h
      | cons b vs => exact .inl ⟨_,rfl⟩
  | left other | right other =>
    cases vs with
    | nil => simp [check] at h
    | cons a vs => exact .inl ⟨_,rfl⟩
  | discard =>
    cases vs with
    | nil => simp [check] at h
    | cons a vs =>
      simp only [List.map_cons,check] at h
      split at h
      next hc => exact .inl (by simp [run,hc])
      next => contradiction
  | drop | unpack | unleft | unright | projectLeft | projectRight =>
    cases vs with
    | nil => simp [check] at h
    | cons a vs =>
      cases a <;> simp only [List.map_cons,typeOf,check] at h
      all_goals first
        | contradiction
        | (exact .inl ⟨_,rfl⟩)
        | (exact .inr (by constructor))
        | (split at h
           next hc => exact .inl (by simp [run,hc])
           next => contradiction)

theorem step_typing (h : Step op s t) : Rule op (s.values.map typeOf) (t.values.map typeOf) := by
  cases h <;> simp only [List.map_cons, typeOf] <;> constructor <;> assumption

inductive CodeRule : List Op → List Ty → List Ty → Prop where
  | nil : CodeRule [] ts ts
  | cons : Rule op ts us → CodeRule ops us vs → CodeRule (op :: ops) ts vs

def checkCode : List Op → List Ty → Except String (List Ty)
  | [], ts => .ok ts
  | op :: ops, ts => (check op ts).bind (checkCode ops)
theorem checkCode_sound (h : checkCode ops ts = .ok us) : CodeRule ops ts us := by
  induction ops generalizing ts with
  | nil => cases h; exact .nil
  | cons op ops ih =>
    cases he : check op ts with
    | error e => simp [checkCode, he, Except.bind] at h
    | ok vs => exact .cons (check_sound he) (ih (by simpa [checkCode, he, Except.bind] using h))

def runCode : List Op → State → Option State
  | [], s => some s
  | op :: ops, s => (run op s).bind (runCode ops)
theorem runCode_sound (h : runCode ops s = some t) : Prefix s t := by
  induction ops generalizing s with
  | nil => cases h; exact .refl
  | cons op ops ih =>
    cases he : run op s with
    | none => simp [runCode, he] at h
    | some u =>
      have hp := ih (by simpa [runCode, he] using h)
      have hs := run_sound he
      have trans : ∀ {a b c}, Prefix a b → Prefix b c → Prefix a c := by
        intro a b c hab hbc
        induction hbc with
        | refl => exact hab
        | next _ step ih => exact .next ih step
      exact trans (.next .refl hs) hp

theorem runCode_typing (h : runCode ops s = some t) :
    checkCode ops (s.values.map typeOf) = .ok (t.values.map typeOf) := by
  induction ops generalizing s with
  | nil => cases h; rfl
  | cons op ops ih =>
    cases he : run op s with
    | none => simp [runCode,he] at h
    | some u =>
      have ht := check_complete (step_typing (run_sound he))
      have tail := ih (by simpa [runCode,he] using h)
      simp [checkCode,ht,Except.bind,tail]

theorem copy_roots_empty (vs : List Val) (hc : (vs.map typeOf).all copyable = true) :
    roots vs = [] := by
  induction vs with
  | nil => rfl
  | cons v vs ih =>
    simp only [List.map_cons,List.all_cons,Bool.and_eq_true] at hc
    simp [roots,copyable_no_rights v hc.1,ih hc.2]

def initial : State := ⟨[], [], 0⟩
theorem initial_safe : Invariant initial := by
  constructor <;> simp [initial, roots] <;> omega

theorem checked_run_safe (h : runCode ops initial = some t) : Invariant t :=
  finite_prefix_safety (runCode_sound h) initial_safe

theorem checked_normal_return (h : runCode ops initial = some t) (hr : NormalReturn t v) :
    (rights v).Nodup ∧ t.retired.Nodup ∧
    (∀ i ∈ rights v, i ∉ t.retired) ∧
    (∀ i, i < t.next → i ∈ rights v ∨ i ∈ t.retired) := by
  have safe := checked_run_safe h
  rw [Invariant, normal_return_no_leak hr] at safe
  exact ⟨safe.unique, safe.retiredUnique, safe.separated, safe.complete⟩

/-- A completed, statically accepted Unit/Copy-result program has no residual
root rights. This is a finite successful-run property, not eventual cleanup. -/
theorem checked_copy_return (h : runCode ops initial = some t)
    (hc : checkCode ops [] = .ok ts) (copy : ts.all copyable = true) :
    roots t.values = [] ∧ ∀ i, i < t.next → i ∈ t.retired := by
  have ht := runCode_typing h
  simp only [initial,List.map_nil] at ht
  rw [hc] at ht
  cases ht
  have empty := copy_roots_empty t.values copy
  refine ⟨empty,?_⟩
  intro i bound
  rcases (checked_run_safe h).complete i bound with live | dead
  · simp [empty] at live
  · exact dead

end Ownership.Resources
