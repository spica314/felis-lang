import Std
namespace Ownership
abbrev Value := Nat
inductive Op where
  | fresh (dst : Value)
  | move (dst src : Value)
  | drop (src : Value)
  | copy
  deriving Repr, BEq
/-- Declarative removal from the linear context. -/
inductive Take : Value → List Value → List Value → Prop where
  | here : Take v (v :: xs) xs
  | there : v ≠ x → Take v xs ys → Take v (x :: xs) (x :: ys)
inductive Rule : Op → List Value → List Value → Prop where
  | fresh : v ∉ xs → Rule (.fresh v) xs (v :: xs)
  | move : w ∉ xs → Take v xs ys → Rule (.move w v) xs (w :: ys)
  | drop : Take v xs ys → Rule (.drop v) xs ys
  | copy : Rule .copy xs xs
/-- Executable checking is separate from the declarative judgment. -/
def take? (v : Value) : List Value → Option (List Value)
  | [] => none
  | x :: xs => if v == x then some xs else (take? v xs).map (x :: ·)
def checkOp (op : Op) (xs : List Value) : Option (List Value) :=
  match op with
  | .fresh v => if v ∈ xs then none else some (v :: xs)
  | .move w v => if w ∈ xs then none else (take? v xs).map (w :: ·)
  | .drop v => take? v xs
  | .copy => some xs
theorem take_sound {v xs ys} (h : take? v xs = some ys) : Take v xs ys := by
  induction xs generalizing ys with
  | nil => simp [take?] at h
  | cons x xs ih =>
    simp only [take?] at h
    split at h
    next e =>
      have : v = x := by simpa using e
      subst x
      cases h
      exact .here
    next =>
      cases e : take? v xs with
      | none => simp [e] at h
      | some zs =>
        simp [e] at h
        subst ys
        exact .there (by simpa using ‹¬(v == x) = true›) (ih e)
theorem checkOp_sound {op xs ys} (h : checkOp op xs = some ys) : Rule op xs ys := by
  cases op with
  | fresh v =>
    simp only [checkOp] at h
    split at h
    next => contradiction
    next hn => cases h; exact .fresh hn
  | copy => simp [checkOp] at h; subst ys; exact .copy
  | drop v => exact .drop (take_sound h)
  | move w v =>
    simp only [checkOp] at h
    split at h
    next => contradiction
    next hn =>
      cases e : take? v xs with
      | none => simp [e] at h
      | some zs =>
        simp [e] at h
        subst ys
        exact .move hn (take_sound e)
/-- Runtime register selection, with identities distinct from static ValueIds. -/
inductive Pick : Value → List Value → List Nat → Nat → List Value → List Nat → Prop where
  | here : Pick v (v :: vs) (i :: is) i vs is
  | there : v ≠ w → Pick v vs is i ws js → Pick v (w :: vs) (j :: is) i (w :: ws) (j :: js)
def Matches (vs : List Value) (ids : List Nat) : Prop := vs.length = ids.length
structure Safe (ids retired : List Nat) (next : Nat) : Prop where
  unique : ids.Nodup
  retiredUnique : retired.Nodup
  below : ∀ i ∈ ids, i < next
  retiredBelow : ∀ i ∈ retired, i < next
  separated : ∀ i ∈ ids, i ∉ retired
  complete : ∀ i, i < next → i ∈ ids ∨ i ∈ retired
/-- Independent resource semantics: no checker result occurs in these constructors. -/
inductive Exec : Op → List Value → List Nat → List Nat → Nat →
    List Value → List Nat → List Nat → Nat → Prop where
  | fresh : v ∉ vs → Exec (.fresh v) vs ids dead n (v :: vs) (n :: ids) dead (n + 1)
  | move : w ∉ vs → Pick v vs ids i ws js →
      Exec (.move w v) vs ids dead n (w :: ws) (i :: js) dead n
  | drop : Pick v vs ids i ws js → Exec (.drop v) vs ids dead n ws js (i :: dead) n
  | copy : Exec .copy vs ids dead n vs ids dead n
theorem take_deterministic (h : Take v vs ws) (h' : Take v vs ws') : ws = ws' := by
  induction h generalizing ws' with
  | here => cases h' with
    | here => rfl
    | there ne _ => exact False.elim (ne rfl)
  | there ne h ih => cases h' with
    | here => exact False.elim (ne rfl)
    | there _ ht => exact congrArg (_ :: ·) (ih ht)
theorem pick_static (h : Pick v vs ids i ws js) : Take v vs ws := by
  induction h with
  | here => exact .here
  | there ne h ih => exact .there ne ih
/-- Execution agrees with the declarative context, not merely token counts. -/
theorem exec_context (hr : Rule op vs out)
    (he : Exec op vs ids dead n ws js dead' n') : ws = out := by
  cases hr with
  | fresh hn => cases he; rfl
  | copy => cases he; rfl
  | move hn ht => cases he with
    | move _ hp => exact congrArg (_ :: ·) (take_deterministic (pick_static hp) ht)
  | drop ht => cases he with
    | drop hp => exact take_deterministic (pick_static hp) ht

theorem pick_perm (h : Pick v vs ids i ws js) : ids.Perm (i :: js) := by
  induction h with
  | here => exact .refl _
  | there ne h ih => exact (ih.cons _).trans (List.Perm.swap _ _ _)
theorem pick_matches (h : Pick v vs ids i ws js) (hm : Matches vs ids) : Matches ws js := by
  induction h with
  | here => simpa [Matches] using hm
  | there ne h ih =>
    have hh := ih (by simpa [Matches] using hm)
    simpa [Matches] using hh
theorem pick_exists (h : Take v vs ws) (hm : Matches vs ids) :
    ∃ i js, Pick v vs ids i ws js := by
  induction h generalizing ids with
  | here =>
    cases ids with
    | nil => simp [Matches] at hm
    | cons i ids => exact ⟨i, ids, .here⟩
  | there ne h ih =>
    cases ids with
    | nil => simp [Matches] at hm
    | cons i ids =>
      obtain ⟨j, js, hp⟩ := ih (by simpa [Matches] using hm)
      exact ⟨j, i :: js, .there ne hp⟩
theorem rule_progress (h : Rule op vs ws) (hm : Matches vs ids) :
    ∃ js dead' n', Exec op vs ids dead n ws js dead' n' := by
  cases h with
  | fresh hn => exact ⟨_, _, _, .fresh hn⟩
  | copy => exact ⟨_, _, _, .copy⟩
  | move hn ht =>
    obtain ⟨i, js, hp⟩ := pick_exists ht hm
    exact ⟨_, _, _, .move hn hp⟩
  | drop ht =>
    obtain ⟨i, js, hp⟩ := pick_exists ht hm
    exact ⟨_, _, _, .drop hp⟩
theorem safe_perm (h : Safe ids dead n) (hp : ids.Perm js) : Safe js dead n := by
  constructor
  · exact hp.nodup_iff.mp h.unique
  · exact h.retiredUnique
  · intro i hi; exact h.below i (hp.mem_iff.mpr hi)
  · exact h.retiredBelow
  · intro i hi; exact h.separated i (hp.mem_iff.mpr hi)
  · intro i hi
    exact (h.complete i hi).imp_left (fun hh => hp.mem_iff.mp hh)
theorem exec_preserves (h : Exec op vs ids dead n ws js dead' n')
    (hm : Matches vs ids) (hs : Safe ids dead n) : Matches ws js ∧ Safe js dead' n' := by
  cases h with
  | fresh hn =>
    constructor
    · simpa [Matches] using hm
    · constructor
      · simp only [List.nodup_cons]; exact ⟨by intro hn; have := hs.below _ hn; omega, hs.unique⟩
      · exact hs.retiredUnique
      · intro i hi; simp only [List.mem_cons] at hi; rcases hi with rfl | hi
        · omega
        · have := hs.below i hi; omega
      · intro i hi; have := hs.retiredBelow i hi; omega
      · intro i hi hd; simp only [List.mem_cons] at hi; rcases hi with rfl | hi
        · have := hs.retiredBelow _ hd; omega
        · exact hs.separated i hi hd
      · intro i hi
        by_cases he : i = n
        · exact .inl (by simp [he])
        · have hh := hs.complete i (by omega)
          exact hh.imp_left (List.mem_cons_of_mem _)
  | move hn hp =>
    constructor
    · simpa [Matches] using pick_matches hp hm
    · exact safe_perm hs (pick_perm hp)
  | drop hp =>
    have hh := safe_perm hs (pick_perm hp)
    constructor
    · exact pick_matches hp hm
    · constructor
      · exact (List.nodup_cons.mp hh.unique).2
      · exact List.nodup_cons.mpr ⟨hh.separated _ (by simp), hh.retiredUnique⟩
      · intro j hj; exact hh.below j (by simp [hj])
      · intro j hj; simp only [List.mem_cons] at hj; rcases hj with rfl | hj
        · exact hh.below _ (by simp)
        · exact hh.retiredBelow j hj
      · intro j hj hd; simp only [List.mem_cons] at hd; rcases hd with rfl | hd
        · exact (List.nodup_cons.mp hh.unique).1 hj
        · exact hh.separated j (by simp [hj]) hd
      · intro j hj
        rcases hh.complete j hj with hl | hd
        · simp only [List.mem_cons] at hl
          rcases hl with rfl | hl
          · exact .inr (by simp)
          · exact .inl hl
        · exact .inr (by simp [hd])
  | copy => exact ⟨hm, hs⟩
theorem take_subset (h : Take v vs ws) : ∀ w ∈ ws, w ∈ vs := by
  induction h with
  | here => intro w hw; exact List.mem_cons_of_mem _ hw
  | there ne h ih =>
    intro w hw
    simp only [List.mem_cons] at hw ⊢
    exact hw.imp_right (ih w)
theorem take_nodup (h : Take v vs ws) (hu : vs.Nodup) : ws.Nodup := by
  induction h with
  | here => exact (List.nodup_cons.mp hu).2
  | there ne h ih =>
    obtain ⟨hn, ht⟩ := List.nodup_cons.mp hu
    exact List.nodup_cons.mpr ⟨fun hw => hn (take_subset h _ hw), ih ht⟩
theorem exec_registers (h : Exec op vs ids dead n ws js dead' n') (hu : vs.Nodup) : ws.Nodup := by
  cases h with
  | fresh hn => exact List.nodup_cons.mpr ⟨hn, hu⟩
  | copy => exact hu
  | move hn hp =>
    exact List.nodup_cons.mpr ⟨fun hw => hn (take_subset (pick_static hp) _ hw), take_nodup (pick_static hp) hu⟩
  | drop hp => exact take_nodup (pick_static hp) hu

/-- All source arguments are selected before any destination is rebound. -/
inductive Route : List Value → List Value → List Nat → List Nat → Prop where
  | nil : Route [] [] [] []
  | cons : Pick v vs ids i ws js → Route args ws js out → Route (v :: args) vs ids (i :: out)
inductive Transfer : List Value → List Value → Prop where
  | nil : Transfer [] []
  | cons : Take v vs ws → Transfer args ws → Transfer (v :: args) vs
def checkTransfer (args : List Value) (vs : List Value) : Bool :=
  match args with
  | [] => vs.isEmpty
  | v :: args => match take? v vs with
    | none => false
    | some ws => checkTransfer args ws
theorem transfer_sound {args vs} (h : checkTransfer args vs = true) : Transfer args vs := by
  induction args generalizing vs with
  | nil => simp [checkTransfer, List.isEmpty_iff] at h; subst vs; exact .nil
  | cons v args ih =>
    cases he : take? v vs with
    | none => simp [checkTransfer, he] at h
    | some ws => exact .cons (take_sound he) (ih (by simpa [checkTransfer, he] using h))
theorem route_progress (h : Transfer args vs) (hm : Matches vs ids) :
    ∃ out, Route args vs ids out := by
  induction h generalizing ids with
  | nil =>
    have : ids = [] := by simpa [Matches] using hm.symm
    subst ids
    exact ⟨[], .nil⟩
  | cons ht h ih =>
    obtain ⟨i, js, hp⟩ := pick_exists ht hm
    obtain ⟨out, hr⟩ := ih (pick_matches hp hm)
    exact ⟨i :: out, .cons hp hr⟩
theorem route_perm (h : Route args vs ids out) : ids.Perm out := by
  induction h with
  | nil => exact .nil
  | cons hp hr ih => exact (pick_perm hp).trans (ih.cons _)
theorem route_length (h : Route args vs ids out) : args.length = out.length := by
  induction h with
  | nil => rfl
  | cons hp hr ih => simp [ih]
theorem edge_preserves (h : Route args vs ids out) (hs : Safe ids dead n)
    (arity : params.length = args.length) : Matches params out ∧ Safe out dead n := by
  exact ⟨arity.trans (route_length h), safe_perm hs (route_perm h)⟩
/-- Edges include backedges, with no iteration bound; a branch executes only one edge. -/
inductive Step : (List Value × List Nat × List Nat × Nat) →
    (List Value × List Nat × List Nat × Nat) → Prop where
  | instruction : Exec op vs ids dead n ws js dead' n' →
      Step (vs, ids, dead, n) (ws, js, dead', n')
  | edge : Route args vs ids out → params.length = args.length → params.Nodup →
      Step (vs, ids, dead, n) (params, out, dead, n)
def Invariant (s : List Value × List Nat × List Nat × Nat) : Prop :=
  Matches s.1 s.2.1 ∧ Safe s.2.1 s.2.2.1 s.2.2.2 ∧ s.1.Nodup
inductive Prefix : (List Value × List Nat × List Nat × Nat) →
    (List Value × List Nat × List Nat × Nat) → Prop where
  | refl : Prefix s s
  | next : Prefix s t → Step t u → Prefix s u
theorem step_preserves (h : Step s t) (hi : Invariant s) : Invariant t := by
  cases h with
  | instruction he =>
    have hh := exec_preserves he hi.1 hi.2.1
    exact ⟨hh.1, hh.2, exec_registers he hi.2.2⟩
  | edge hr ha hu =>
    have hh := edge_preserves hr hi.2.1 ha
    exact ⟨hh.1, hh.2, hu⟩
theorem finite_prefix_safety (h : Prefix s t) (hi : Invariant s) : Invariant t := by
  induction h with
  | refl => exact hi
  | next hp hs ih => exact step_preserves hs ih
theorem no_consumed_reuse (h : Prefix s t) (hi : Invariant s) :
    ∀ i ∈ t.2.1, i ∉ t.2.2.1 := (finite_prefix_safety h hi).2.1.separated
theorem return_complete (h : Route returned vs ids out) : ids.Perm out := route_perm h
end Ownership

namespace Ownership
/-- The positional runtime environment is a bijection between live registers and
live identities: neither projection duplicates or omits an element. -/
theorem identity_correspondence (hi : Invariant s) :
    (s.1.zip s.2.1).map Prod.fst = s.1 ∧
    (s.1.zip s.2.1).map Prod.snd = s.2.1 ∧
    ((s.1.zip s.2.1).map Prod.fst).Nodup ∧
    ((s.1.zip s.2.1).map Prod.snd).Nodup := by
  have keys := List.map_fst_zip (Nat.le_of_eq hi.1)
  have vals := List.map_snd_zip (Nat.le_of_eq hi.1.symm)
  refine ⟨keys, vals, ?_, ?_⟩
  · rw [keys]; exact hi.2.2
  · rw [vals]; exact hi.2.1.unique
end Ownership

namespace Ownership
theorem no_double_consumption (h : Prefix s t) (hi : Invariant s) : t.2.2.1.Nodup :=
  (finite_prefix_safety h hi).2.1.retiredUnique
end Ownership
