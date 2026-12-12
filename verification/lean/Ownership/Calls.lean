import Ownership.Machine

/-! Frame-scoped resource transfer for direct calls.  Static registers are local
 to frames; dynamic identities and the allocation counter are global. -/
namespace Ownership.Calls

/-- Selecting only call arguments leaves the caller's other registers intact. -/
inductive Split : List Value → List Value → List Nat →
    List Nat → List Value → List Nat → Prop where
  | nil : Split [] vs ids [] vs ids
  | cons : Pick v vs ids i ws js → Split args ws js out rest saved →
      Split (v :: args) vs ids (i :: out) rest saved

def split? : List Value → List Value → Option (List Value)
  | [], vs => some vs
  | v :: args, vs => (take? v vs).bind (split? args)

inductive SplitRule : List Value → List Value → List Value → Prop where
  | nil : SplitRule [] vs vs
  | cons : Take v vs ws → SplitRule args ws rest → SplitRule (v :: args) vs rest

theorem split_sound (h : split? args vs = some rest) : SplitRule args vs rest := by
  induction args generalizing vs with
  | nil => simp [split?] at h; subst rest; exact .nil
  | cons v args ih =>
    cases he : take? v vs with
    | none => simp [split?, he] at h
    | some ws => exact .cons (take_sound he) (ih (by simpa [split?, he] using h))

theorem split_progress (h : SplitRule args vs rest) (hm : Matches vs ids) :
    ∃ out saved, Split args vs ids out rest saved := by
  induction h generalizing ids with
  | nil => exact ⟨[], ids, .nil⟩
  | cons ht hs ih =>
    obtain ⟨i, js, hp⟩ := pick_exists ht hm
    obtain ⟨out, saved, split⟩ := ih (pick_matches hp hm)
    exact ⟨i :: out, saved, .cons hp split⟩

theorem split_perm (h : Split args vs ids out rest saved) : ids.Perm (out ++ saved) := by
  induction h with
  | nil => exact .refl _
  | cons hp hs ih => exact (pick_perm hp).trans (ih.cons _)

theorem split_matches (h : Split args vs ids out rest saved) (hm : Matches vs ids) :
    args.length = out.length ∧ Matches rest saved := by
  induction h with
  | nil => exact ⟨rfl, hm⟩
  | cons hp hs ih =>
    have hh := ih (pick_matches hp hm)
    exact ⟨by simpa using hh.1, hh.2⟩

/-- Retired identities and the counter belong to the entire stack. -/
structure Frame where
  live : List Value
  ids : List Nat
  deriving Repr

def savedIds (stack : List Frame) := stack.flatMap Frame.ids

def FrameOK (f : Frame) : Prop := Matches f.live f.ids ∧ f.live.Nodup

def StackOK (stack : List Frame) : Prop := ∀ f ∈ stack, FrameOK f

structure State where
  current : Frame
  stack : List Frame
  retired : List Nat
  next : Nat

def Invariant (s : State) : Prop :=
  FrameOK s.current ∧ StackOK s.stack ∧
    Safe (s.current.ids ++ savedIds s.stack) s.retired s.next

/-- Resource effects, separated from static register names and control flow. -/
inductive Effect : List Nat → List Nat → Nat → List Nat → List Nat → Nat → Prop where
  | fresh : Effect ids dead n (n :: ids) dead (n + 1)
  | perm : ids.Perm out → Effect ids dead n out dead n
  | drop : ids.Perm (i :: out) → Effect ids dead n out (i :: dead) n

theorem exec_effect (h : Exec op vs ids dead n ws js dead' n') :
    Effect ids dead n js dead' n' := by
  cases h with
  | fresh => exact .fresh
  | move _ hp => exact .perm (pick_perm hp)
  | drop hp => exact .drop (pick_perm hp)
  | copy => exact .perm (.refl _)

/-- Other frames' identities remain present through each local operation. -/
theorem effect_append (h : Effect ids dead n out dead' n') :
    Effect (ids ++ saved) dead n (out ++ saved) dead' n' := by
  cases h with
  | fresh => exact .fresh
  | perm hp => exact .perm (hp.append_right _)
  | drop hp => exact .drop (hp.append_right _)

theorem effect_safe (h : Effect ids dead n out dead' n') (hs : Safe ids dead n) :
    Safe out dead' n' := by
  cases h with
  | perm hp => exact safe_perm hs hp
  | fresh =>
    constructor
    · exact List.nodup_cons.mpr ⟨by intro hi; have := hs.below _ hi; omega, hs.unique⟩
    · exact hs.retiredUnique
    · intro i hi; rcases List.mem_cons.mp hi with rfl | hi
      · omega
      · have := hs.below i hi; omega
    · intro i hi; have := hs.retiredBelow i hi; omega
    · intro i hi hd; rcases List.mem_cons.mp hi with rfl | hi
      · have := hs.retiredBelow _ hd; omega
      · exact hs.separated i hi hd
    · intro i hi
      by_cases he : i = n
      · exact .inl (by simp [he])
      · exact (hs.complete i (by omega)).imp_left (List.mem_cons_of_mem _)
  | drop hp =>
    have hh := safe_perm hs hp
    constructor
    · exact (List.nodup_cons.mp hh.unique).2
    · exact List.nodup_cons.mpr ⟨hh.separated _ (by simp), hh.retiredUnique⟩
    · intro i hi; exact hh.below i (by simp [hi])
    · intro i hi; rcases List.mem_cons.mp hi with rfl | hi
      · exact hh.below _ (by simp)
      · exact hh.retiredBelow i hi
    · intro i hi hd; rcases List.mem_cons.mp hd with rfl | hd
      · exact (List.nodup_cons.mp hh.unique).1 hi
      · exact hh.separated i (by simp [hi]) hd
    · intro i hi; rcases hh.complete i hi with hl | hd
      · rcases List.mem_cons.mp hl with rfl | hl
        · exact .inr (by simp)
        · exact .inl hl
      · exact .inr (by simp [hd])

/-- Calls do not allocate identities or retire transferred arguments. Returns
 rename the result into the caller frame; they do not clone it. -/
inductive Step : State → State → Prop where
  | instruction : Exec op vs ids dead n ws js dead' n' →
      Step ⟨⟨vs, ids⟩, stack, dead, n⟩ ⟨⟨ws, js⟩, stack, dead', n'⟩
  | edge : Route args vs ids out → params.length = args.length → params.Nodup →
      Step ⟨⟨vs, ids⟩, stack, dead, n⟩ ⟨⟨params, out⟩, stack, dead, n⟩
  | call : Split args vs ids out rest saved →
      params.length = args.length → params.Nodup →
      Step ⟨⟨vs, ids⟩, stack, dead, n⟩
        ⟨⟨params, out⟩, ⟨rest, saved⟩ :: stack, dead, n⟩
  | ret : Route result vs ids out →
      destinations.length = result.length → (destinations ++ caller).Nodup →
      Step ⟨⟨vs, ids⟩, ⟨caller, saved⟩ :: stack, dead, n⟩
        ⟨⟨destinations ++ caller, out ++ saved⟩, stack, dead, n⟩

theorem split_registers (h : Split args vs ids out rest saved) (hu : vs.Nodup) :
    rest.Nodup := by
  induction h with
  | nil => exact hu
  | cons hp hs ih => exact ih (take_nodup (pick_static hp) hu)

theorem exec_matches (h : Exec op vs ids dead n ws js dead' n')
    (hm : Matches vs ids) : Matches ws js := by
  cases h with
  | fresh => simpa [Matches] using hm
  | move _ hp => simpa [Matches] using pick_matches hp hm
  | drop hp => exact pick_matches hp hm
  | copy => exact hm

theorem step_preserves (h : Step s t) (hi : Invariant s) : Invariant t := by
  cases h with
  | instruction he =>
    exact ⟨⟨exec_matches he hi.1.1, exec_registers he hi.1.2⟩, hi.2.1,
      effect_safe (effect_append (exec_effect he)) hi.2.2⟩
  | edge hr ha hu =>
    exact ⟨⟨ha.trans (route_length hr), hu⟩, hi.2.1,
      safe_perm hi.2.2 ((route_perm hr).append_right _)⟩
  | call hs ha hu =>
    have hm := split_matches hs hi.1.1
    refine ⟨⟨ha.trans hm.1, hu⟩, ?_, ?_⟩
    · intro f hf
      rcases List.mem_cons.mp hf with rfl | hf
      · exact ⟨hm.2, split_registers hs hi.1.2⟩
      · exact hi.2.1 f hf
    · simpa [savedIds, List.append_assoc] using
        safe_perm hi.2.2 ((split_perm hs).append_right (savedIds _))
  | ret hr ha hu =>
    have caller := hi.2.1 _ (List.mem_cons_self)
    refine ⟨⟨?_, hu⟩, ?_, ?_⟩
    · dsimp [Matches] at *
      simp only [List.length_append]
      rw [ha, route_length hr, caller.1]
    · intro f hf; exact hi.2.1 f (List.mem_cons_of_mem _ hf)
    · simpa [savedIds, List.append_assoc] using
        safe_perm hi.2.2 ((route_perm hr).append_right (_ ++ savedIds _))


inductive Cmd where
  | inst (i : Inst)
  | call (dst : Nat × Ty) (function : Nat) (args : List Nat)
  deriving Repr

def Cmd.definition : Cmd → Nat × Ty
  | .inst i => i.definition
  | .call dst _ _ => dst

/-- A declaration-only view reuses the v1 local SSA/type/CFG structure proof.
 It has exactly the same definitions, parameters, edges and return types. -/
def declaration (p : Nat × Ty) : Inst := match p.2 with
  | .unit => .unit p.1 | .bool => .boolean p.1 | .owner => .fresh p.1

structure Block where
  label : Nat
  params : List (Nat × Ty)
  code : List Cmd
  term : Term
  deriving Repr

structure Function where
  result : Ty
  blocks : List Block
  deriving Repr

abbrev Module := List Function

def Block.view (b : Block) : Ownership.Block :=
  ⟨b.label, b.params, b.code.map (declaration ∘ Cmd.definition), b.term⟩
def Function.view (f : Function) : Program := ⟨f.result, f.blocks.map Block.view⟩

def resultNames (dst : Nat × Ty) : List Nat := if dst.2 == .owner then [dst.1] else []

def argumentOwners (env : List (Nat × Ty)) (args : List Nat) : List Nat :=
  args.filter (fun v => lookup env v == some .owner)

def cmdTyped (m : Module) (env : List (Nat × Ty)) : Cmd → Bool
  | .inst i => instTyped env i
  | .call dst target args => match m[target]? with
    | none => false
    | some f => match f.blocks[0]? with
      | none => false
      | some b => dst.2 == f.result &&
          args.map (lookup env) == b.params.map (fun p => some p.2)

def codeTyped (m : Module) : List (Nat × Ty) → List Cmd → Bool
  | _, [] => true
  | env, cmd :: code => cmdTyped m env cmd &&
      codeTyped m (env ++ [cmd.definition]) code

/-- Checking the entire finite table does not unfold recursive calls. -/
def structureOK (m : Module) : Bool := !m.isEmpty && m.all fun f =>
  Ownership.structureOK f.view && f.blocks.all (fun b => codeTyped m b.params b.code)

/-- Static call contracts include exact owner arity and a real entry. Type
 checking is independent; these extra decidable checks expose proof obligations
 without assuming that a recursive callee terminates. -/
def callEntry (m : Module) (target : Nat) : Option Block :=
  (m[target]?).bind (fun f => f.blocks[0]?)

def checkCode (m : Module) : List Cmd → List (Nat × Ty) → List Nat → Option (List Nat)
  | [], _, live => some live
  | .inst i :: code, env, live =>
      (checkOp i.erase live).bind (checkCode m code (env ++ [i.definition]))
  | .call dst target args :: code, env, live => do
      let entry ← callEntry m target
      let rest ← split? (argumentOwners env args) live
      if !cmdTyped m env (.call dst target args) || (owners entry.params).length != (argumentOwners env args).length ||
          !decide ((owners entry.params).Nodup) ||
          !decide ((resultNames dst ++ rest).Nodup) then none
      else checkCode m code (env ++ [dst]) (resultNames dst ++ rest)

/-- Declarative signature matching uses typed membership, not checker Booleans. -/
def CallSignature (m : Module) (env : List (Nat × Ty)) (dst : Nat × Ty)
    (target : Nat) (args : List Nat) : Prop :=
  ∃ f b, m[target]? = some f ∧ f.blocks[0]? = some b ∧
    dst.2 = f.result ∧ ArgsTyping env args b.params

theorem signature_sound (h : cmdTyped m env (.call dst target args) = true) :
    CallSignature m env dst target args := by
  cases hf : m[target]? with
  | none => simp [cmdTyped, hf] at h
  | some f =>
    cases hb : f.blocks[0]? with
    | none => simp [cmdTyped, hf, hb] at h
    | some b =>
      have hh := Bool.and_eq_true_iff.mp (by simpa only [cmdTyped, hf, hb] using h)
      refine ⟨f, b, hf, hb, (beq_iff_eq).mp hh.1, ?_⟩
      have he : args.map (lookup env) = b.params.map (fun p => some p.2) :=
        (beq_iff_eq).mp hh.2
      generalize b.params = params at *
      clear h hh hb hf
      induction args generalizing params with
      | nil => cases params with
        | nil => exact .nil
        | cons => simp at he
      | cons v vs ih =>
        cases params with
        | nil => simp at he
        | cons param ps =>
          simp only [List.map_cons, List.cons.injEq] at he
          exact .cons (lookup_hasType he.1) (ih ps he.2)

inductive Rules (m : Module) : List Cmd → List (Nat × Ty) → List Nat → List Nat → Prop where
  | nil : Rules m [] env live live
  | inst : Rule i.erase live mid → Rules m code (env ++ [i.definition]) mid out →
      Rules m (.inst i :: code) env live out
  | call : CallSignature m env dst target args → callEntry m target = some entry →
      SplitRule (argumentOwners env args) live rest →
      (owners entry.params).length = (argumentOwners env args).length →
      (owners entry.params).Nodup → (resultNames dst ++ rest).Nodup →
      Rules m code (env ++ [dst]) (resultNames dst ++ rest) out →
      Rules m (.call dst target args :: code) env live out

theorem code_sound (h : checkCode m code env live = some out) : Rules m code env live out := by
  induction code generalizing env live with
  | nil => simp [checkCode] at h; subst out; exact .nil
  | cons cmd code ih =>
    cases cmd with
    | inst i =>
      cases he : checkOp i.erase live with
      | none => simp [checkCode, he] at h
      | some mid => exact .inst (checkOp_sound he) (ih (by simpa [checkCode, he] using h))
    | call dst target args =>
      cases hb : callEntry m target with
      | none => simp [checkCode, hb] at h
      | some entry =>
        cases hs : split? (argumentOwners env args) live with
        | none => simp [checkCode, hb, hs] at h
        | some rest =>
          simp only [checkCode, hb, hs, Option.bind_eq_bind, Option.bind_some] at h
          split at h
          next => contradiction
          next hn =>
            have facts : cmdTyped m env (.call dst target args) = true ∧
                (owners entry.params).length = (argumentOwners env args).length ∧
                (owners entry.params).Nodup ∧ (resultNames dst ++ rest).Nodup := by
              simp only [Bool.or_eq_true, Bool.not_eq_true',
                bne_iff_ne, decide_eq_false_iff_not, not_or] at hn
              exact ⟨(by cases he : cmdTyped m env (.call dst target args) <;> simp_all), Classical.not_not.mp hn.1.1.2,
                Classical.not_not.mp hn.1.2, Classical.not_not.mp hn.2⟩
            exact .call (signature_sound facts.1) hb (split_sound hs) facts.2.1 facts.2.2.1 facts.2.2.2 (ih h)

/-- The declaration view has the same final environment as source commands. -/
theorem declaration_definition (p : Nat × Ty) : (declaration p).definition = p := by
  cases p with | mk n t => cases t <;> rfl

def blockCheck (m : Module) (f : Function) (b : Block) : Bool :=
  match checkCode m b.code b.params (owners b.params) with
  | none => false
  | some live => termCheck f.view b.term live

def accepted (m : Module) : Bool := structureOK m && m.all fun f =>
  f.blocks.all (blockCheck m f)

def BlockRule (m : Module) (f : Function) (b : Block) : Prop :=
  ∃ out, Rules m b.code b.params (owners b.params) out ∧ TermRule f.view b.term out

theorem block_sound (h : blockCheck m f b = true) : BlockRule m f b := by
  cases he : checkCode m b.code b.params (owners b.params) with
  | none => simp [blockCheck, he] at h
  | some out => exact ⟨out, code_sound he, term_sound (by simpa [blockCheck, he] using h)⟩

def ReturnType (f : Function) : Term → Prop
  | .ret v => lookup f.view.env v = some f.result
  | _ => True

def ModuleRule (m : Module) : Prop :=
  ∀ f ∈ m, WellFormed f.view ∧ ∀ b ∈ f.blocks, BlockRule m f b ∧ ReturnType f b.term

theorem checker_sound (h : accepted m = true) : ModuleRule m := by
  have hh := Bool.and_eq_true_iff.mp h
  intro f hf
  have hs := List.all_eq_true.mp (Bool.and_eq_true_iff.mp hh.1).2 f hf
  have hc := List.all_eq_true.mp hh.2 f hf
  have structural := (Bool.and_eq_true_iff.mp hs).1
  refine ⟨structure_wellFormed structural, ?_⟩
  intro b hb
  refine ⟨block_sound (List.all_eq_true.mp hc b hb), ?_⟩
  have mem : b.view ∈ f.view.blocks := List.mem_map.mpr ⟨b, hb, rfl⟩
  obtain ⟨idx, hidx⟩ := List.mem_iff_getElem?.mp mem
  have ht := ((Ownership.structure_sound structural).blocks b.view idx hidx).2.2
  cases he : b.term with
  | ret v =>
    change TermTyping f.view b.view.definitions b.term at ht
    rw [he] at ht
    cases ht with
    | ret hv =>
      exact block_local_lookup_global (Ownership.structure_sound structural) mem
        (lookup_of_hasType (by
          exact ((block_definitions_sublist mem).map Prod.fst).nodup
            (Ownership.structure_sound structural).unique) hv)
  | trap => trivial
  | exit => trivial
  | br => trivial
  | cond => trivial

/-- Code, type context and live register names are scoped by a frame. -/
structure Activation where
  function : Function
  code : List Cmd
  env : List (Nat × Ty)
  term : Term
  live : List Nat
  ids : List Nat

def Activation.frame (a : Activation) : Frame := ⟨a.live, a.ids⟩

structure Suspended where
  caller : Activation
  destination : Nat × Ty

structure Machine where
  active : Activation
  stack : List Suspended
  retired : List Nat
  next : Nat

def Machine.resources (s : Machine) : State :=
  ⟨s.active.frame, s.stack.map (fun f => f.caller.frame), s.retired, s.next⟩

def Ready (m : Module) (a : Activation) : Prop := a.function ∈ m ∧
  (∃ out, Rules m a.code a.env a.live out ∧ TermRule a.function.view a.term out) ∧
  Targets a.function.view a.term ∧ ReturnType a.function a.term

/-- A suspended continuation expects the callee's single result, if Linear. -/
def Waiting (m : Module) (stack : List Suspended) (result : Ty) : Prop :=
  match stack with
  | [] => True
  | s :: rest => s.destination.2 = result ∧
      (resultNames s.destination ++ s.caller.live).Nodup ∧ Ready m { s.caller with live := resultNames s.destination ++ s.caller.live, env := s.caller.env ++ [s.destination] } ∧
      Waiting m rest s.caller.function.result

def enter (f : Function) (b : Block) (ids : List Nat) : Activation :=
  ⟨f, b.code, b.params, b.term, owners b.params, ids⟩

def Returned (a : Activation) (v : Nat) : List Nat :=
  if lookup a.function.view.env v == some .owner then [v] else []

inductive MachineStep (m : Module) : Machine → Machine → Prop where
  | instruction {i : Inst} {f : Function} : Exec i.erase vs ids dead n ws js dead' n' →
      MachineStep m ⟨⟨f, .inst i :: code, env, term, vs, ids⟩, stack, dead, n⟩
        ⟨⟨f, code, env ++ [i.definition], term, ws, js⟩, stack, dead', n'⟩
  | edge {f : Function} {b : Block} : Chosen term e → f.blocks[e.target]? = some b →
      (owners b.params).length = (edgeOwners f.view e).length →
      (owners b.params).Nodup → Route (edgeOwners f.view e) vs ids out →
      MachineStep m ⟨⟨f, [], env, term, vs, ids⟩, stack, dead, n⟩
        ⟨enter f b out, stack, dead, n⟩
  | call {f callee : Function} {b : Block} : m[target]? = some callee → callee.blocks[0]? = some b →
      Split (argumentOwners env args) vs ids out rest saved →
      (owners b.params).length = (argumentOwners env args).length → (owners b.params).Nodup →
      MachineStep m ⟨⟨f, .call dst target args :: code, env, term, vs, ids⟩, stack, dead, n⟩
        ⟨enter callee b out, ⟨⟨f, code, env, term, rest, saved⟩, dst⟩ :: stack, dead, n⟩
  | ret {f : Function} {s : Suspended} :
      Route (if lookup f.view.env v == some .owner then [v] else []) vs ids out →
      (resultNames s.destination).length = (if lookup f.view.env v == some .owner then [v] else []).length →
      (resultNames s.destination ++ s.caller.live).Nodup →
      MachineStep m ⟨⟨f, [], env, .ret v, vs, ids⟩, s :: stack, dead, n⟩
        ⟨{s.caller with env := s.caller.env ++ [s.destination], live := resultNames s.destination ++ s.caller.live, ids := out ++ s.caller.ids}, stack, dead, n⟩

inductive Halt : Machine → Prop where
  | ret {f : Function} : Route (if lookup f.view.env v == some .owner then [v] else []) vs ids out →
      Halt ⟨⟨f, [], env, .ret v, vs, ids⟩, [], dead, n⟩
  | trap {f : Function} : Halt ⟨⟨f, [], env, .trap, vs, ids⟩, stack, dead, n⟩
  | exit {f : Function} : Halt ⟨⟨f, [], env, .exit, vs, ids⟩, stack, dead, n⟩

theorem machine_resources {s t : Machine} (h : MachineStep m s t) : Step s.resources t.resources := by
  cases h with
  | instruction he => exact .instruction he
  | edge hc hb ha hu hr => exact .edge hr ha hu
  | call hf hb hs ha hu => exact .call hs ha hu
  | ret hr ha hu => exact .ret hr ha hu


theorem enter_ready (hp : ModuleRule m) (hf : f ∈ m) (hb : b ∈ f.blocks) :
    Ready m (enter f b ids) := by
  have hh := hp f hf
  have mem : b.view ∈ f.view.blocks := List.mem_map.mpr ⟨b, hb, rfl⟩
  exact ⟨hf, (hh.2 b hb).1, hh.1 b.view mem, (hh.2 b hb).2⟩

theorem call_result (hc : CallSignature m env dst target args)
    (hf : m[target]? = some f) : dst.2 = f.result := by
  obtain ⟨callee, b, hcallee, hb, result, typed⟩ := hc
  rw [hf] at hcallee
  cases hcallee
  exact result

theorem callEntry_eq (hf : m[target]? = some f) (hb : f.blocks[0]? = some b) :
    callEntry m target = some b := by simp [callEntry, hf, hb]


theorem ready_preserved {s t : Machine} (h : MachineStep m s t)
    (hr : Ready m s.active) (hw : Waiting m s.stack s.active.function.result)
    (hp : ModuleRule m) : Ready m t.active ∧ Waiting m t.stack t.active.function.result := by
  cases h with
  | instruction he =>
    obtain ⟨hf, ⟨out, rules, term⟩, targets, result⟩ := hr
    cases rules with
    | inst head tail =>
      have eq := exec_context head he
      subst_vars
      exact ⟨⟨hf, ⟨out, tail, term⟩, targets, result⟩, hw⟩
  | edge chosen hb ha hu route =>
    exact ⟨enter_ready hp hr.1 (List.mem_of_getElem? hb), hw⟩
  | call hf hb split ha hu =>
    obtain ⟨hcaller, ⟨out, rules, term⟩, targets, result⟩ := hr
    cases rules with
    | call typed entry sr arity unique fresh tail =>
      have entryEq := Option.some.inj (entry.symm.trans (callEntry_eq hf hb))
      cases entryEq
      -- Selection follows the independent declarative split uniquely.
      have split_static : ∀ {args vs ids out rest saved},
          Split args vs ids out rest saved → SplitRule args vs rest := by
        intro args vs ids out rest saved hh
        induction hh with
        | nil => exact .nil
        | cons pick split ih => exact .cons (pick_static pick) ih
      have deterministic : ∀ {args vs rest rest'},
          SplitRule args vs rest → SplitRule args vs rest' → rest = rest' := by
        intro args vs rest rest' hh
        induction hh generalizing rest' with
        | nil => intro other; cases other; rfl
        | cons ht hs ih =>
          intro other
          cases other with
          | cons ht' hs' =>
            have eq := take_deterministic ht ht'
            subst_vars
            exact ih hs'
      have eq := deterministic sr (split_static split)
      subst_vars
      refine ⟨enter_ready hp (List.mem_of_getElem? hf) (List.mem_of_getElem? hb), ?_⟩
      exact ⟨call_result typed hf, fresh,
        ⟨hcaller, ⟨out, tail, term⟩, targets, result⟩, hw⟩
  | ret route arity unique =>
    exact ⟨hw.2.2.1, hw.2.2.2⟩

theorem return_arity (hr : ReturnType a.function (.ret v))
    (ht : dst.2 = a.function.result) :
    (resultNames dst).length = (Returned a v).length := by
  simp only [ReturnType] at hr
  simp only [Returned, resultNames, hr, ht, beq_iff_eq, Option.some.injEq]
  split <;> simp

theorem callEntry_exists (h : callEntry m target = some b) :
    ∃ f, m[target]? = some f ∧ f.blocks[0]? = some b := by
  cases he : m[target]? with
  | none => simp [callEntry, he] at h
  | some f => exact ⟨f, rfl, by simpa [callEntry, he] using h⟩

theorem block_of_view {f : Function} {index : Nat} {b : Ownership.Block} (h : f.view.blocks[index]? = some b) :
    ∃ block : Block, f.blocks[index]? = some block ∧ block.view = b := by
  simpa only [Function.view, List.getElem?_map, Option.map_eq_some_iff] using h

theorem machine_progress {s : Machine} (hr : Ready m s.active)
    (hw : Waiting m s.stack s.active.function.result)
    (hm : Matches s.active.live s.active.ids) :
    Halt s ∨ ∃ t, MachineStep m s t := by
  cases s with
  | mk a stack dead n =>
    obtain ⟨hf, ⟨out, rules, term⟩, targets, result⟩ := hr
    cases a with
    | mk f code env t vs ids =>
      cases code with
      | cons cmd code =>
        cases rules with
        | inst head tail =>
          obtain ⟨js, dead', n', he⟩ := rule_progress (dead := dead) (n := n) head hm
          exact .inr ⟨_, .instruction he⟩
        | call typed entry sr arity unique fresh tail =>
          obtain ⟨callee, he, hb⟩ := callEntry_exists entry
          obtain ⟨out, saved, split⟩ := split_progress sr hm
          exact .inr ⟨_, .call he hb split arity unique⟩
      | nil =>
        cases rules
        cases term with
        | trap => exact .inl .trap
        | exit => exact .inl .exit
        | ret ht =>
          obtain ⟨out, route⟩ := route_progress ht hm
          cases stack with
          | nil => exact .inl (.ret route)
          | cons saved rest =>
            exact .inr ⟨_, .ret route (return_arity (a := ⟨f, [], env, .ret _, vs, ids⟩) result hw.1) hw.2.1⟩
        | br ht =>
          obtain ⟨b, hb, ha, hu⟩ := targets _ .br
          obtain ⟨out, route⟩ := route_progress ht hm
          obtain ⟨block, he, eq⟩ := block_of_view hb
          subst b
          exact .inr ⟨_, .edge .br he ha hu route⟩
        | cond hy hn =>
          obtain ⟨b, hb, ha, hu⟩ := targets _ .yes
          obtain ⟨out, route⟩ := route_progress hy hm
          obtain ⟨block, he, eq⟩ := block_of_view hb
          subst b
          exact .inr ⟨_, .edge .yes he ha hu route⟩

inductive Execution (m : Module) : Machine → Machine → Prop where
  | refl : Execution m s s
  | next : Execution m s t → MachineStep m t u → Execution m s u

theorem finite_prefix_safety {s t : Machine} (run : Execution m s t)
    (hi : Invariant s.resources) (hr : Ready m s.active)
    (hw : Waiting m s.stack s.active.function.result) (hp : ModuleRule m) :
    Invariant t.resources ∧ Ready m t.active ∧ Waiting m t.stack t.active.function.result ∧
      (Halt t ∨ ∃ u, MachineStep m t u) := by
  have maintained : Invariant t.resources ∧ Ready m t.active ∧
      Waiting m t.stack t.active.function.result := by
    induction run with
    | refl => exact ⟨hi, hr, hw⟩
    | next run step ih =>
      have ready := ready_preserved step ih.2.1 ih.2.2 hp
      exact ⟨step_preserves (machine_resources step) ih.1, ready⟩
  exact ⟨maintained.1, maintained.2.1, maintained.2.2,
    machine_progress maintained.2.1 maintained.2.2 maintained.1.1.1⟩


def initial (f : Function) (b : Block) : Machine :=
  ⟨enter f b (List.range (owners b.params).length), [], [], (owners b.params).length⟩

theorem initial_invariant (hu : (owners b.params).Nodup) :
    Invariant (initial f b).resources := by
  have hs := Ownership.initial_safe _ hu
  refine ⟨⟨hs.1, hu⟩, ?_, ?_⟩
  · simp [StackOK, Machine.resources, initial]
  · simpa [initial, Machine.resources, enter, Activation.frame, savedIds] using hs.2.1

/-- Acceptance discharges the static premises for any regular function entry.
 The table is finite; execution length and recursion depth are unbounded. -/
theorem checked_execution_safe {index : Nat} {t : Machine} (ha : accepted m = true)
    (hf : m[index]? = some f) (hb : f.blocks[0]? = some b)
    (run : Execution m (initial f b) t) :
    Invariant t.resources ∧ Ready m t.active ∧ Waiting m t.stack t.active.function.result ∧
      (Halt t ∨ ∃ u, MachineStep m t u) := by
  have mem := List.mem_of_getElem? hf
  have hs := List.all_eq_true.mp
    (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp ha).1).2 f mem
  have structural := Ownership.structure_sound (Bool.and_eq_true_iff.mp hs).1
  have bm : b.view ∈ f.view.blocks :=
    List.mem_map.mpr ⟨b, List.mem_of_getElem? hb, rfl⟩
  exact finite_prefix_safety run
    (initial_invariant (block_owners_unique structural bm))
    (enter_ready (checker_sound ha) mem (List.mem_of_getElem? hb))
    trivial (checker_sound ha)

theorem no_consumed_reuse (run : Execution m s t) (hi : Invariant s.resources)
    (hr : Ready m s.active) (hw : Waiting m s.stack s.active.function.result)
    (hp : ModuleRule m) :
    ∀ i ∈ t.active.ids ++ savedIds (t.stack.map (fun f => f.caller.frame)),
      i ∉ t.retired :=
  (finite_prefix_safety run hi hr hw hp).1.2.2.separated

theorem no_double_consumption (run : Execution m s t) (hi : Invariant s.resources)
    (hr : Ready m s.active) (hw : Waiting m s.stack s.active.function.result)
    (hp : ModuleRule m) : t.retired.Nodup :=
  (finite_prefix_safety run hi hr hw hp).1.2.2.retiredUnique

/-- A normal entry return transfers all remaining owners and has no saved frames. -/
theorem checked_normal_return {index : Nat} {a : Activation} (ha : accepted m = true)
    (hf : m[index]? = some f) (hb : f.blocks[0]? = some b)
    (run : Execution m (initial f b) ⟨{a with code := [], term := .ret v}, [], dead, n⟩) :
    ∃ out, Route (Returned a v) a.live a.ids out ∧ a.ids.Perm out ∧ out.length ≤ 1 := by
  have safe := checked_execution_safe ha hf hb run
  rcases safe.2.2.2 with halt | ⟨next, step⟩
  · cases halt with
    | ret route =>
      refine ⟨_, route, route_perm route, ?_⟩
      have len := route_length route
      unfold Returned at len
      split at len <;> simp_all <;> omega
  · cases step with
    | edge chosen => cases chosen

/-- The v1 language is embedded without changing operations, names or CFG edges. -/
def embedBlock (b : Ownership.Block) : Block :=
  ⟨b.label, b.params, b.code.map Cmd.inst, b.term⟩
def embed (p : Program) : Function := ⟨p.result, p.blocks.map embedBlock⟩

theorem embed_environment (p : Program) : (embed p).view.env = p.env := by
  cases p with
  | mk result blocks =>
    induction blocks with
    | nil => rfl
    | cons b blocks ih =>
      simpa [embed, Function.view, Program.env, embedBlock, Block.view,
        Ownership.Block.definitions, List.map_map, Function.comp_def,
        Cmd.definition, declaration_definition] using congrArg
          (fun rest => b.definitions ++ rest) ih

theorem embed_code (code : List Inst) :
    checkCode m (code.map Cmd.inst) env live = Ownership.checkCode code live := by
  induction code generalizing env live with
  | nil => rfl
  | cons i code ih =>
    simp only [List.map_cons, checkCode, Ownership.checkCode]
    cases he : checkOp i.erase live with
    | none => rfl
    | some mid => exact ih

theorem embed_block (p : Program) (b : Ownership.Block) :
    blockCheck m (embed p) (embedBlock b) = Ownership.blockCheck p b := by
  simp only [blockCheck, embedBlock, embed_code, Ownership.blockCheck]
  cases hc : Ownership.checkCode b.code (owners b.params) with
  | none => rfl
  | some out =>
    cases b.term <;> simp [termCheck, edgeOwners, embed_environment]

/-- v1 resource steps embed with an empty continuation stack. -/
def embedResources (s : List Value × List Nat × List Nat × Nat) : State :=
  ⟨⟨s.1, s.2.1⟩, [], s.2.2.1, s.2.2.2⟩

theorem embed_step (h : Ownership.Step s t) : Step (embedResources s) (embedResources t) := by
  cases h with
  | instruction he => exact .instruction he
  | edge hr ha hu => exact .edge hr ha hu

end Ownership.Calls
