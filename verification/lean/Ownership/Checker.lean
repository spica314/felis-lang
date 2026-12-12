import Ownership.Model
namespace Ownership
inductive Ty where
  | unit | bool | owner
  deriving BEq, DecidableEq, Repr
instance : LawfulBEq Ty where
  eq_of_beq := by intro a b h; cases a <;> cases b <;> cases h <;> rfl
  rfl := by intro a; cases a <;> rfl
inductive Inst where
  | unit (dst : Nat) | boolean (dst : Nat) | fresh (dst : Nat)
  | move (dst src : Nat) | drop (dst src : Nat)
  deriving Repr
def Inst.definition : Inst → Nat × Ty
  | .unit d => (d, .unit)
  | .boolean d => (d, .bool)
  | .fresh d | .move d _ => (d, .owner)
  | .drop d _ => (d, .unit)
def Inst.erase : Inst → Op
  | .unit _ | .boolean _ => .copy
  | .fresh d => .fresh d
  | .move d s => .move d s
  | .drop _ s => .drop s
structure Edge where
  target : Nat
  args : List Nat
  deriving Repr
inductive Term where
  | ret (value : Nat) | trap | exit | br (edge : Edge)
  | cond (condition : Nat) (yes no : Edge)
  deriving Repr
structure Block where
  label : Nat
  params : List (Nat × Ty)
  code : List Inst
  term : Term
  deriving Repr
structure Program where
  result : Ty
  blocks : List Block
  deriving Repr
def lookup (env : List (Nat × Ty)) (v : Nat) : Option Ty :=
  (env.find? (fun p => p.1 == v)).map Prod.snd
def owners (env : List (Nat × Ty)) : List Nat :=
  (env.filter (fun p => p.2 == .owner)).map Prod.fst
def Block.definitions (b : Block) := b.params ++ b.code.map Inst.definition
def Program.env (p : Program) := p.blocks.flatMap Block.definitions
def instTyped (env : List (Nat × Ty)) : Inst → Bool
  | .move _ s | .drop _ s => lookup env s == some .owner
  | _ => true
def codeTyped : List (Nat × Ty) → List Inst → Bool
  | _, [] => true
  | env, i :: is => instTyped env i && codeTyped (env ++ [i.definition]) is
def edgeTyped (p : Program) (env : List (Nat × Ty)) (e : Edge) : Bool :=
  match p.blocks[e.target]? with
  | none => false
  | some b => e.args.map (lookup env) == b.params.map (fun v => some v.2)
def termTyped (p : Program) (env : List (Nat × Ty)) : Term → Bool
  | .ret v => lookup env v == some p.result
  | .trap | .exit => true
  | .br e => edgeTyped p env e
  | .cond c y n => lookup env c == some .bool && edgeTyped p env y && edgeTyped p env n
/-- Structural/type/SSA scope validation is separate from ownership checking.
The subset requires every operand to be local, using block parameters at joins. -/
def structureOK (p : Program) : Bool :=
  !p.blocks.isEmpty && decide ((p.env.map Prod.fst).Nodup) &&
  (p.blocks.zipIdx.all fun (b, n) => b.label == n && codeTyped b.params b.code &&
    termTyped p b.definitions b.term)
def checkCode : List Inst → List Nat → Option (List Nat)
  | [], live => some live
  | i :: is, live => (checkOp i.erase live).bind (checkCode is)
def edgeOwners (p : Program) (e : Edge) :=
  e.args.filter (fun v => lookup p.env v == some .owner)
def termCheck (p : Program) (t : Term) (live : List Nat) : Bool :=
  match t with
  | .trap | .exit => true
  | .ret v => checkTransfer (if lookup p.env v == some .owner then [v] else []) live
  | .br e => checkTransfer (edgeOwners p e) live
  | .cond _ y n => checkTransfer (edgeOwners p y) live && checkTransfer (edgeOwners p n) live
def blockCheck (p : Program) (b : Block) : Bool :=
  match checkCode b.code (owners b.params) with
  | none => false
  | some live => termCheck p b.term live
inductive Rules : List Inst → List Nat → List Nat → Prop where
  | nil : Rules [] live live
  | cons : Rule i.erase live mid → Rules is mid out → Rules (i :: is) live out
inductive TermRule (p : Program) : Term → List Nat → Prop where
  | trap : TermRule p .trap live
  | exit : TermRule p .exit live
  | ret : Transfer (if lookup p.env v == some .owner then [v] else []) live → TermRule p (.ret v) live
  | br : Transfer (edgeOwners p e) live → TermRule p (.br e) live
  | cond : Transfer (edgeOwners p y) live → Transfer (edgeOwners p n) live →
      TermRule p (.cond c y n) live
def BlockRule (p : Program) (b : Block) : Prop :=
  ∃ live, Rules b.code (owners b.params) live ∧ TermRule p b.term live
def ProgramRule (p : Program) : Prop := ∀ b ∈ p.blocks, BlockRule p b

theorem code_sound {code live out} (h : checkCode code live = some out) : Rules code live out := by
  induction code generalizing live with
  | nil => simp [checkCode] at h; subst out; exact .nil
  | cons i is ih =>
    cases he : checkOp i.erase live with
    | none => simp [checkCode, he] at h
    | some mid => exact .cons (checkOp_sound he) (ih (by simpa [checkCode, he] using h))
theorem term_sound {p t live} (h : termCheck p t live = true) : TermRule p t live := by
  cases t with
  | trap => exact .trap
  | exit => exact .exit
  | ret v => exact .ret (transfer_sound h)
  | br e => exact .br (transfer_sound h)
  | cond c y n =>
    have hh : checkTransfer (edgeOwners p y) live = true ∧ checkTransfer (edgeOwners p n) live = true := by
      simpa [termCheck] using h
    exact .cond (transfer_sound hh.1) (transfer_sound hh.2)
theorem block_sound {p b} (h : blockCheck p b = true) : BlockRule p b := by
  cases he : checkCode b.code (owners b.params) with
  | none => simp [blockCheck, he] at h
  | some live => exact ⟨live, code_sound he, term_sound (by simpa [blockCheck, he] using h)⟩
theorem checker_sound {p} (h : p.blocks.all (blockCheck p) = true) : ProgramRule p := by
  intro b hb
  exact block_sound ((List.all_eq_true.mp h) b hb)

/-- Every accepted normal instruction has an executable resource transition.
Structural SSA freshness is an independent premise for register names. -/
theorem accepted_instruction {op vs ws ids dead n}
    (hc : checkOp op vs = some ws) (hm : Matches vs ids) (hs : Safe ids dead n) :
    ∃ js dead' n', Exec op vs ids dead n ws js dead' n' ∧ Matches ws js ∧ Safe js dead' n' := by
  obtain ⟨js, dead', n', he⟩ := rule_progress (checkOp_sound hc) hm
  exact ⟨js, dead', n', he, exec_preserves he hm hs⟩
/-- Accepted transfers cannot duplicate identities, including permutations and backedges. -/
theorem accepted_edge {args vs ids dead n} (hc : checkTransfer args vs = true)
    (hm : Matches vs ids) (hs : Safe ids dead n) (ha : params.length = args.length) :
    ∃ out, Route args vs ids out ∧ Matches params out ∧ Safe out dead n := by
  obtain ⟨out, hr⟩ := route_progress (transfer_sound hc) hm
  exact ⟨out, hr, edge_preserves hr hs ha⟩
end Ownership
