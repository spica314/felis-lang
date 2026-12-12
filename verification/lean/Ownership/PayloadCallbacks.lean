/- Type-directed callback recipes. These are an abstract callback language, not
an unchecked summary of arbitrary Rust functions or FFI. -/
import Ownership.HeapSnapshot
namespace Ownership.PayloadCallbacks
open Ownership.PayloadTree Ownership.RcCopy

/-- Retain only copies an Rc handle right. It does not recursively clone the
referenced heap object. An opaque owning leaf has no implicit clone recipe. -/
inductive CloneCode where
  | copy
  | retain (schema : Nat)
  | pair (a b : CloneCode)
  | sum (a b : CloneCode)
  deriving DecidableEq, Repr

def CloneCode.type : CloneCode → Ty
  | .copy => .copy
  | .retain schema => .rc schema
  | .pair a b => .pair a.type b.type
  | .sum a b => .sum a.type b.type

def makeClone : Ty → Option CloneCode
  | .copy => some .copy
  | .opaque => none
  | .rc schema => some (.retain schema)
  | .pair a b => return .pair (← makeClone a) (← makeClone b)
  | .sum a b => return .sum (← makeClone a) (← makeClone b)

theorem cloneCode_cloneable (code : CloneCode) : cloneable code.type = true := by
  induction code <;> simp_all [CloneCode.type,cloneable]

theorem makeClone_type (made : makeClone ty = some code) : code.type = ty := by
  induction ty generalizing code with
  | copy | rc => cases made; rfl
  | «opaque» => simp [makeClone] at made
  | pair a b iha ihb | sum a b iha ihb =>
    cases ha : makeClone a with
    | none => simp [makeClone,ha] at made
    | some ca =>
      cases hb : makeClone b with
      | none => simp [makeClone,ha,hb] at made
      | some cb =>
        simp [makeClone,ha,hb] at made
        subst code
        simp [CloneCode.type,iha ha,ihb hb]

/-- Both alternatives are checked, irrespective of the selected runtime tag. -/
def runClone (code : CloneCode) (v : Val) (n : Nat) : Option (Val × Nat) :=
  if code.type = typeOf v then clone v n else none

theorem runClone_sound (done : runClone code v n = some (w,k)) :
    code.type = typeOf v ∧ CloneRule v n w k := by
  unfold runClone at done
  split at done
  next same => exact ⟨same,clone_sound done⟩
  next => simp at done

theorem runClone_progress (same : code.type = typeOf v) :
    ∃ w k, runClone code v n = some (w,k) := by
  have canClone : cloneable (typeOf v) = true := same ▸ cloneCode_cloneable code
  obtain ⟨w,k,rule⟩ := clone_complete (n := n) canClone
  exact ⟨w,k,by simp [runClone,same,clone_algorithm rule]⟩

/-- Drop recipes have an explicit opaque-owner primitive. Its native destructor
contract must be mapped separately; no clone primitive for it exists. -/
inductive DropCode where
  | copy | opaque
  | release (schema : Nat)
  | pair (a b : DropCode)
  | sum (a b : DropCode)
  deriving DecidableEq, Repr

def DropCode.type : DropCode → Ty
  | .copy => .copy
  | .opaque => .opaque
  | .release schema => .rc schema
  | .pair a b => .pair a.type b.type
  | .sum a b => .sum a.type b.type

def makeDrop : Ty → DropCode
  | .copy => .copy
  | .opaque => .opaque
  | .rc schema => .release schema
  | .pair a b => .pair (makeDrop a) (makeDrop b)
  | .sum a b => .sum (makeDrop a) (makeDrop b)

theorem makeDrop_type : (makeDrop ty).type = ty := by
  induction ty <;> simp_all [makeDrop,DropCode.type]

structure Disposal where
  rc : List Handle
  opaqueIds : List Nat
  deriving DecidableEq, Repr

def dispose : DropCode → Val → Option Disposal
  | .copy,.copy => some ⟨[],[]⟩
  | .opaque,.opaque r => some ⟨[],[r]⟩
  | .release schema,.rc actual h => if schema = actual then some ⟨[h],[]⟩ else none
  | .pair a b,.pair va vb => do
      let da ← dispose a va
      let db ← dispose b vb
      return ⟨da.rc ++ db.rc,da.opaqueIds ++ db.opaqueIds⟩
  | .sum a b,.left other v =>
      if b.type = other then dispose a v else none
  | .sum a b,.right other v =>
      if a.type = other then dispose b v else none
  | _,_ => none

/-- Independent callback execution, including inactive-variant schema checks. -/
inductive DropEval : DropCode → Val → Disposal → Prop where
  | copy : DropEval .copy .copy ⟨[],[]⟩
  | opaque : DropEval .opaque (.opaque r) ⟨[],[r]⟩
  | release : DropEval (.release schema) (.rc schema h) ⟨[h],[]⟩
  | pair : DropEval a va da → DropEval b vb db →
      DropEval (.pair a b) (.pair va vb) ⟨da.rc ++ db.rc,da.opaqueIds ++ db.opaqueIds⟩
  | left : b.type = other → DropEval a v d → DropEval (.sum a b) (.left other v) d
  | right : a.type = other → DropEval b v d → DropEval (.sum a b) (.right other v) d

theorem dispose_sound (done : dispose code v = some d) : DropEval code v d := by
  induction code generalizing v d with
  | copy => cases v <;> simp [dispose] at done; cases done; exact .copy
  | «opaque» => cases v <;> simp [dispose] at done; cases done; exact .opaque
  | release schema =>
    cases v <;> simp [dispose] at done
    obtain ⟨same,rfl⟩ := done
    subst schema
    exact .release
  | pair a b iha ihb =>
    cases v <;> simp [dispose] at done
    rename_i va vb
    cases ha : dispose a va with
    | none => simp [ha] at done
    | some da =>
      cases hb : dispose b vb with
      | none => simp [ha,hb] at done
      | some db =>
        simp [ha,hb] at done
        subst d
        exact .pair (iha ha) (ihb hb)
  | sum a b iha ihb =>
    cases v <;> simp [dispose] at done
    · exact .left done.1 (iha done.2)
    · exact .right done.1 (ihb done.2)

theorem dispose_complete (rule : DropEval code v d) : dispose code v = some d := by
  induction rule <;> simp_all [dispose]

/-- A callback consumes precisely its operand's leaves in field/tag order. It
cannot take a right from a sibling payload or saved caller frame. -/
theorem dispose_exact (rule : DropEval code v d) :
    code.type = typeOf v ∧ d.rc = handles v ∧ d.opaqueIds = opaqueRights v := by
  induction rule <;> simp_all [DropCode.type,typeOf,handles,opaqueRights]

theorem dispose_progress (same : code.type = typeOf v) : ∃ d, DropEval code v d := by
  induction v generalizing code with
  | copy => cases code <;> simp [DropCode.type,typeOf] at same; exact ⟨_,.copy⟩
  | «opaque» r => cases code <;> simp [DropCode.type,typeOf] at same; exact ⟨_,.opaque⟩
  | rc schema h =>
    cases code <;> simp [DropCode.type,typeOf] at same
    subst schema
    exact ⟨_,.release⟩
  | pair va vb iha ihb =>
    cases code <;> simp [DropCode.type,typeOf] at same
    obtain ⟨ha,hb⟩ := same
    obtain ⟨da,ra⟩ := iha ha
    obtain ⟨db,rb⟩ := ihb hb
    exact ⟨_,.pair ra rb⟩
  | left other v ih =>
    cases code <;> simp [DropCode.type,typeOf] at same
    obtain ⟨ha,hb⟩ := same
    obtain ⟨d,rule⟩ := ih ha
    exact ⟨d,.left hb rule⟩
  | right other v ih =>
    cases code <;> simp [DropCode.type,typeOf] at same
    obtain ⟨ha,hb⟩ := same
    obtain ⟨d,rule⟩ := ih hb
    exact ⟨d,.right ha rule⟩

/-- Schema and callback identity travel together. Distinct nominal declarations
cannot borrow each other's clone/drop IDs even when their recipes are equal. -/
structure Descriptor where
  schema : Nat
  cloneId : Nat
  dropId : Nat
  cloneBody : CloneCode
  dropBody : DropCode
  deriving DecidableEq, Repr

def descriptorCheck (schemas : TypedHeap.Schemas) (d : Descriptor) : Bool :=
  (schemas[d.schema]? == some d.cloneBody.type) &&
  (schemas[d.schema]? == some d.dropBody.type) && (d.cloneId != d.dropId)

/-- This wrapper validates the descriptor and read operand, and always returns
that operand unchanged as field zero. It cannot authorize a stored-child read. -/
def read (s : TypedHeap.State) (d : Descriptor) (operand : Val) (next : Nat) : Option (Val × Nat) := do
  if !descriptorCheck s.schemas d then none else do
    match operand with
    | .rc schema _ =>
      if schema != d.schema then none else TypedHeap.read s operand next
    | _ => none

example : makeClone (.pair .copy .opaque) = none := by decide
example : dispose (.sum .copy (.release 0)) (.right .copy (.rc 0 ⟨3,2⟩)) =
    some ⟨[⟨3,2⟩],[]⟩ := by decide
example : dispose (.sum .opaque (.release 0)) (.right .copy (.rc 0 ⟨3,2⟩)) = none := by decide
example : descriptorCheck [.copy,.copy] ⟨0,1,2,.copy,.copy⟩ = true := by decide
example : descriptorCheck [.copy] ⟨0,1,1,.copy,.copy⟩ = false := by decide

/-- The registry binds IDs to schemas and checked bodies globally, not just at
a single callsite. IDs are unique across clone and drop entries. -/
def registryCheck (schemas : TypedHeap.Schemas) (registry : List Descriptor) : Bool :=
  registry.all (descriptorCheck schemas) &&
  decide ((registry.flatMap (fun d => [d.cloneId,d.dropId])).Nodup) &&
  decide ((registry.map Descriptor.schema).Nodup) &&
  (List.range schemas.length).all (fun schema => registry.any (fun d => d.schema == schema))

def RegistryValid (schemas : TypedHeap.Schemas) (registry : List Descriptor) : Prop :=
  (∀ d ∈ registry, schemas[d.schema]? = some d.cloneBody.type ∧
    schemas[d.schema]? = some d.dropBody.type ∧ d.cloneId ≠ d.dropId) ∧
  (registry.flatMap (fun d => [d.cloneId,d.dropId])).Nodup ∧
  (registry.map Descriptor.schema).Nodup ∧
  ∀ schema, schema < schemas.length → ∃ d ∈ registry, d.schema = schema

theorem registry_sound (checked : registryCheck schemas registry = true) :
    RegistryValid schemas registry := by
  simpa only [registryCheck,RegistryValid,descriptorCheck,Bool.and_eq_true,
    decide_eq_true_eq,List.all_eq_true,List.any_eq_true,beq_iff_eq,
    bne_iff_ne,List.mem_range,and_assoc] using checked

/-- Callback-wrapper acceptance entails both descriptor/nominal identity and
an independently derived type-directed clone execution. -/
theorem read_checked (checked : TypedHeap.check s = true)
    (done : read s d operand n = some (result,k)) :
    descriptorCheck s.schemas d = true ∧
    ∃ h payload cloned,
      operand = .rc d.schema h ∧ result = .pair operand cloned ∧
      TypedHeap.ViewRule s operand payload ∧
      runClone d.cloneBody payload n = some (cloned,k) ∧
      DropCode.type d.dropBody = typeOf payload := by
  cases operand with
  | copy | «opaque» | pair | left | right => simp [read] at done
  | rc schema h =>
    by_cases desc : descriptorCheck s.schemas d = true
    · by_cases same : schema = d.schema
      · subst schema
        have run : TypedHeap.read s (.rc d.schema h) n = some (result,k) := by
          simpa [read,desc] using done
        have facts : (s.schemas[d.schema]? = some d.cloneBody.type ∧
          s.schemas[d.schema]? = some d.dropBody.type) ∧ d.cloneId ≠ d.dropId := by
          simpa only [descriptorCheck,Bool.and_eq_true,beq_iff_eq,bne_iff_ne] using desc
        cases TypedHeap.read_sound run with
        | read hv hc =>
          rename_i payload cloned
          obtain ⟨_,_,_,operandEq,_,_,schemaEq,_⟩ :=
            TypedHeap.checked_view_typed checked (TypedHeap.view_complete hv)
          simp only [Val.rc.injEq] at operandEq
          obtain ⟨sameSchema,_⟩ := operandEq
          rw [← sameSchema] at schemaEq
          have cloneTy : d.cloneBody.type = typeOf payload := by
            exact Option.some.inj (facts.1.1.symm.trans schemaEq)
          have dropTy : d.dropBody.type = typeOf payload := by
            exact Option.some.inj (facts.1.2.symm.trans schemaEq)
          exact ⟨desc,_,_,_,rfl,rfl,hv,by
            simp [runClone,cloneTy,clone_algorithm hc],dropTy⟩
      · simp [read,desc,same] at done
    · have bad : descriptorCheck s.schemas d = false := by simpa using desc
      simp [read,bad] at done

example : registryCheck [.copy,.copy]
    [⟨0,0,1,.copy,.copy⟩,⟨1,2,3,.copy,.copy⟩] = true := by decide
example : registryCheck [.copy,.copy]
    [⟨0,0,1,.copy,.copy⟩,⟨1,0,3,.copy,.copy⟩] = false := by decide
example : registryCheck [.copy,.copy] [⟨0,0,1,.copy,.copy⟩] = false := by decide
example : registryCheck [.copy] [⟨0,0,1,.copy,.opaque⟩] = false := by decide

end Ownership.PayloadCallbacks
