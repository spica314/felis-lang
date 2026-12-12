/- A callback disposal domain is derived from an active whole-value operand;
protected roots are derived from the remaining actual frames/temporaries. -/
import Ownership.ScopedDisposal
namespace Ownership.DropEntry
open Ownership.PayloadTree Ownership.PayloadCallbacks Ownership.HeapSnapshot

def start (source : TypedHeap.State) (l : Ledger) (code : DropCode) : Option ScopedDisposal.State := do
  if !checkAll source l then none else do
    let (operand :: rest) :: saved := source.frames | none
    let plan ← dispose code operand
    if !plan.opaqueIds.isEmpty then none else do
      let protectedRoots := (rest ++ saved.flatten ++ source.temporary).flatMap handles
      if !ScopedDisposal.checkScope l plan.rc protectedRoots then none else
        some ⟨accounting l,plan.rc,protectedRoots⟩

/-- Unlike a free-standing accounting partition, this entry checker derives the
pending domain from a checked drop recipe's exact active operand and protects
every other real frame/temporary root. Unmapped opaque drops are rejected. -/
theorem entry_sound (done : start source l code = some state) :
    checkAll source l = true ∧
    ∃ operand rest saved plan,
      source.frames = (operand :: rest) :: saved ∧
      DropEval code operand plan ∧ plan.opaqueIds = [] ∧
      state.heap = accounting l ∧ state.pending = handles operand ∧
      state.savedRoots = (rest ++ saved.flatten ++ source.temporary).flatMap handles ∧
      ScopedDisposal.Scoped state := by
  by_cases checked : checkAll source l = true
  · refine ⟨checked,?_⟩
    cases frames : source.frames with
    | nil => simp [start,checked,frames] at done
    | cons active saved =>
      cases active with
      | nil => simp [start,checked,frames] at done
      | cons operand rest =>
        cases hd : dispose code operand with
        | none => simp [start,checked,frames,hd] at done
        | some plan =>
          by_cases opaqueEmpty : plan.opaqueIds = []
          · by_cases scope : ScopedDisposal.checkScope l plan.rc
                ((rest ++ saved.flatten ++ source.temporary).flatMap handles) = true
            · have scope' := scope
              simp only [List.flatMap_append,List.append_assoc] at scope'
              simp [start,checked,frames,hd,opaqueEmpty,scope'] at done
              subst state
              have rule := dispose_sound hd
              exact ⟨operand,rest,saved,plan,rfl,rule,opaqueEmpty,rfl,
                (dispose_exact rule).2.1,by simp [List.flatMap_append,List.append_assoc],
                ScopedDisposal.checkScope_sound scope'⟩
            · have rejected : ScopedDisposal.checkScope l plan.rc
                ((rest ++ saved.flatten ++ source.temporary).flatMap handles) = false := by simpa using scope
              simp only [List.flatMap_append,List.append_assoc] at rejected
              simp [start,checked,frames,hd,opaqueEmpty,rejected] at done
          · simp [start,checked,frames,hd,opaqueEmpty] at done
  · have rejected : checkAll source l = false := by simpa using checked
    simp [start,rejected] at done

/-- Accepted entry entails terminating accounting disposal, preserving the
exact protected rights from the actual remaining source frames. -/
theorem entry_terminates (done : start source l code = some state) :
    ∃ operand rest saved result,
      source.frames = (operand :: rest) :: saved ∧
      ScopedDisposal.Execution state result ∧ ScopedDisposal.Scoped result ∧
      result.pending = [] ∧
      result.savedRoots = (rest ++ saved.flatten ++ source.temporary).flatMap handles := by
  obtain ⟨_,operand,rest,saved,plan,frames,_,_,_,_,protectedRoots,scopeSafe⟩ := entry_sound done
  obtain ⟨result,execution,safe,empty,protectedSame⟩ := ScopedDisposal.terminates scopeSafe
  exact ⟨operand,rest,saved,result,frames,execution,safe,empty,protectedSame.trans protectedRoots⟩

def sourceWithSaved : TypedHeap.State :=
  ⟨[.copy,.rc 0],[some ⟨0,.copy⟩,some ⟨1,.rc 0 ⟨0,0⟩⟩,some ⟨0,.copy⟩],
    [[.rc 1 ⟨1,1⟩],[.rc 0 ⟨2,2⟩]],[]⟩

example : (start sourceWithSaved ScopedDisposal.exampleLedger (.release 1)).map
    (fun s => (s.pending,s.savedRoots)) = some ([⟨1,1⟩],[⟨2,2⟩]) := by decide

/-- A callback recipe for the saved value cannot steal that saved root while
an unrelated active operand is at the top of the frame. -/
example : start sourceWithSaved ScopedDisposal.exampleLedger (.release 0) = none := by
  rfl

/-- Saved owners remain count-accounted but are not active read operands. -/
example : TypedHeap.view sourceWithSaved (.rc 0 ⟨2,2⟩) = none := by decide
end Ownership.DropEntry

namespace Ownership.ScopedDisposal
open Ownership.RcCopy Ownership.RcHeapAccounting
/-- Reachability with the protecting value's exact handle list at the roots. -/
inductive RootedAt (s : RcHeapAccounting.State) (returned : List Handle) : Nat → Prop where
  | root : h ∈ returned → h ∈ s.ledger.handles → s.host h.right = none → RootedAt s returned h.object
  | child : h ∈ s.ledger.handles → s.host h.right = some parent →
      RootedAt s returned parent → RootedAt s returned h.object

theorem completed_live_reachable (scopeSafe : Scoped s) (done : s.pending = [])
    (positive : 0 < s.heap.ledger.counts o) : RootedAt s.heap s.savedRoots o := by
  have reached := RcHeapAccounting.live_reachable scopeSafe.1 o positive
  clear positive
  induction reached with
  | root member root => exact .root (completion_roots scopeSafe done member root) member root
  | child member host _ ih => exact .child member host ih

theorem completed_empty_retires (scopeSafe : Scoped s) (done : s.pending = [])
    (noSaved : s.savedRoots = []) :
    ∀ o, o < s.heap.ledger.nextObject → o ∈ s.heap.ledger.deadObjects := by
  apply RcHeapAccounting.no_unrooted_heap scopeSafe.1
  intro h member
  cases host : s.heap.host h.right with
  | none =>
    have impossible := completion_roots scopeSafe done member host
    simp [noSaved] at impossible
  | some => rfl
end Ownership.ScopedDisposal

namespace Ownership.DropEntry
/-- For the concrete drop-then-return shape, acceptance leaves no hidden root
or live object outside the returned value's reachable accounting heap. This is
not a theorem for an arbitrary checked CFG normal return. -/
theorem entry_return_heap (done : start source l code = some state)
    (frames : source.frames = [[operand,result]]) (temporary : source.temporary = []) :
    ∃ final, ScopedDisposal.Execution state final ∧ ScopedDisposal.Scoped final ∧
      final.pending = [] ∧ final.savedRoots = PayloadTree.handles result ∧
      ∀ o, 0 < final.heap.ledger.counts o →
        ScopedDisposal.RootedAt final.heap (PayloadTree.handles result) o := by
  obtain ⟨input,rest,saved,final,sourceFrames,execution,safe,empty,protectedRoots⟩ := entry_terminates done
  rw [frames] at sourceFrames
  simp only [List.cons.injEq,List.nil_eq,List.cons.injEq] at sourceFrames
  obtain ⟨⟨sameInput,sameRest⟩,sameSaved⟩ := sourceFrames
  subst saved
  subst rest
  have exactResult : final.savedRoots = PayloadTree.handles result := by
    simpa [temporary] using protectedRoots
  refine ⟨final,execution,safe,empty,exactResult,?_⟩
  intro o positive
  rw [← exactResult]
  exact ScopedDisposal.completed_live_reachable safe empty positive
end Ownership.DropEntry
