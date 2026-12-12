/- Explicit concrete-state comparison format. Acceptance is a checked snapshot,
not static acceptance of an arbitrary source/CFG program. -/
import Ownership.Format
import Ownership.ScopedDisposal
namespace Ownership.HeapFormat
open Ownership.PayloadTree Ownership.TypedHeap Ownership.HeapSnapshot
abbrev Lines := List (List String)
abbrev Parse := Except String

partial def parseTy : List String → Parse (PayloadTree.Ty × List String)
  | "c" :: rest => return (.copy,rest)
  | "o" :: rest => return (.opaque,rest)
  | "r" :: n :: rest => return (.rc (← Ownership.nat n),rest)
  | "p" :: rest => do
      let (a,rest) ← parseTy rest
      let (b,rest) ← parseTy rest
      return (.pair a b,rest)
  | "s" :: rest => do
      let (a,rest) ← parseTy rest
      let (b,rest) ← parseTy rest
      return (.sum a b,rest)
  | _ => throw "invalid heap type"

partial def parseVal : List String → Parse (Val × List String)
  | "c" :: rest => return (.copy,rest)
  | "o" :: n :: rest => return (.opaque (← Ownership.nat n),rest)
  | "r" :: schema :: right :: object :: rest =>
      return (.rc (← Ownership.nat schema) ⟨← Ownership.nat right,← Ownership.nat object⟩,rest)
  | "p" :: rest => do
      let (a,rest) ← parseVal rest
      let (b,rest) ← parseVal rest
      return (.pair a b,rest)
  | "l" :: rest => do
      let (other,rest) ← parseTy rest
      let (a,rest) ← parseVal rest
      return (.left other a,rest)
  | "q" :: rest => do
      let (other,rest) ← parseTy rest
      let (a,rest) ← parseVal rest
      return (.right other a,rest)
  | _ => throw "invalid heap value"

def fullTy (words : List String) : Parse PayloadTree.Ty := do
  let (ty,rest) ← parseTy words
  unless rest.isEmpty do throw "trailing heap type tokens"
  return ty

def fullVal (words : List String) : Parse Val := do
  let (value,rest) ← parseVal words
  unless rest.isEmpty do throw "trailing heap value tokens"
  return value

partial def types : Lines → Parse (List PayloadTree.Ty × Lines)
  | ["end-schemas"] :: rest => return ([],rest)
  | ("type" :: words) :: rest => do
      let ty ← fullTy words
      let (tys,rest) ← types rest
      return (ty :: tys,rest)
  | _ => throw "expected type or end-schemas"

partial def objects : Lines → Parse (List (Option Object) × Lines)
  | ["end-objects"] :: rest => return ([],rest)
  | ["retired"] :: rest => do
      let (objects,rest) ← objects rest
      return (none :: objects,rest)
  | ("object" :: schema :: words) :: rest => do
      let object := Object.mk (← Ownership.nat schema) (← fullVal words)
      let (objects,rest) ← objects rest
      return (some object :: objects,rest)
  | _ => throw "expected object, retired or end-objects"

partial def values (terminator : String) : Lines → Parse (List Val × Lines)
  | [word] :: rest => if word = terminator then return ([],rest)
      else throw "unexpected value terminator"
  | ("value" :: words) :: rest => do
      let value ← fullVal words
      let (values,rest) ← values terminator rest
      return (value :: values,rest)
  | _ => throw "expected value or terminator"

partial def frames : Lines → Parse (List (List Val) × Lines)
  | ["end-frames"] :: rest => return ([],rest)
  | ["frame"] :: rest => do
      let (frame,rest) ← values "end-frame" rest
      let (frames,rest) ← frames rest
      return (frame :: frames,rest)
  | _ => throw "expected frame or end-frames"

partial def handles : Lines → Parse (List RcCopy.Handle × Lines)
  | ["end-handles"] :: rest => return ([],rest)
  | ["handle",right,object] :: rest => do
      let h := RcCopy.Handle.mk (← Ownership.nat right) (← Ownership.nat object)
      let (hs,rest) ← handles rest
      return (h :: hs,rest)
  | _ => throw "expected handle or end-handles"

structure Fixture where
  name : String
  expected : String
  state : TypedHeap.State
  ledger : Ledger
  allocations : Nat
  initializes : Nat
  retains : Nat
  releases : Nat
  oom : List String
  deriving Repr

def fixture (name expected : String) (lines : Lines) : Parse (Fixture × Lines) := do
  let ["schemas"] :: rest := lines | throw "expected schemas"
  let (schemas,rest) ← types rest
  let ["objects"] :: rest := rest | throw "expected objects"
  let (objects,rest) ← objects rest
  let ["frames"] :: rest := rest | throw "expected frames"
  let (frames,rest) ← frames rest
  let ["temporary"] :: rest := rest | throw "expected temporary"
  let (temporary,rest) ← values "end-temporary" rest
  let ["handles"] :: rest := rest | throw "expected handles"
  let (hs,rest) ← handles rest
  let ("dead-rights" :: deadRights) :: ["next-right",nextRight] ::
      ("counts" :: counts) :: ("dead-objects" :: deadObjects) :: ("hosts" :: hosts) ::
      ["native",allocations,initializes,retains,releases] :: ("oom" :: oom) :: ["endcase"] :: rest := rest
    | throw "expected ledger fields, native counts and endcase"
  unless oom.all (fun o => ["sigill","exit101"].contains o) && oom.length == (← Ownership.nat allocations) do
    throw "invalid native ENOMEM expectations"
  let hosts ← hosts.mapM (fun word => if word = "-" then pure none else some <$> Ownership.nat word)
  return (⟨name,expected,⟨schemas,objects,frames,temporary⟩,
    ⟨hs,← deadRights.mapM Ownership.nat,← Ownership.nat nextRight,← counts.mapM Ownership.nat,
      ← deadObjects.mapM Ownership.nat,hosts⟩,
      ← Ownership.nat allocations,← Ownership.nat initializes,← Ownership.nat retains,
      ← Ownership.nat releases,oom⟩,rest)

partial def cases : Lines → Parse (List Fixture)
  | [] => return []
  | ["case",name,expected] :: rest => do
      unless !name.isEmpty && name.toList.all (fun c => decide (c.toNat < 128) &&
          (c.isAlphanum || c == '_' || c == '-')) do throw "invalid heap fixture name"
      unless ["accept","reject"].contains expected do throw "invalid heap fixture expectation"
      let (f,rest) ← fixture name expected rest
      return f :: (← cases rest)
  | _ => throw "expected heap case"

def parse (text : String) : Parse (List Fixture) := do
  let lines := (text.splitOn "\n").map String.trim
    |>.filter (fun s => !s.isEmpty && !s.startsWith "#") |>.map Ownership.tokens
  let ["ownership-typed-heap","1"] :: rest := lines | throw "unsupported typed heap version"
  let fs ← cases rest
  unless !fs.isEmpty do throw "empty typed heap corpus"
  unless (fs.map Fixture.name).eraseDups.length = fs.length do throw "duplicate typed heap case"
  return fs

def outcome (f : Fixture) : String := if checkAll f.state f.ledger then "accept" else "reject"
end Ownership.HeapFormat
