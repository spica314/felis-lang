import Ownership.Format
import Ownership.Resources
namespace Ownership.Resources
structure Fixture where
  name : String
  expected : String
  runtime : String
  code : List Op
  deriving Repr

def op : List String → Except String Op
  | ["copy"] => .ok .copy
  | ["fresh"] => .ok .fresh
  | ["drop"] => .ok .drop
  | ["pack"] | ["record"] => .ok .pack
  | ["unpack"] => .ok .unpack
  | ["swap"] => .ok .swap
  | ["discard"] => .ok .discard
  | ["unleft"] => .ok .unleft
  | ["unright"] => .ok .unright
  | ["project-left"] => .ok .projectLeft
  | ["project-right"] => .ok .projectRight
  | ["left", "c"] => .ok (.left .copy)
  | ["left", "o"] => .ok (.left .owner)
  | ["right", "c"] => .ok (.right .copy)
  | ["right", "o"] => .ok (.right .owner)
  | line => .error s!"unknown resource operation: {line}"

def body : List (List String) → Except String (List Op × List (List String))
  | [] => .error "missing endcase"
  | ["endcase"] :: rest => .ok ([], rest)
  | line :: rest => do
    let i ← op line
    let (code, rest) ← body rest
    return (i :: code, rest)
termination_by lines => lines.length

partial def cases : List (List String) → Except String (List Fixture)
  | [] => .ok []
  | ["case", name, expected, runtime] :: ls => do
    unless !name.isEmpty && name.toList.all (fun c => decide (c.toNat < 128) && (c.isAlphanum || c == '_' || c == '-')) do throw "invalid resource case name"
    unless ["accept", "structure", "ownership"].contains expected do throw "unknown expectation"
    unless (if expected == "accept" then ["normal", "trap"] else ["-"]).contains runtime do
      throw "invalid runtime expectation"
    let (code, rest) ← body ls
    let fs ← cases rest
    return ⟨name,expected,runtime,code⟩ :: fs
  | _ => .error "expected resource case"
def parse (text : String) : Except String (List Fixture) := do
  let lines := (text.splitOn "\n").map String.trim
    |>.filter (fun s => !s.isEmpty && !s.startsWith "#") |>.map Ownership.tokens
  match lines with
  | ["ownership-resources", "1"] :: rest =>
    let fs ← cases rest
    if fs.isEmpty then throw "empty resource corpus"
    unless (fs.map Fixture.name).eraseDups.length == fs.length do throw "duplicate resource case"
    return fs
  | _ => throw "unsupported resource fixture version"

def outcome (code : List Op) : String :=
  match checkCode code [] with
  | .error e => s!"{e} -"
  | .ok ts =>
    if !ts.all copyable then "ownership -"
    else if (runCode code initial).isSome then "accept normal" else "accept trap"
end Ownership.Resources
