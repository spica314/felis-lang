import Ownership.Calls
import Ownership.Format

namespace Ownership.Calls
structure Fixture where
  name : String
  expected : String
  functions : Module
  deriving Repr

partial def blockBody (lines : List (List String)) (acc : List Cmd) :
    Parse (List Cmd × Term × List (List String)) := do
  match lines with
  | ["unit", d] :: ls => blockBody ls (acc ++ [.inst (.unit (← nat d))])
  | ["bool", d] :: ls => blockBody ls (acc ++ [.inst (.boolean (← nat d))])
  | ["new", d] :: ls => blockBody ls (acc ++ [.inst (.fresh (← nat d))])
  | ["move", d, s] :: ls => blockBody ls (acc ++ [.inst (.move (← nat d) (← nat s))])
  | ["drop", d, s] :: ls => blockBody ls (acc ++ [.inst (.drop (← nat d) (← nat s))])
  | ("call" :: dst :: target :: args) :: ls =>
    blockBody ls (acc ++ [.call (← parameter dst) (← nat target) (← args.mapM nat)])
  | line :: ["endblock"] :: rest =>
    let (_, term, _) ← Ownership.blockBody [line, ["endblock"]] []
    return (acc, term, rest)
  | _ => throw "invalid call instruction or missing endblock"

partial def blocks (lines : List (List String)) (acc : List Block) :
    Parse (List Block × List (List String)) := do
  match lines with
  | ("block" :: label :: ps) :: ls =>
    let (code, term, rest) ← blockBody ls []
    blocks rest (acc ++ [⟨← nat label, ← ps.mapM parameter, code, term⟩])
  | ["endfn"] :: ls => return (acc, ls)
  | _ => throw "expected block or endfn"

partial def functions (lines : List (List String)) (acc : Module) :
    Parse (Module × List (List String)) := do
  match lines with
  | ["fn", id, result] :: ls =>
    unless (← nat id) == acc.length do throw "function IDs must be contiguous from zero"
    let (bs, rest) ← blocks ls []
    functions rest (acc ++ [⟨← ty result, bs⟩])
  | ["endcase"] :: ls => return (acc, ls)
  | _ => throw "expected fn or endcase"

partial def cases (lines : List (List String)) (acc : List Fixture) : Parse (List Fixture) := do
  match lines with
  | [] => return acc
  | ["case", name, expected] :: ls =>
    unless ["accept", "structure", "ownership"].contains expected do throw "unknown expected result"
    let (fs, rest) ← functions ls []
    cases rest (acc ++ [⟨name, expected, fs⟩])
  | _ => throw "expected call case header"

def parse (text : String) : Parse (List Fixture) := do
  let lines := (text.splitOn "\n").map String.trim
    |>.filter (fun s => !s.isEmpty && !s.startsWith "#") |>.map tokens
  match lines with
  | ["ownership-calls", "1"] :: rest =>
    let fs ← cases rest []
    if fs.isEmpty then throw "empty corpus"
    unless (fs.map Fixture.name).eraseDups.length == fs.length do throw "duplicate fixture name"
    return fs
  | _ => throw "unsupported call fixture version"

def outcome (m : Module) : String :=
  if !structureOK m then "structure"
  else if accepted m then "accept" else "ownership"
end Ownership.Calls
