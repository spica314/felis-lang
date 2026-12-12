import Ownership.Checker
namespace Ownership
structure Fixture where
  name : String
  expected : String
  program : Program
  deriving Repr
abbrev Parse := Except String
def nat (s : String) : Parse Nat := match s.toNat? with
  | some n => .ok n
  | none => .error s!"invalid natural: {s}"
def ty : String → Parse Ty
  | "u" => .ok .unit | "b" => .ok .bool | "o" => .ok .owner
  | s => .error s!"unknown type: {s}"
def parameter (s : String) : Parse (Nat × Ty) := do
  match s.splitOn ":" with
  | [v, t] => return (← nat v, ← ty t)
  | _ => throw "expected value:type"
def edge : List String → Parse Edge
  | t :: args => do return ⟨← nat t, ← args.mapM nat⟩
  | [] => .error "missing edge target"
def tokens (s : String) := (s.splitOn " ").filter (· != "")
partial def blockBody (lines : List (List String)) (acc : List Inst) : Parse (List Inst × Term × List (List String)) := do
  match lines with
  | ["unit", d] :: ls => blockBody ls (acc ++ [.unit (← nat d)])
  | ["bool", d] :: ls => blockBody ls (acc ++ [.boolean (← nat d)])
  | ["new", d] :: ls => blockBody ls (acc ++ [.fresh (← nat d)])
  | ["move", d, s] :: ls => blockBody ls (acc ++ [.move (← nat d) (← nat s)])
  | ["drop", d, s] :: ls => blockBody ls (acc ++ [.drop (← nat d) (← nat s)])
  | line :: ["endblock"] :: ls =>
    let term ← match line with
      | ["ret", v] => pure (.ret (← nat v))
      | ["trap"] => pure .trap
      | ["exit"] => pure .exit
      | "br" :: args => pure (.br (← edge args))
      | "cond" :: c :: rest =>
        let y := rest.takeWhile (· != "|")
        match rest.dropWhile (· != "|") with
        | "|" :: n =>
          if n.contains "|" then throw "too many conditional edges"
          pure (Term.cond (← nat c) (← edge y) (← edge n))
        | _ => throw "condition requires two edges separated by |"
      | _ => throw s!"unknown terminator: {line}"
    return (acc, term, ls)
  | _ => throw "invalid instruction or missing endblock"
partial def blocks (lines : List (List String)) (acc : List Block) : Parse (List Block × List (List String)) := do
  match lines with
  | ("block" :: label :: ps) :: ls =>
    let (code, term, rest) ← blockBody ls []
    blocks rest (acc ++ [⟨← nat label, ← ps.mapM parameter, code, term⟩])
  | ["endcase"] :: ls => return (acc, ls)
  | _ => throw "expected block or endcase"
partial def cases (lines : List (List String)) (acc : List Fixture) : Parse (List Fixture) := do
  match lines with
  | [] => return acc
  | ["case", name, expected, result] :: ls =>
    unless ["accept", "structure", "ownership"].contains expected do throw "unknown expected result"
    let (bs, rest) ← blocks ls []
    cases rest (acc ++ [⟨name, expected, ⟨← ty result, bs⟩⟩])
  | _ => throw "expected case header"
def parse (text : String) : Parse (List Fixture) := do
  let lines := (text.splitOn "\n").map String.trim
    |>.filter (fun s => !s.isEmpty && !s.startsWith "#") |>.map tokens
  match lines with
  | ["ownership-fixtures", "1"] :: rest =>
    let fs ← cases rest []
    if fs.isEmpty then throw "empty corpus"
    unless (fs.map Fixture.name).eraseDups.length == fs.length do throw "duplicate fixture name"
    return fs
  | _ => throw "unsupported fixture version"
def outcome (p : Program) : String :=
  if !structureOK p then "structure"
  else if p.blocks.all (blockCheck p) then "accept" else "ownership"
end Ownership
