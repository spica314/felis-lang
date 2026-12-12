import Ownership.ResourcesFormat
import Ownership.ResourcesCfg
namespace Ownership.Resources.Cfg
/-- Fuel is the input character count, not a fixed type-depth bound. -/
def parseTyFuel : Nat → List Char → Except String (Ty × List Char)
  | 0, _ => .error "missing CFG type"
  | _ + 1, 'c' :: cs | _ + 1, 'b' :: cs => .ok (.copy, cs)
  | _ + 1, 'o' :: cs => .ok (.owner, cs)
  | fuel + 1, k :: cs =>
    if k == 'p' || k == 'r' || k == 's' then do
      let (a,rest) ← parseTyFuel fuel cs
      let (b,rest) ← parseTyFuel fuel rest
      return (if k == 's' then .sum a b else .pair a b, rest)
    else .error "unknown CFG type"
  | _ + 1, [] => .error "missing CFG type"
def parseTy (s : String) : Except String Ty := do
  let (t, rest) ← parseTyFuel s.length s.toList
  unless rest.isEmpty do throw "trailing CFG type"
  return t
structure Fixture where
  name : String
  expected : String
  program : Program

def term : List String → Except String Term
  | ["ret"] => .ok .ret
  | ["trap"] => .ok .trap
  | ["br", n] => return .br (← Ownership.nat n)
  | ["cond", y, n] => return .cond (← Ownership.nat y) (← Ownership.nat n)
  | _ => .error "unknown CFG terminator"

def code : List (List String) → Except String (List Op × Term × List (List String))
  | [] => .error "missing CFG terminator"
  | line :: rest => do
    if ["ret", "trap", "br", "cond"].contains (line.headD "") then
      let t ← term line
      match rest with
      | ["endblock"] :: rest => return ([],t,rest)
      | _ => throw "missing endblock"
    else
      let op ← if line == ["true"] || line == ["false"] then pure Op.copy else Resources.op line
      let (ops,t,rest) ← code rest
      return (op :: ops,t,rest)
partial def blocks : List (List String) → Except String (List Block × List (List String))
  | ["endcase"] :: rest => .ok ([],rest)
  | ("block" :: input) :: rest => do
    let ts ← input.mapM parseTy
    let (ops,t,rest) ← code rest
    let (bs,rest) ← blocks rest
    return (⟨ts,ops,t⟩ :: bs,rest)
  | _ => .error "missing CFG block/endcase"
partial def cases : List (List String) → Except String (List Fixture)
  | [] => .ok []
  | ["case", name, expected, result, allocations, rcObjects, runtime] :: rest => do
    unless !name.isEmpty && name.toList.all (fun c => decide (c.toNat < 128) && (c.isAlphanum || c == '_' || c == '-')) do throw "invalid CFG name"
    unless ["accept", "structure", "ownership"].contains expected do throw "invalid CFG expectation"
    let allocations ← Ownership.nat allocations
    let rcObjects ← Ownership.nat rcObjects
    unless rcObjects ≤ allocations do throw "Rc object count exceeds total allocations"
    unless (if expected == "accept" then ["normal", "trap"] else ["-"]).contains runtime do throw "invalid CFG runtime expectation"
    let result ← parseTy result
    let (bs,rest) ← blocks rest
    return ⟨name,expected,⟨result,bs⟩⟩ :: (← cases rest)
  | _ => .error "expected CFG case"
def parse (text : String) : Except String (List Fixture) := do
  let ls := (text.splitOn "\n").map String.trim
    |>.filter (fun s => !s.isEmpty && !s.startsWith "#") |>.map Ownership.tokens
  match ls with
  | ["ownership-resources-cfg", "1"] :: rest =>
    let fs ← cases rest
    if fs.isEmpty then throw "empty CFG corpus"
    unless (fs.map Fixture.name).eraseDups.length == fs.length do throw "duplicate CFG case"
    return fs
  | _ => throw "unsupported resource CFG version"
/-- Structural stack/type errors are separated from linear projection/discard
errors using the existing instruction checker categories. -/
def outcome (p : Program) : String := Id.run do
  if !(match p.blocks[0]? with | none => false | some b => decide (b.input = [])) then return "structure"
  for b in p.blocks do
    match checkCode b.code b.input with
    | .error e => return e
    | .ok ts =>
      if !termCheck p b.term ts then return "structure"
  return "accept"
end Ownership.Resources.Cfg
