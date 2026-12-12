import Ownership.Format
import Ownership.RcCopy
namespace Ownership.RcCopy
structure Fixture where
  name : String
  expected : String
  code : List Op

def parseOp : List String → Except String Op
  | ["fresh"] | ["fresh-false"] => .ok .fresh
  | ["share"] => .ok .share
  | ["read"] | ["read-true"] | ["read-false"] => .ok .read
  | ["release"] => .ok .release
  | ["swap"] => .ok .swap
  | _ => .error "unknown Copy Rc operation"
def body : List (List String) → Except String (List Op × List (List String))
  | [] => .error "missing endcase"
  | ["endcase"] :: rest => .ok ([],rest)
  | line :: rest => do
    let op ← parseOp line
    let (ops,rest) ← body rest
    return (op :: ops,rest)
partial def cases : List (List String) → Except String (List Fixture)
  | [] => .ok []
  | ["case", name, expected] :: rest => do
    unless !name.isEmpty && name.toList.all (fun c => decide (c.toNat < 128) && (c.isAlphanum || c == '_' || c == '-')) do throw "invalid Copy Rc name"
    unless ["accept", "structure", "ownership"].contains expected do throw "invalid Copy Rc expectation"
    let (ops,rest) ← body rest
    return ⟨name,expected,ops⟩ :: (← cases rest)
  | _ => .error "expected Copy Rc case"
def parse (text : String) : Except String (List Fixture) := do
  let ls := (text.splitOn "\n").map String.trim
    |>.filter (fun s => !s.isEmpty && !s.startsWith "#") |>.map Ownership.tokens
  match ls with
  | ["ownership-rc-copy", "1"] :: rest =>
    let fs ← cases rest
    if fs.isEmpty then throw "empty Copy Rc corpus"
    unless (fs.map Fixture.name).eraseDups.length == fs.length do throw "duplicate Copy Rc case"
    return fs
  | _ => throw "unsupported Copy Rc version"
def outcome (ops : List Op) : String :=
  match checkCode ops 0 with
  | none => "structure"
  | some 0 => "accept"
  | some (_+1) => "ownership"
end Ownership.RcCopy
