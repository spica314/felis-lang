import Ownership
import Ownership.Format
import Ownership.CallsFormat
import Ownership.ResourcesFormat
import Ownership.ResourcesCfgFormat
import Ownership.HeapFormat
import Ownership.RcCopyFormat

def main (args : List String) : IO UInt32 := do
  let out ← IO.getStdout
  let err ← IO.getStderr
  try
    let [file] := args | throw (IO.userError "usage: ownership-check FILE")
    let text ← IO.FS.readFile file
    let header := ((text.splitOn "\n").map String.trim |>.find? (fun s => !s.isEmpty && !s.startsWith "#"))
    if header.any (·.startsWith "ownership-typed-heap") then
      match Ownership.HeapFormat.parse text with
      | .error e => throw (IO.userError e)
      | .ok fs =>
        for f in fs do out.putStrLn s!"{f.name} {Ownership.HeapFormat.outcome f}"
    else if header.any (·.startsWith "ownership-rc-copy") then
      match Ownership.RcCopy.parse text with
      | .error e => throw (IO.userError e)
      | .ok fs =>
        for f in fs do out.putStrLn s!"{f.name} {Ownership.RcCopy.outcome f.code}"
    else if header.any (·.startsWith "ownership-resources-cfg") then
      match Ownership.Resources.Cfg.parse text with
      | .error e => throw (IO.userError e)
      | .ok fs =>
        for f in fs do out.putStrLn s!"{f.name} {Ownership.Resources.Cfg.outcome f.program}"
    else if header.any (·.startsWith "ownership-resources") then
      match Ownership.Resources.parse text with
      | .error e => throw (IO.userError e)
      | .ok fs =>
        for f in fs do out.putStrLn s!"{f.name} {Ownership.Resources.outcome f.code}"
    else if ((text.splitOn "\n").map String.trim |>.find? (fun s => !s.isEmpty && !s.startsWith "#")).any (·.startsWith "ownership-calls") then
      match Ownership.Calls.parse text with
      | .error e => throw (IO.userError e)
      | .ok fs =>
        for f in fs do out.putStrLn s!"{f.name} {Ownership.Calls.outcome f.functions}"
    else
      match Ownership.parse text with
      | .error e => throw (IO.userError e)
      | .ok fs =>
        for f in fs do out.putStrLn s!"{f.name} {Ownership.outcome f.program}"
    return (0 : UInt32)
  catch e =>
    err.putStrLn s!"ownership-check: {e}"
    return (1 : UInt32)
