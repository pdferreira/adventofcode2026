module

partial def extendSeed (seed: Array Char) (minLen: Nat) (step: Nat := 1): Array Char :=
  if seed.size >= minLen then
    seed
  else
    let ext := seed[step - 1 : 2 * step - 1].toListRev
    extendSeed (seed ++ ext.toArray) minLen (step + 1)

def solve (path: System.FilePath) : IO Unit := do
  IO.print s!"Solving {path}: "
  timeit "\ttook" do
    let lines <- IO.FS.lines path
    let [_, seedStr] := lines[0]!.split " " |> Std.Iter.toList
      | throw $ IO.userError "Couldn't parse seed"
    let [_, _, passwordStartStr] := lines[1]!.split " " |> Std.Iter.toList
      | throw $ IO.userError "Couldn't parse password start"
    let [_, _, passwordLenStr] := lines[2]!.split " " |> Std.Iter.toList
      | throw $ IO.userError "Couldn't parse password length"
    let seed := seedStr.chars.toArray
    let start := passwordStartStr.toNat! - 1
    let len := passwordLenStr.toNat!
    let minLen := start + len
    let seed': Array Char := extendSeed seed minLen
    -- IO.println $ seed'.toList |> String.ofList
    IO.println $ seed'[start : minLen].toList |> String.ofList

public def main : IO Unit := do
  let entries <- System.FilePath.readDir "Inputs"
  let paths := entries.filter (·.fileName.startsWith "Day08_")
  IO.println "[Part 1]"
  paths.forM (solve ·.path)
