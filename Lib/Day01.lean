
import Std.Data.HashMap

def frequency {α} [BEq α] [Hashable α] (es: List α) : Std.HashMap α Nat :=
  es.foldl (init := ∅) fun acc e =>
    acc.alter e fun
    | none => some 1
    | some n => some (n + 1)

def takeByFrequency {α} [BEq α] [Hashable α] (cmp: Nat -> Nat -> Bool) (n: Nat) (es: List α) : List α :=
  frequency es
    |> (·.toList.mergeSort (fun e1 e2 => cmp e1.snd e2.snd))
    |> (·.map (·.fst))
    |> (·.take n)

def solve (path: System.FilePath) (cmp: Nat -> Nat -> Bool) : IO Unit := do
  IO.print s!"Solving {path}: "
  let lines <- IO.FS.lines path
  let ids := lines.toList.map String.toInt!
  takeByFrequency cmp 3 ids
    |> (·.foldl (· * ·) 1)
    |> IO.println

public def main : IO Unit := do
  let paths := ["Inputs/Day01_example", "Inputs/Day01_input"]
  IO.println "[Part 1]"
  paths.forM (fun path => solve path (· > ·))
  IO.println "[Part 2]"
  paths.forM (fun path => solve path (· < ·))
