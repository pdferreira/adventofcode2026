module
import Lib.Utils
import Std.Data.Iterators.Producers.Range

abbrev Coord := (Nat × Nat)

def standardCoords (i: Nat) (j: Nat) (d: Nat) : List Coord := [
  (i + d, j),
  (i + d, j + d),
  (i, j + d)
]

def countSquares (map: Array (Array Char))
: Nat := Id.run do
  let mut total := 0
  for i in 0 ... map.size do
    for j in 0 ... map[i]!.size do
      if map[i]![j]! != '#' then
        continue

      for d in 1 ... min (map.size - i) (map[i]!.size - j) do
        let remCoords := standardCoords i j d
        let remCorners := remCoords.map (fun (x, y) => map[x]![y]!)
        if remCorners.all (· == '#') then
          total <- total + 1
  return total

def solve (path: System.FilePath) : IO Unit := do
  IO.print s!"Solving {path}: "
  let lines <- IO.FS.lines path
  let map := lines.map (·.chars.toArray)
  IO.println (countSquares map)

public def main : IO Unit := do
  let entries <- System.FilePath.readDir "Inputs"
  let paths := entries.filter (·.fileName.startsWith "Day03_")
  IO.println "[Part 1]"
  paths.forM (solve ·.path)
