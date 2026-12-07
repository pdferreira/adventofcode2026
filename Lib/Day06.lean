module
import Std.Data.HashMap.Basic

def parseGraph (lines: Array String) : Std.HashMap Nat (List Nat) := Id.run do
  let mut graph := Std.HashMap.emptyWithCapacity
  for l in lines do
    if let [startStr, targetsStr] := l.split "-" |> Std.Iter.toList then
      let start := startStr.toNat!
      for t in targetsStr.split "," do
        let target := t.toNat!
        graph := graph.alter start (fun
          | none => some [target]
          | some ts => some (target :: ts)
        )
        graph := graph.alter target (fun
          | none => some [start]
          | some ts => some $ start :: ts
        )
    else
      panic! s!"failed to split {l}"
  return graph

def solve (path: System.FilePath) : IO Unit := do
  IO.print s!"Solving {path}: "
  timeit "\ttook" do
    let lines <- IO.FS.lines path
    let g := parseGraph lines
    let mut q := []
    let mut edgeDistance := Std.HashMap.emptyWithCapacity
    for (s, ts) in g do
      if ts.length < 4 then
        q := s :: q
        edgeDistance := edgeDistance.insert s 0

    while !q.isEmpty do
      let n := q.head!
      q := q.tail!
      for t in g.get! n do
        if !edgeDistance.contains t then
          let d := 1 + edgeDistance.get! n
          edgeDistance := edgeDistance.insert t d
          q := q ++ [t]

    let mut maxDistance := 0
    let mut maxAt := none
    for (n, d) in edgeDistance do
      if d > maxDistance then
        maxDistance := d
        maxAt := some n

    IO.println maxAt.get!

public def main : IO Unit := do
  let entries <- System.FilePath.readDir "Inputs"
  let paths := entries.filter (·.fileName.startsWith "Day06_")
  IO.println "[Part 1]"
  paths.forM (solve ·.path)
