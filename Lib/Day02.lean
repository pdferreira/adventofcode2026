module
import Std.Data.HashMap.Basic
import Lib.Utils

def WAYPOINT_TEMPLATE : Array Char := "roygbv".chars.toArray

def WAYPOINTS_DISTANCE_SORTED : List Char := WAYPOINT_TEMPLATE[0]! :: WAYPOINT_TEMPLATE[1:].toListRev

def travel (currWp: Char) (nextWp: Char) : Nat :=
  let currIdx := WAYPOINT_TEMPLATE.idxOf currWp
  let nextIdx := WAYPOINT_TEMPLATE.idxOf nextWp
  if currIdx >= nextIdx then
    (WAYPOINT_TEMPLATE.size - currIdx) + nextIdx
  else
    nextIdx - currIdx

def solvePart1 (path: System.FilePath) : IO Unit := do
  IO.print s!"Solving {path}: "
  let line <- IO.FS.readFile path
  let (_, distance) := line.chars.fold (init := ('r', 0)) $ fun (currWp, d) nextWp =>
    (nextWp, d + travel currWp nextWp)
  IO.println distance

def solvePart2 (path: System.FilePath) : IO Unit := do
  IO.print s!"Solving {path}: "
  let line <- IO.FS.readFile path
  let wpFrequency := frequency line.chars.toList
  let (_, distance) := WAYPOINTS_DISTANCE_SORTED.foldl (init := ('r', 0)) $ fun (currWp, d) nextWp =>
    let freq := wpFrequency.getD nextWp (fallback := 0)
    if freq == 0 then
      (currWp, d)
    else
      (nextWp, d + travel currWp nextWp + (freq - 1) * WAYPOINT_TEMPLATE.size)

  IO.println distance

public def main : IO Unit := do
  let entries <- System.FilePath.readDir "Inputs"
  let inputPaths := entries.filter (·.fileName.startsWith "Day02_input")
  let part1ExamplePaths := entries.filter (·.fileName.startsWith "Day02_part1_")
  IO.println "[Part 1]"
  (part1ExamplePaths ++ inputPaths).forM (solvePart1 ·.path)
  IO.println "[Part 2]"
  let part2ExamplePaths := entries.filter (·.fileName.startsWith "Day02_part2_")
  (part2ExamplePaths ++ inputPaths).forM (solvePart2 ·.path)
