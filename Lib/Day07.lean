module
import Std.Data.HashMap.Basic

abbrev Coord := Int × Int

inductive Instruction where
  | at (coord: Coord)
  | from (delta: Coord) (src: String)
  | between (loc1: String) (loc2: String)
deriving Inhabited

partial def findLocation (loc: String) (insts: Std.HashMap String Instruction) : Option Coord := do
  let inst <- insts.get? loc
  match inst with
  | Instruction.at coord =>
    return coord
  | Instruction.from (dx, dy) src => do
    let (srcX, srcY) <- findLocation src insts
    return (srcX + dx, srcY + dy)
  | Instruction.between loc1 loc2 => do
    let (x1, y1) <- findLocation loc1 insts
    let (x2, y2) <- findLocation loc2 insts
    return ((x1 + x2) / 2, (y1 + y2) / 2)

def parseIntWithSign (s: String) : Int :=
  (s.dropPrefix "+").toInt!

def parseCoord (s: String) : Coord :=
  match s.split "," |> Std.Iter.toList |> List.map (·.toString) with
  | [xStr, yStr] => (parseIntWithSign xStr, parseIntWithSign yStr)
  | _ => panic! s!"unable to parse coord {s}"

def parseInstruction (line: String) : String × Instruction :=
  match line.split " is " |> Std.Iter.toList |> List.map (·.toString) with
  | [loc, rest] =>
    let segments := rest.split " " |> Std.Iter.toList |> List.map (·.toString)
    if segments[0]! == "at" then
      (loc, Instruction.at (parseCoord segments[1]!))
    else if segments[0]! == "between" then
      (loc, Instruction.between segments[1]! segments[3]!)
    else if segments[1]! == "from" then
      (loc, Instruction.from (parseCoord segments[0]!) segments[2]!)
    else
      panic! s!"unable to parse instruction {line}"
  | _ =>
    panic! s!"unable to parse instruction {line}"

def solve (path: System.FilePath) : IO Unit := do
  IO.print s!"Solving {path}: "
  timeit "\ttook" do
    let lines <- IO.FS.lines path
    let insts := Std.HashMap.insertMany Std.HashMap.emptyWithCapacity (lines.map parseInstruction)
    for (x, y) in findLocation "SHOVEL" insts do
      IO.println s!"{x},{y}"

public def main : IO Unit := do
  let entries <- System.FilePath.readDir "Inputs"
  let paths := entries.filter (·.fileName.startsWith "Day07_")
  IO.println "[Part 1]"
  paths.forM (solve ·.path)
