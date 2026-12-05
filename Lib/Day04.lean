module
import Std.Data.HashSet.Basic

abbrev Instr := Char
abbrev Barcode := Array Instr

def generateBarcode (length: Nat) (instructions: List Instr) : Barcode :=
  let unit := instructions.length
  let repetitions := (length / unit) + ((length % unit != 0).toNat)
  Nat.repeat (· ++ instructions) repetitions []
    |> List.take length
    |> List.toArray


def compareInstruction (i1: Instr) (i2: Instr) : Ordering :=
  if i1 == '?' || i2 == '?' then
    Ordering.eq
  else
    compare i1 i2

def compareBarcode (b1: Barcode) (b2: Barcode) : Ordering :=
  Array.compareLex compareInstruction b1 b2

partial def findMinRequiredInstructions'
  (barcode: Barcode)
  (seeds: List (List Instr))
  (vocab: List Instr)
: Option (List Instr) :=
  match seeds with
  | [] => none
  | seed :: seeds' => Id.run do
    if seed.length > barcode.size then
      return none

    if seed.length > 0 then
      let barcode' := generateBarcode barcode.size seed
      if compareBarcode barcode barcode' == Ordering.eq then
        return some seed

    if seed.length == barcode.size then
      return findMinRequiredInstructions' barcode seeds' vocab

    let nextIdx := seed.length
    let nextInstr := barcode[nextIdx]!
    let alternatives := if nextInstr == '?' then vocab else [nextInstr]
    return findMinRequiredInstructions' barcode (seeds' ++ alternatives.map seed.concat) vocab

def findMinRequiredInstructions (barcode: Barcode) : Option (List Instr) :=
  let vocab := Std.HashSet.ofArray $ barcode.filter (· != '?')
  let vocab' := if vocab.isEmpty then ['r'] else vocab.toList
  findMinRequiredInstructions' barcode [[]] vocab'

def solvePart1 (path: System.FilePath) : IO Unit := do
  IO.print s!"Solving {path}: "
  timeit "\ttook" do
    let lines <- IO.FS.lines path
    -- IO.println ""
    -- for l in lines do
    --   IO.print s!"{l}: "
    --   IO.println (findMinRequiredInstructions l.chars.toList |> Option.map String.ofList)

    lines.map (·.chars.toArray |> findMinRequiredInstructions |> Option.get! |> List.length)
      |> Array.sum
      |> IO.println

def solvePart2 (path: System.FilePath) : IO Unit := do
  IO.print s!"Solving {path}: "
  timeit "\ttook" do
    let lines <- IO.FS.lines path
    -- IO.println ""
    -- for l in lines do
    --   IO.print s!"{l}: "
    --   IO.println (findMinRequiredInstructions l.chars.toList |> Option.map String.ofList)

    lines.flatMap (·.chars.toArray)
      |> findMinRequiredInstructions
      |> Option.get!
      |> List.length
      |> IO.println

public def main : IO Unit := do
  let entries <- System.FilePath.readDir "Inputs"
  let paths := entries.filter (·.fileName.startsWith "Day04_")
  IO.println "[Part 1]"
  paths.forM (solvePart1 ·.path)
  IO.println "[Part 2]"
  paths.forM (solvePart2 ·.path)
