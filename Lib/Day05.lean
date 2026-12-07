module
import Std.Data.HashMap.Basic
import Std.Data.Iterators.Producers.Empty

inductive Button where
  | number (n: Nat)
  | mult (n: Nat)
  | div (n: Nat)
  | replace (s: Char) (t: Char)
  | oct
  | backspace
deriving Inhabited

instance : ToString Button where
  toString (b: Button) : String :=
    match b with
    | Button.number n => s!"[{n}]"
    | Button.mult n => s!"[*{n}]"
    | Button.div n => s!"[/{n}]"
    | Button.replace s t => s!"[{s}->{t}]"
    | Button.oct => "[oct]"
    | Button.backspace => "[bksp]"

def parseDigit (c: Char) : Nat := c.toNat - '0'.toNat

def parseButton (s: String) : Button :=
  let label := ((s.drop 1).dropEnd 1).chars.toList
  match label with
  | [d] => Button.number $ parseDigit d
  | ['*', d] => Button.mult $ parseDigit d
  | ['/', d] => Button.div $ parseDigit d
  | [src, '-', '>', tgt] => Button.replace src tgt
  | ['o', 'c', 't'] => Button.oct
  | ['b', 'k', 's', 'p'] => Button.backspace
  | other => panic! s!"unknown button {other}"

def octal (v: Nat) : Nat :=
  if v < 8 then v
  else
    octal (v / 8) * 10 + (v % 8)

def evalStep (v: Nat) (b: Button) : Nat :=
  match b with
  | Button.number n => v * 10 + n
  | Button.mult n => v * n
  | Button.div n => v / n
  | Button.replace s t => String.toNat! ((toString v).replace s t.toString)
  | Button.oct => octal v
  | Button.backspace =>
    let digits := Nat.toDigits 10 v
    if digits.length == 1 then
      0
    else
      Nat.ofDigitChars 10 (digits.take (digits.length - 1)) 0

def combinations {α: Type} (n: Nat) (vs: List α) : List (List α) := Id.run do
  let mut cs := [[]]
  let mut prevCs := cs
  for _ in 1 ...= n do
    prevCs := prevCs.flatMap (fun c => vs.map (· :: c))
    cs := cs ++ prevCs
  return cs

def solve (path: System.FilePath) : IO Unit := do
  IO.print s!"Solving {path}: "
  timeit "\ttook" do
    let line <- IO.FS.readFile path
    let buttons := line.split " " |> Std.Iter.map (parseButton ·.toString) |> Std.Iter.toList
    let mut uniqueRes := Std.HashMap.emptyWithCapacity

    for bs in combinations 3 buttons do
      let res := bs.foldl evalStep 0
      uniqueRes := uniqueRes.insertIfNew res bs

    IO.println uniqueRes.keys.sum

public def main : IO Unit := do
  let entries <- System.FilePath.readDir "Inputs"
  let paths := entries.filter (·.fileName.startsWith "Day05_")
  IO.println "[Part 1]"
  paths.forM (solve ·.path)
