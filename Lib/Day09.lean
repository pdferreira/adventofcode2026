module

def inferTrace (board: Array (Array Char)) (i: Nat) (j: Nat) : Option Char :=
  let canConnectTop := i > 0 && ['|', '7', 'F', '.'].contains board[i-1]![j]!
  let canConnectBottom := i + 1 < board.size && ['|', 'L', 'J', '.'].contains board[i+1]![j]!
  let canConnectLeft := j > 0 && ['-', 'F', 'L', '.'].contains board[i]![j-1]!
  let canConnectRight := j + 1 < board[0]!.size && ['-', '7', 'J', '.'].contains board[i]![j+1]!

  let knownTop := i <= 0 || !['.'].contains board[i-1]![j]!
  let knownBottom := i + 1 >= board.size || !['.'].contains board[i+1]![j]!
  let knownLeft := j <= 0 || !['.'].contains board[i]![j-1]!
  let knownRight := j + 1 >= board[0]!.size || !['.'].contains board[i]![j+1]!

  let knownTopDir := i <= 0 || !['.', '-', 'L', 'J'].contains board[i-1]![j]!
  let knownBottomDir := i + 1 >= board.size || !['.', '-', '7', 'F'].contains board[i+1]![j]!
  let knownLeftDir := j <= 0 || !['.', '|', 'J', '7'].contains board[i]![j-1]!
  let knownRightDir := j + 1 >= board[0]!.size || !['.', '|', 'F', 'L'].contains board[i]![j+1]!

  let available := [canConnectTop, canConnectBottom, canConnectLeft, canConnectRight].count true
  if available < 2 then
    none
  -- else if available > 2 && [knownTopDir, knownBottomDir, knownLeftDir, knownRightDir].count true < 3 then
  --   none
  else if canConnectTop then
    if canConnectBottom && knownLeftDir && knownRightDir then
      some '|'
    else if canConnectLeft && knownBottomDir && knownRightDir then
      some 'J'
    else if canConnectRight && knownLeftDir && knownBottomDir then
      some 'L'
    else
      none
  else if canConnectBottom then
    if canConnectLeft && knownRightDir then
      some '7'
    else if canConnectRight && knownLeftDir then
      some 'F'
    else
      none
  else if canConnectLeft && canConnectRight then
    some '-'
  else
    none

def inferTrace' (board: Array (Array Char)) (i: Nat) (j: Nat) : Option Char :=
  let top := if i > 0 then board[i-1]![j]! else '-'
  let bottom := if i + 1 < board.size then board[i+1]![j]! else '-'
  let left := if j > 0 then board[i]![j-1]! else '|'
  let right := if j + 1 < board[0]!.size then board[i]![j+1]! else '|'

  let cantConnectTop := ['-', 'L', 'J', '#'].contains top
  let cantConnectBottom := ['-', 'F', '7', '#'].contains bottom
  let cantConnectLeft := ['|', '7', 'J', '#'].contains left
  let cantConnectRight := ['|', 'F', 'L', '#'].contains right

  let mustConnectTop := ['|', '7', 'F'].contains top
  let mustConnectBottom := ['|', 'L', 'J'].contains bottom
  let mustConnectLeft := ['-', 'F', 'L'].contains left
  let mustConnectRight := ['-', '7', 'J'].contains right

  let possibilities := [
    ('L', fun () => cantConnectLeft && cantConnectBottom || mustConnectRight && mustConnectTop),
    ('7', fun () => cantConnectTop && cantConnectRight || mustConnectBottom && mustConnectLeft),
    ('|', fun () => cantConnectLeft && cantConnectRight || mustConnectTop && mustConnectBottom),
    ('-', fun () => cantConnectTop && cantConnectBottom || mustConnectLeft && mustConnectRight),
    ('F', fun () => cantConnectLeft && cantConnectTop || mustConnectRight && mustConnectBottom),
    ('J', fun () => cantConnectRight && cantConnectBottom || mustConnectLeft && mustConnectTop)
  ]
  possibilities.find? (·.snd ()) |> Option.map (·.fst)


def tracePrintingTime (trace: Char) : Nat :=
  match trace with
  | '|' => 2
  | '-' => 3
  | 'F' => 5
  | '7' => 7
  | 'L' => 11
  | 'J' => 13
  | _ => 0

def calcPrintingTime (trace: Char) (i: Nat) (j: Nat) : Nat :=
  (1 + i + j * 1000) * tracePrintingTime trace

def printBoard (board: Array (Array Char)) : IO Unit :=
  for b in board do
    IO.println (String.ofList b.toList)

def solve (path: System.FilePath) : IO Unit := do
  IO.print s!"Solving {path}: "
  timeit "\ttook" do
    let lines <- IO.FS.lines path
    let mut board := lines.map (·.chars.toArray)
    let mut changed := true
    while changed do
      let (board', _, c') := board.foldl (init := (board, 0, false)) $ fun (bs, i, c) b =>
        let (b', _, c') := b.foldl (init := (b, 0, c)) $ fun (ts, j, c) t =>
          if t != '.' then
            (ts, j + 1, c)
          else if let some t' := inferTrace' board i j then
            (ts.set! j t', j + 1, true)
          else
            (ts, j + 1, c)
        ((if c' then bs.set! i b' else bs), i + 1, c')

      changed := c'
      board := board'

    -- IO.println ""
    -- printBoard board
    -- IO.println ""
    IO.println (board.mapIdx (fun i b => b.mapIdx (fun j t => calcPrintingTime t i j) |> Array.sum) |> Array.sum)

public def main : IO Unit := do
  let entries <- System.FilePath.readDir "Inputs"
  let paths := entries.filter (·.fileName.startsWith "Day09_")
  IO.println "[Part 1]"
  paths.forM (solve ·.path)
