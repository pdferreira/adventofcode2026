module
public import Std.Data.HashMap

public def frequency {α} [BEq α] [Hashable α] (es: List α) : Std.HashMap α Nat :=
  es.foldl (init := ∅) fun acc e =>
    acc.alter e fun
    | none => some 1
    | some n => some (n + 1)
