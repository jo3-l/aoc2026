import Std
open Std (HashMap)

namespace Aoc2026

def sortBy [LE β] [DecidableLE β] (key : α -> β) (xs : List α) : List α :=
  xs.mergeSort fun a b => key a <= key b

def sortByReverse [LE β] [DecidableLE β] (key : α -> β) (xs : List α) : List α :=
  xs.mergeSort fun a b => key a >= key b

def frequencyTable [BEq α] [Hashable α] (xs : List α) : HashMap α Nat :=
  xs.foldl incrementCount {}
where
  incrementCount table k := table.alter k fun
    | some n => some (n + 1)
    | none => some 1

end Aoc2026
