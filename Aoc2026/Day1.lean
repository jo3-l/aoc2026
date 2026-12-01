import Std
open Std (HashMap Iter)

namespace Day1

def parseInput (input : String) : Option (List Int) :=
  input.lines.toList.mapM (·.toInt?)

def sortByReverse [Ord β] (key : α -> β) (xs : List α) : List α :=
  xs.mergeSort fun a b => (compareOn key a b).isGE

def solve (ids: List Int) : Int × Int := Id.run do
  let mut freq : HashMap Int Int := {}
  for id in ids do
    freq := freq.alter id fun
      | some n => some (n + 1)
      | none => some 1

  let mostCommon := freq.toList |> sortByReverse (·.snd) |> List.map (·.fst)
  let part1 := mostCommon.take 3 |> List.prod
  let part2 := mostCommon.drop (mostCommon.length - 3) |> List.prod
  (part1, part2)

end Day1
