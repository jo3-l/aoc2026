import Aoc2026.Util.List
import Std
open Std (HashMap)

namespace Aoc2026.Day1

def parseInput (input : String) : Option (List Int) :=
  input.lines.toList.mapM (·.toInt?)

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

end Aoc2026.Day1
