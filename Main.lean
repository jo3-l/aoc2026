import Aoc2026.Day1

def main : IO Unit := do
  let input <- IO.FS.readFile "data/day1/input.txt"
  let some ids := Day1.parseInput input
  | throw (IO.userError "invalid input")

  let ans := Day1.solve ids
  IO.println s!"{ans}"
