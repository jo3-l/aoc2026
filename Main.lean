import Aoc2026.Day2
open Aoc2026

def main : IO Unit := do
  let input <- IO.FS.readFile "data/day2/input.txt"
  let some prog := Day2.parseInput input
    | throw (IO.userError "invalid input")

  let ans := Day2.solve prog
  IO.println s!"{ans}"
