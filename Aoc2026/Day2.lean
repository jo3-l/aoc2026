import Std
open Std (HashMap)

namespace Day2

inductive Color where
  | red | orange | yellow | green | blue | violet
  deriving DecidableEq, Hashable, Inhabited

def Color.all : List Color := [.red, .orange, .yellow, .green, .blue, .violet]
def Color.card : Nat := Color.all.length
def Color.index (c : Color) : Int := Color.all.idxOf c

def Color.distance (c : Color) (c' : Color) : Int :=
  let d := c'.index - c.index
  if d <= 0 then d + Color.card else d

def parseColor? (c : Char) : Option Color := match c with
  | 'r' => some .red
  | 'o' => some .orange
  | 'y' => some .yellow
  | 'g' => some .green
  | 'b' => some .blue
  | 'v' => some .violet
  | _ => none

def parseInput (prog : String) : Option (List Color) :=
  prog.trimAscii.chars.toList.mapM parseColor?

def travel (start : Color) (prog : List Color) : Int := match prog with
  | [] => 0
  | target :: rest => start.distance target + travel target rest

partial def rearrange (start : Color) (prog : List Color) : List Color :=
  go start (count prog {})
where
  go start counts :=
    if counts.isEmpty then [] else
      match counts.keys.maxOn? start.distance with
        | none => []
        | some c =>
          let updated := counts.alter c fun
            | some 1 => none
            | some n => some (n - 1)
            | _ => unreachable!
          go c updated

  count prog (counts : HashMap Color Int) := match prog with
    | [] => counts
    | c :: rest =>
      let updated := counts.alter c fun
        | some n => some (n + 1)
        | none => some 1
      count rest updated

def solve (prog : List Color) : Int × Int :=
  let startColor := Color.red

  let part1 := travel startColor prog
  let part2 := rearrange startColor prog |> travel startColor
  (part1, part2)

end Day2
