import Std

def roygbv : Array Char := #['r', 'o', 'y', 'g', 'b', 'v']

def distance (a : Char) (b : Char) : Nat := Id.run do
  let ai := roygbv.idxOf? a |>.get!
  let mut bi := roygbv.idxOf? b |>.get!
  bi := if bi > ai then bi else bi + 6
  return bi - ai

def exxonsort (input: List Char) : List Char := Id.run do
  let mut output : List Char := []
  let chars : List Char := roygbv.toList
    |>.drop 1
    |>.append ['r']
    |>.reverse
  for x in chars do
    let count := input.count x
    output := output.append (List.replicate count x)
  output

def part1 (input : String) : IO Unit := do
  let (ans, _) := input.toList
    |>.foldl (fun (acc, prev) curr => (acc + distance prev curr, curr)) (0, 'r')
  IO.println s!"Part 1: {ans}"

def part2 (input : String) : IO Unit := do
  let exxon := exxonsort input.toList
  let (ans, _) := exxon
    |>.foldl (fun (acc, prev) curr => (acc + distance prev curr, curr)) (0, 'r')
  IO.println s!"Part 2: {ans}"

def main : IO Unit := do
  let lines ← IO.FS.lines "input1.txt"
  let input : String := lines[0]!
  part1 input
  part2 input
