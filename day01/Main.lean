import Std

def counts (lines : Array String) : Array (Nat × Nat) := Id.run do
  let mut m : Std.HashMap Nat Nat := {}
  for line in lines do
    let k := line.toNat!
    m := m.insert k (m.getD k 0 + 1)
  return m.toArray

def part1 (lines : Array String) : IO Unit := do
  let ans : Nat := counts lines
    |>.qsort (fun a b => a.2 > b.2)
    |>.take 3
    |>.map Prod.fst
    |>.foldl (· * ·) 1
  IO.println s!"Part 1: {ans}"

def part2 (lines : Array String) : IO Unit := do
  let ans : Nat := counts lines
    |>.qsort (fun a b => a.2 < b.2)
    |>.take 3
    |>.map Prod.fst
    |>.foldl (· * ·) 1
  IO.println s!"Part 2: {ans}"

def main : IO Unit := do
  let lines ← IO.FS.lines "input1.txt"
  part1 lines
  part2 lines
