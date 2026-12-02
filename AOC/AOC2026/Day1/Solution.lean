import AOC.Utils

namespace AOC2026.Day1

def inc (m : Std.HashMap Nat Nat) (n : Nat) :=
  if m.contains n then m.modify n (·+1)
  else m.insert n 1

def part (partOne? : Bool) : IO Nat := do
  let lines ← IO.FS.lines #"input"#
  let mut count := {}
  for line in lines do
    count := inc count line.toNat!
  let sorted := count.toArray.mergeSort (fun (_,n₁) (_,n₂) => (if partOne? then (n₁ ≥ n₂) else (n₁ ≤ n₂)) )
  return sorted[0]!.fst * sorted[1]!.fst * sorted[2]!.fst

-- #eval part true
-- #eval part false
