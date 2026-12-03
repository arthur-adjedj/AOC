import AOC.Utils

namespace AOC2026.Day3

abbrev Grid (n k : Nat) := Vector (Vector Bool n) k

def Grid.mkEmpty (n k : Nat) : Grid n k := Vector.replicate _ (Vector.replicate _ false)

def Grid.set {n k : Nat} (g : Grid n k) (i : Fin n) (j : Fin k) (b : Bool) : Grid n k :=
  Vector.set g j.1 (g[j].set i b)

instance : GetElem (Grid n k) Nat (Vector Bool n) fun _ i => i < k where
  getElem g i h := g[i]'h

def mkGrid (lines : Array (Array Char)) : Option ((n k : Nat) × Grid n k) := Id.run do
  if _ : lines.size = 0 then
    dbg_trace "no lines"
    return none
  else
  let mut grid := Grid.mkEmpty lines[0].size lines.size
  for h : i in [0:lines.size] do
    let line := lines[i]
    if a : line.size ≠ lines[0].size then
      return none
    else
      for h₂ : j in [0:line.size] do
        have : j < lines[0].size := by
          simp only [ne_eq, Decidable.not_not] at a
          rw [← a]
          get_elem_tactic
        let c := line[j]
        if c == '#' then
          grid := grid.set ⟨j, ‹_›⟩ ⟨i, by get_elem_tactic⟩ true
  return some ⟨_, _, grid⟩

def Grid.nsquares {n k : Nat} (g : Grid n k) : Nat := Id.run do
  let mut res := 0
  for ht : t in [0:k] do
    let line := g[t]
    for hl : left in [0:n] do
        unless line[left] do continue
        for hr : right in [left+1:n] do
          unless line[right] do continue
          let b := t + right - left
          let some botLine := g[b]? | continue
          if botLine[left] && botLine[right] then
            res := res + 1
  return res

def part₁ : IO Nat := do
  let lines ← IO.FS.lines #"input"#
  let lines := lines.map String.toArray
  let some ⟨_,_,grid⟩ := mkGrid lines | throw <| .userError "invalid grid"
  return grid.nsquares

def test (s : String) : Nat := Id.run do
  let lines := s.split "\n" |>.toArray |>.map (·.toString.toArray)
  let some ⟨_,_,grid⟩ := mkGrid lines | unreachable!
  return grid.nsquares

#guard test "#...#\n.....\n.....\n.....\n#...#" == 1

-- #eval part₁

def Grid.nsquaresRotated {n k : Nat} (g : Grid n k) : Nat := Id.run do
  let mut res := 0
  for ht : t in [0:k] do
    let line := g[t]
    for hl : left in [0:n] do
        unless line[left] do continue
        -- dbg_trace "top left: {(t,left)}"
        -- dbg_trace "max right: {n - left - 1}"
        for hr : right in [1:n - left] do
          for ho : offset in [0:k-t] do
            let some rightLine := g[t + offset]? | continue
            let some true := rightLine[left + right]? | continue
            -- dbg_trace "top right: {(t + offset, left + right)} (offset := {offset})"
            unless left >= offset do continue
            let some botLeftLine := g[t + right]? | continue
            -- dbg_trace "bot left line: {t + right}"
            let some true := botLeftLine[left - offset]? | continue
            -- dbg_trace "bot left row: {left - offset}"
            let some botRightLine := g[t + offset + right]? | continue
            -- dbg_trace "bot right line: {t + offset + right}"
            unless left + right >= offset do continue
            -- dbg_trace "ok"
            let some true := botRightLine[left + right - offset]? | continue
            -- dbg_trace "bot right row: {left + right - offset}"
            -- dbg_trace s!"({(t,left)},{(t+offset,left+right)},{(t+right,left-offset)},{(t+offset+right,right-offset)})"
            res := res + 1
  return res

def part₂ : IO Nat := do
  let lines ← IO.FS.lines #"input"#
  let lines := lines.map String.toArray
  let some ⟨_,_,grid⟩ := mkGrid lines | throw <| .userError "invalid grid"
  return grid.nsquaresRotated

def test' (s : String) : Nat := Id.run do
  let lines := s.split "\n" |>.toArray |>.map (·.toString.toArray)
  let some ⟨_,_,grid⟩ := mkGrid lines | unreachable!
  return grid.nsquaresRotated

/-
#...#
.....
.....
.....
#...#
-/
#guard test' "#...#\n.....\n.....\n.....\n#...#"  == 1

/-
.#...
....#
.....
#....
...#.-/
#guard test' ".#...\n....#\n.....\n#....\n...#."  == 1

/-
..#..
.....
#...#
.....
..#..-/
#guard test' "..#..\n.....\n#...#\n.....\n..#.." == 1

/-
....#..
.......
#......
.......
......#
.......
..#....-/
#guard test' "....#..\n.......\n#......\n.......\n......#\n.......\n..#...." == 1

/-
#..#..#
.......
.......
#..#..#
.......
.......
#..#..#-/
#guard test' "#..#..#\n.......\n.......\n#..#..#\n.......\n.......\n#..#..#" == 6

/-
..#....
....#..
.#....#
...#...
#....#.
..#....
....#..-/
#guard test' "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#.." == 6

/-
#.###
.##.#
##.##
.#.#.
.##.#-/
#guard test' "#.###\n.##.#\n##.##\n.#.#.\n.##.#" == 5

/-
#######
#######
#######
#######
#######
#######
#######-/
#guard test' "#######\n#######\n#######\n#######\n#######\n#######\n#######" == 196

-- #eval part₂
