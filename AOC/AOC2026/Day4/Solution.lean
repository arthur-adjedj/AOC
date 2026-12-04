import AOC.Utils

attribute [grind →] Membership.mem.lower
grind_pattern Nat.mod_lt => 0 < y, x % y
macro_rules | `(tactic|get_elem_tactic_extensible) => `(tactic|grind)

namespace AOC2026.Day4

inductive Color where
  | red | orange | yellow | green | blue | violet
deriving BEq
open Color

def _root_.Char.toColor? : Char → Option Color
  | 'r' => red
  | 'o' => orange
  | 'y' => yellow
  | 'g' => green
  | 'b' => blue
  | 'v' => violet
  | _ => none

def tryUnify (line code: Array (Option Color)) (codeok : 0 < code.size := by get_elem_tactic): Bool := Id.run do
  let mut codeisok := Subtype.mk code codeok
  for h : i in [0:line.size] do
    let ⟨code, codeok⟩ := codeisok
    match line[i], code[i % code.size] with
      | none, _ => ()
      | some c, none => codeisok := ⟨code.set (i % code.size) (some c) (Nat.mod_lt _ codeok),by grind⟩
      | some c₁, some c₂ => if c₁ != c₂ then return false
  return true

def minInstructions (line : String) : Nat := Id.run do
  let line := line.toArray.map (·.toColor?)
  for h : i in [1:line.size] do
    if tryUnify line (Array.replicate i none) then
      return i
  return line.size

#guard minInstructions "???v??y" == 2
#guard minInstructions "??b?????" == 1

def part₁ : IO Nat := do
  let lines ← IO.FS.lines #"input"#
  return lines.foldl (init := 0) (· + minInstructions ·)

-- #eval part₁

def part₂ : IO Nat := do
  let lines ← IO.FS.lines #"input"#
  let line := lines.foldl (init := "") String.append
  return minInstructions line

-- #eval part₂
