import AOC.Utils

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

def tryUnify (line code: Array (Option Color)) : Bool := Id.run do
  let mut code := code
  for i in [0:line.size] do
    match line[i]!, code[i % code.size]! with
      | none, _ => ()
      | some c, none => code := code.set! (i % code.size) (some c)
      | some c₁, some c₂ => if c₁ != c₂ then return false else continue
  return true

def minInstructions (line : String) : Nat := Id.run do
  let line := line.toArray.map (·.toColor?)
  for i in [1:line.size] do
    if tryUnify line (Array.replicate i none) then
      return i
  return line.size

#guard minInstructions "o??v???y" == 5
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
