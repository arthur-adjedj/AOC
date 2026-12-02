import AOC.Utils

namespace AOC2026.Day2

inductive Color where
  | red | orange | yellow | green | blue | violet
deriving BEq, Inhabited, Repr
open Color

def _root_.Char.toColor : Char → Color
  | 'r' => red
  | 'o' => orange
  | 'y' => yellow
  | 'g' => green
  | 'b' => blue
  | 'v' => violet
  | _ => unreachable!

def Color.toFin : Color → Fin 6
  | red => 0
  | orange => 1
  | yellow => 2
  | green => 3
  | blue => 4
  | violet => 5

def Color.toInt : Color → Int := (·.toFin.toNat)

def _root_.Fin.toColor : Fin 6 → Color
  | 0 => red
  | 1 => orange
  | 2 => yellow
  | 3 => green
  | 4 => blue
  | 5 => violet

def Color.step (prev next : Color) : Nat :=
  if prev == next then 6 else (next.toInt - prev.toInt) % 6 |>.toNat

#guard red.step orange == 1
#guard orange.step blue == 3
#guard blue.step blue == 6
#guard blue.step violet == 1
#guard blue.step yellow == 4
#guard violet.step blue == 5

def dist (s: String): Nat :=
  s.foldl (init := (red, 0)) (fun (prev, acc) next => (next.toColor, acc + prev.step next.toColor)) |>.snd

#guard dist "roygbv" == 11
#guard dist "vbgyor" == 30
#guard dist "vvvvvv" == 35

def part₁ : IO Nat := do
  let #[line] ← IO.FS.lines #"input"# | throw <| .userError "ohno"
  return dist line

-- #eval part₁

structure Bundle where
  red : Nat
  orange : Nat
  yellow : Nat
  green : Nat
  blue : Nat
  violet : Nat
deriving BEq, Repr

def Bundle.empty : Bundle :=  ⟨0,0,0,0,0,0⟩

def Bundle.color (b : Bundle): Color → Nat
  | .red => b.red
  | .orange => b.orange
  | .yellow => b.yellow
  | .green => b.green
  | .blue => b.blue
  | .violet => b.violet

def Bundle.extractColorNum (b : Bundle): Color → Bundle × Nat
  | .red => ({b with red := 0}, b.red)
  | .orange => ({b with orange := 0}, b.orange)
  | .yellow => ({b with yellow := 0}, b.yellow)
  | .green => ({b with green := 0}, b.green)
  | .blue => ({b with blue := 0}, b.blue)
  | .violet => ({b with violet := 0}, b.violet)

def Bundle.incrColor (b : Bundle): Color → Bundle
  | .red => {b with red := b.red + 1}
  | .orange => {b with orange := b.orange + 1}
  | .yellow => {b with yellow := b.yellow + 1}
  | .green => {b with green := b.green + 1}
  | .blue => {b with blue := b.blue + 1}
  | .violet => {b with violet := b.violet + 1}

def nextBestColor (curr : Color) (b : Bundle) : Option Color := Id.run do
  let currNum := curr.toInt
  for n in [1:6] do
    let newColorNum := Fin.ofNat 6 ((currNum - n) % 6).toNat
    let newColor := newColorNum.toColor
    if b.color newColor != 0 then
      return newColor
  assert! b == .empty
  return none

def res (line : String) : Nat := Id.run do
  let mut bundle : Bundle := line.foldl (init := .empty) fun b c => b.incrColor c.toColor
  let mut res := 0
  let (newBundle, n) := bundle.extractColorNum red
  bundle := newBundle
  res := res + 6 * n
  let mut prevColor := red
  while let some next := nextBestColor prevColor bundle do
    let stepSize := prevColor.step next
    res := res + stepSize
    let (newBundle, n) := bundle.extractColorNum next
    bundle := newBundle
    res := res + 6 * (n-1)
    prevColor := next
  return res

#guard res "rybryb" == 32
#guard res "vrvbvg" == 33
#guard res "groovyyoyo" == 55
#guard res "roygbvroygbvroygbv" == 103

def part₂ : IO Nat := do
  let #[line] ← IO.FS.lines #"input"# | throw <| .userError "ohno"
  return res line

-- #eval part₂
