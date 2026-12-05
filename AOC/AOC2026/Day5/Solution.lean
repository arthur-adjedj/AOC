import AOC.Utils
import Lean
open Lean

def Std.TreeSet.map {α : Type u} {cmpα : α → α → Ordering} {β : Type v} {cmpβ : β → β → Ordering} (b : α → β) (as : Std.TreeSet α cmpα) : Std.TreeSet β cmpβ := as.foldl (init := {}) (·.insert <| b ·)

def Std.TreeSet.flatMap {α : Type u} {cmpα : α → α → Ordering} {β : Type v} {cmpβ : β → β → Ordering} (b : α → Std.TreeSet β cmpβ) (as : Std.TreeSet α cmpα) : Std.TreeSet β cmpβ := as.foldl (init := {}) (· ∪ b ·)

def Nat.toFinDigitsCore (base : Nat) [NeZero base] : Nat → Nat → List Nat → List Nat
  | 0,      _, ds => ds
  | fuel+1, n, ds =>
    let d  := n % base ;
    let n' := n / base;
    if n' = 0 then d::ds
    else toFinDigitsCore base fuel n' (d::ds)

def Nat.toFinDigits (base : Nat) [NeZero base] (n : Nat) : Array Nat :=
  toFinDigitsCore base (n+1) n [] |>.toArray

def Nat.ofFinDigits (base : Nat) [NeZero base] (digits : Array Nat) : Nat :=
  digits.foldl (init := 0) fun acc d => acc * base + d

/- to avoid duplicates in the results treeset, we remove any leading zeros from the digits arrays. Another option would be to use a comparison function which takes leading zeroes into account to order said treeset
Special case: `0` gets normalized to `#[0]` rather than `#[]`. Otherwise, applying `[0->n]` on `0` would give back `0` rather than `n`/ -/
def normalize (digits : Array Nat) : Array Nat := Id.run do
  for i in [:digits.size] do
    if digits[i]! != 0 then
      return digits[i:].toArray
  return #[0]

#guard normalize #[0,0,1,0] == #[1,0]

namespace AOC2026.Day5

inductive Button where
  | appends (n : Nat)
  | mult (n : Nat)
  | div (n : Nat)
  | replace (prev new : Nat)
  | octal
  | rightShift
deriving BEq, Repr
open Button

def Button.apply : Button → Array Nat → Array Nat
  | appends n, ds => ds ++ Nat.toFinDigits 10 n
  | mult n, ds => Nat.toFinDigits 10 (n * Nat.ofFinDigits 10 ds)
  | div n, ds => Nat.toFinDigits 10 (Nat.ofFinDigits 10 ds / n)
  | replace prev new, ds => ds.map fun k => if k = prev then new else k
  | octal, ds => Nat.toFinDigits 8 (Nat.ofFinDigits 10 ds)
  | rightShift, ds => ds.pop

#guard (appends 3).apply #[] == #[3]
#guard (appends 3).apply #[3] == #[3,3]
#guard (mult 11).apply #[1,2,3] == #[1,3,5,3]
#guard (replace 1 8).apply #[1,0,1] == #[8,0,8]
#guard octal.apply #[1,2,3] == #[1,7,3]
#guard octal.apply #[1,7,3] == #[2,5,5]
#guard rightShift.apply #[1,7,3] == #[1,7]
#guard rightShift.apply #[] == #[]

declare_syntax_cat button
syntax "[" noWs num noWs "]" : button
syntax "[*"noWs num noWs "]": button
syntax "[/"noWs num noWs "]": button
syntax "[" noWs num noWs "->" noWs num noWs "]": button
syntax "[oct]": button
syntax "[bksp]": button
declare_syntax_cat buttons
syntax button* : buttons

def _root_.Lean.Syntax.toButton : Syntax → Option Button
  | `(button|[$n:num]) => appends n.getNat
  | `(button|[*$n:num]) => mult n.getNat
  | `(button|[/$n:num]) => div n.getNat
  | `(button|[$n:num->$k:num]) => replace n.getNat k.getNat
  | `(button|[oct]) => octal
  | `(button|[bksp]) => rightShift
  | _ => none

def _root_.Lean.Syntax.toButtons : Syntax → Option (Array Button)
  | `(buttons|$[$buttons:button]* ) => do
    let mut res := Array.mkEmpty buttons.size
    for b in buttons do
      let b ← b.raw.toButton
      res := res.push b
    return res
  | _ => none

def parseButtons (s : String) : CoreM (Option (Array Button)) := do
  let .ok stx := Lean.Parser.runParserCategory (← getEnv) `buttons s | return none
  return stx.toButtons

def getSum (buttons : Array Button) : Nat := Id.run do
  let mut res : Std.TreeSet (Array Nat) := {#[0]}
  for _ in [:3] do
    res := res.flatMap fun ds => buttons.foldl (init := {}) fun acc b => acc.insert <| normalize <| b.apply ds
  let sum : Nat := res.foldl (init := 0) (· + Nat.ofFinDigits 10 ·)
  return sum

def test (line : String) : CoreM Nat := do
  let some buttons ← parseButtons line | throwError "uh"
  return getSum buttons

def part₁ : CoreM Nat := do
  let #[line] ← IO.FS.lines #"input"# | throwError "uh"
  let some buttons ← parseButtons line | throwError "uh"
  return getSum buttons

/-- info: 4268 -/
#guard_msgs in
#eval test "[9] [*9] [/2] [1->9] [oct] [bksp]"

--#eval part₁

def getSum' (buttons : Array Button) : Nat := Id.run do
  let mut res : Std.TreeSet (Array Nat) := {#[0]}
  while true do
    let newRes := res.flatMap fun ds => buttons.foldl (init := {}) fun acc b =>
      let new := normalize <| b.apply ds
      if new.size > 4 then acc else
        acc.insert new
    if newRes.size = res.size then break else
      res := newRes
  let sum : Nat := res.foldl (init := 0) (· + Nat.ofFinDigits 10 ·)
  return sum

def test' (line : String) : CoreM Nat := do
  let some buttons ← parseButtons line | throwError "uh"
  return getSum' buttons

/-- info: 35332647 -/
#guard_msgs in
#eval test' "[9] [*9] [/2] [1->9] [oct] [bksp]"

def part₂ : CoreM Nat := do
  let #[line] ← IO.FS.lines #"input"# | throwError "uh"
  let some buttons ← parseButtons line | throwError "uh"
  return getSum' buttons

--#eval part₂
