import Std
import Init.Data.Nat.Sqrt.Basic

-- Length of the string after step n.
def totalLength (m n : Nat) : Nat :=
  m + n * (n + 1) / 2

-- Determine which step introduced position p.
def findStep (m p : Nat) : Nat :=
  let d := p - m
  let n := (Nat.sqrt (8 * d + 1) - 1) / 2
  if totalLength m n ≥ p then
    n
  else
    n + 1

-- Find the original position of a copied character.
def previousPosition (m p : Nat) : Nat :=
  let n := findStep m p
  let ℓ := totalLength m (n - 1)
  ℓ + 2 * n - p

-- Trace a position back to the original seed.
def seedPosition (m : Nat) : Nat → Nat → Nat
  | 0, p => p
  | fuel + 1, p =>
    if p ≤ m then
      p
    else
      seedPosition m fuel (previousPosition m p)

-- Find a character without generating the string.
def charAt (seed : Array Char) (p : Nat) : Char :=
  let i := seedPosition seed.size p p
  seed[i - 1]!

-- Construct only the requested password.
def solve (seed : String) (start len : Nat) : String :=
  let letters := seed.toList.toArray
  String.ofList (
    (List.range len).map fun i =>
      charAt letters (start + i)
  )

def main : IO Unit := do
  let seed := "mjncshkq"
  let start := 1405
  let len := 16
  let offset := 100000000000000

  let part₁ := solve seed start len
  let part₂ := solve seed (start + offset) len

  IO.println s!"Part 1: {part₁}"
  IO.println s!"Part 2: {part₂}"
