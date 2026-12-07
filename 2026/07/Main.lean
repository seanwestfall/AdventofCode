import Std
import Init.Data.Rat.Basic

set_option maxRecDepth 100000
set_option maxHeartbeats 0

abbrev Point := Int × Int

inductive Location where
  | absolute : Point → Location
  | relative : Point → String → Location
  | midpoint : String → String → Location
  deriving Repr

abbrev Instruction := String × Location
abbrev Known := Std.HashMap String Point

-- Vector addition
def add (p q : Point) : Point :=
  ⟨p.1 + q.1, p.2 + q.2⟩

-- Midpoint, requiring exact integer coordinates
def midpoint (p q : Point) : Option Point :=
  let x := p.1 + q.1
  let y := p.2 + q.2
  if x % 2 == 0 && y % 2 == 0 then
    some ⟨x / 2, y / 2⟩
  else
    none

-- Parse signed integers, including explicit + signs
def parseInt (s : String) : Option Int :=
  match s.toList with
  | '+' :: cs => (String.ofList cs).toInt?
  | _         => s.toInt?

def parsePoint (s : String) : Option Point := do
  match s.splitOn "," with
  | [x, y] =>
    let a ← parseInt x
    let b ← parseInt y
    return ⟨a, b⟩
  | _ => none

-- Parse the three instruction types
def parseLine (line : String) : Option Instruction := do
  match line.splitOn " " with
  | [name, "is", "at", coords] =>
    let p ← parsePoint coords
    return (name, .absolute p)

  | [name, "is", delta, "from", base] =>
    let p ← parsePoint delta
    return (name, .relative p base)

  | [name, "is", "between", a, "and", b] =>
    return (name, .midpoint a b)

  | _ => none

-- Evaluate a location using currently known points
def evaluate (known : Known)
    (loc : Location) : Option Point := do
  match loc with
  | .absolute p =>
    return p

  | .relative delta base =>
    let p ← known[base]?
    return add p delta

  | .midpoint a b =>
    let p ← known[a]?
    let q ← known[b]?
    midpoint p q

-- Perform one constraint propagation pass
def step (rules : List Instruction)
    (known : Known) : Known :=
  rules.foldl (fun acc (name, loc) =>
    if acc.contains name then
      acc
    else
      match evaluate acc loc with
      | some p => acc.insert name p
      | none   => acc
  ) known

-- Repeat until no new locations can be resolved
def resolve (rules : List Instruction)
    (fuel : Nat) (known : Known) : Known :=
  match fuel with
  | 0 => known
  | n + 1 =>
    let next := step rules known
    if next.size == known.size then
      known
    else
      resolve rules n next

abbrev Equation :=
  List (String × Rat) × (Rat × Rat)

def toEquation (rule : Instruction) : Equation :=
  match rule with
  | (name, .absolute (x, y)) =>
    ([(name, 1)], ((x : Rat), (y : Rat)))

  | (name, .relative (dx, dy) base) =>
    ([(name, 1), (base, -1)],
      ((dx : Rat), (dy : Rat)))

  | (name, .midpoint a b) =>
    ([(name, 2), (a, -1), (b, -1)],
      (0, 0))

abbrev Row := Array Rat
abbrev Matrix := Array Row

def variables (equations : List Equation) :
    Array String :=
  ((equations.flatMap fun e =>
    e.1.map Prod.fst).eraseDups).toArray

def makeMatrix (equations : List Equation)
    (names : Array String) : Matrix :=
  equations.toArray.map fun (terms, rhs) =>
    let coefficients := names.map fun name =>
      terms.foldl (fun acc (v, c) =>
        if v == name then acc + c else acc) 0

    (coefficients.push rhs.1).push rhs.2

def rref (matrix : Matrix) (n : Nat) : Matrix := Id.run do
  let mut m := matrix
  let mut pivotRow := 0

  for col in [:n] do
    if pivotRow ≥ m.size then
      break

    let mut candidate : Option Nat := none

    for i in [pivotRow:m.size] do
      if m[i]![col]! != 0 then
        candidate := some i
        break

    match candidate with
    | none => pure ()

    | some i =>
      -- Swap rows
      let temp := m[pivotRow]!
      m := m.set! pivotRow m[i]!
      m := m.set! i temp

      -- Normalize the pivot
      let pivot := m[pivotRow]![col]!
      let normalized := m[pivotRow]!.map (· / pivot)
      m := m.set! pivotRow normalized

      -- Eliminate the pivot from every other row
      for j in [:m.size] do
        if j != pivotRow then
          let row := m[j]!
          let factor := row[col]!

          if factor != 0 then
            let reduced := (List.range row.size).toArray.map
              fun k => row[k]! - factor * normalized[k]!

            m := m.set! j reduced

      pivotRow := pivotRow + 1

  return m

def extractPoint (matrix : Matrix)
    (names : Array String)
    (target : String) : Option (Rat × Rat) := Id.run do

  let n := names.size

  for col in [:n] do
    if names[col]! == target then
      for row in matrix do
        if row[col]! == 1 then
          let isolated := (List.range n).all fun j =>
            j == col || row[j]! == 0

          if isolated then
            return some (row[n]!, row[n + 1]!)

  return none

def solve (input : String) :
    Option (Rat × Rat) × Option (Rat × Rat) :=

  let rules :=
    (input.splitOn "\n").filterMap
      (fun line => parseLine line.trimAscii.toString)

  let equations := rules.map toEquation
  let names := variables equations
  let matrix := makeMatrix equations names
  let reduced := rref matrix names.size

  ⟨extractPoint reduced names "SHOVEL",
   extractPoint reduced names "X"⟩

def main : IO Unit := do
  let input ← IO.FS.readFile "./data/input.txt"

  let (part₁, part₂) := solve input

  match part₁ with
  | some (x, y) =>
    IO.println s!"Part 1: {x},{y}"
  | none =>
    IO.println "Part 1: No unique solution."

  match part₂ with
  | some (x, y) =>
    IO.println s!"Part 2: {x},{y}"
  | none =>
    IO.println "Part 2: No unique solution."

