/-
The four kinds of tokens a provider bills, and their arithmetic.
-/
namespace Tallystick

/-- What one reply cost, by the kind of token. -/
@[ext] structure Tokens where
  /-- Fresh input: read once, at full price. -/
  input : Nat := 0
  output : Nat := 0
  /-- Input served from the prompt cache. -/
  cacheRead : Nat := 0
  /-- Input written to the prompt cache. -/
  cacheWrite : Nat := 0
  deriving DecidableEq, Repr, Inhabited

namespace Tokens

def zero : Tokens := {}

def add (a b : Tokens) : Tokens where
  input := a.input + b.input
  output := a.output + b.output
  cacheRead := a.cacheRead + b.cacheRead
  cacheWrite := a.cacheWrite + b.cacheWrite

instance : Add Tokens := ⟨add⟩
instance : OfNat Tokens 0 := ⟨zero⟩

/-- All of them: the number a person means by "tokens used". -/
def total (t : Tokens) : Nat := t.input + t.output + t.cacheRead + t.cacheWrite

@[simp] theorem add_input (a b : Tokens) : (a + b).input = a.input + b.input := rfl
@[simp] theorem add_output (a b : Tokens) : (a + b).output = a.output + b.output := rfl
@[simp] theorem add_cacheRead (a b : Tokens) : (a + b).cacheRead = a.cacheRead + b.cacheRead := rfl
@[simp] theorem add_cacheWrite (a b : Tokens) : (a + b).cacheWrite = a.cacheWrite + b.cacheWrite := rfl
@[simp] theorem zero_input : (0 : Tokens).input = 0 := rfl
@[simp] theorem zero_output : (0 : Tokens).output = 0 := rfl
@[simp] theorem zero_cacheRead : (0 : Tokens).cacheRead = 0 := rfl
@[simp] theorem zero_cacheWrite : (0 : Tokens).cacheWrite = 0 := rfl

/-- Adding usage adds totals: nothing is lost or counted twice by summing. -/
@[simp] theorem total_add (a b : Tokens) : (a + b).total = a.total + b.total := by
  simp only [total, add_input, add_output, add_cacheRead, add_cacheWrite]; omega

@[simp] theorem total_zero : (0 : Tokens).total = 0 := rfl

theorem add_comm (a b : Tokens) : a + b = b + a := by
  ext <;> simp <;> omega

theorem add_assoc (a b c : Tokens) : a + b + c = a + (b + c) := by
  ext <;> simp <;> omega

@[simp] theorem add_zero (a : Tokens) : a + 0 = a := by ext <;> simp
@[simp] theorem zero_add (a : Tokens) : 0 + a = a := by ext <;> simp

/-- The larger of two counts, kind by kind. -/
def max (a b : Tokens) : Tokens where
  input := Nat.max a.input b.input
  output := Nat.max a.output b.output
  cacheRead := Nat.max a.cacheRead b.cacheRead
  cacheWrite := Nat.max a.cacheWrite b.cacheWrite

/-- What `a` holds beyond `b`, kind by kind, never below zero. -/
def excess (a b : Tokens) : Tokens where
  input := a.input - b.input
  output := a.output - b.output
  cacheRead := a.cacheRead - b.cacheRead
  cacheWrite := a.cacheWrite - b.cacheWrite

/-- A provider that reports input *including* what the cache served (Codex does) is split into
fresh and cached input. A cached count above the input it is part of is cut down to it. -/
def ofInclusive (input cached output : Nat) (cacheWrite : Nat := 0) : Tokens where
  input := input - min cached input - min cacheWrite (input - min cached input)
  output := output
  cacheRead := min cached input
  cacheWrite := min cacheWrite (input - min cached input)

/-- Splitting an inclusive input count never changes how much input there was. -/
theorem ofInclusive_input (input cached output cacheWrite : Nat) :
    let t := ofInclusive input cached output cacheWrite
    t.input + t.cacheRead + t.cacheWrite = input := by
  simp only [ofInclusive]; omega

theorem ofInclusive_total (input cached output cacheWrite : Nat) :
    (ofInclusive input cached output cacheWrite).total = input + output := by
  simp only [ofInclusive, total]; omega

end Tokens

end Tallystick
