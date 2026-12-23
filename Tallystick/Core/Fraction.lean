/-
A share of a limit: somewhere between nothing and all of it, and provably nowhere else.
-/
namespace Tallystick

/-- A part of a whole in basis points: 10000 is all of it. The bound travels with the value,
so a meter can never be asked to draw 140%. -/
structure Fraction where
  bp : Nat
  le : bp ≤ 10000

namespace Fraction

instance : Inhabited Fraction := ⟨⟨0, by omega⟩⟩
instance : BEq Fraction := ⟨fun a b => a.bp == b.bp⟩
instance : Repr Fraction := ⟨fun f _ => repr f.bp ++ "bp"⟩

def none : Fraction := ⟨0, by omega⟩
def full : Fraction := ⟨10000, by omega⟩

/-- Whatever was reported, cut to the range a share can have. -/
def clamp (bp : Int) : Fraction :=
  if h : bp ≤ 0 then none
  else if h' : bp ≥ 10000 then full
  else ⟨bp.toNat, by omega⟩

theorem clamp_le (bp : Int) : (clamp bp).bp ≤ 10000 := (clamp bp).le

/-- Clamping keeps what was already a share. -/
theorem clamp_of_le (n : Nat) (h : n ≤ 10000) : (clamp n).bp = n := by
  unfold clamp
  split
  · simp only [none]; omega
  · split
    · simp only [full]; omega
    · simp

/-- Whole percent, rounded to the nearest. -/
def percent (f : Fraction) : Nat := (f.bp + 50) / 100

theorem percent_le (f : Fraction) : f.percent ≤ 100 := by
  have := f.le
  unfold percent
  omega

/-- The share as a number between 0 and 1. -/
def toFloat (f : Fraction) : Float := f.bp.toFloat / 10000.0

/-- What is left. -/
def remaining (f : Fraction) : Fraction := ⟨10000 - f.bp, by omega⟩

theorem remaining_add (f : Fraction) : f.bp + f.remaining.bp = 10000 := by
  have := f.le
  simp only [remaining]; omega

end Fraction

end Tallystick
