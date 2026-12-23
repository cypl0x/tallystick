/-
How pressing a limit is, and where it is heading.
-/
import Tallystick.Core.Record

namespace Tallystick

/-- How pressing a limit is. -/
inductive Severity where
  | ok | warning | critical
  deriving DecidableEq, Repr, Inhabited

namespace Severity

def rank : Severity → Nat
  | ok => 0 | warning => 1 | critical => 2

/-- The name a style sheet knows it by. -/
def name : Severity → String
  | ok => "ok" | warning => "warning" | critical => "critical"

def max (a b : Severity) : Severity := if a.rank ≥ b.rank then a else b

end Severity

/-- From three quarters used a limit is worth a look, from nine tenths it is nearly gone. -/
def Fraction.severity (f : Fraction) : Severity :=
  if f.bp ≥ 9000 then .critical else if f.bp ≥ 7500 then .warning else .ok

/-- Using more never makes a limit look less pressing. -/
theorem Fraction.severity_mono (a b : Fraction) (h : a.bp ≤ b.bp) :
    a.severity.rank ≤ b.severity.rank := by
  unfold Fraction.severity
  split <;> split <;> (try split) <;> (try split) <;> simp [Severity.rank] <;> omega

theorem Fraction.severity_ok (f : Fraction) (h : f.bp < 7500) : f.severity = .ok := by
  unfold Fraction.severity
  split
  · omega
  · split
    · omega
    · rfl

/-- Where a limit is heading if it goes on being used as it was since its window began. -/
structure Pace where
  /-- The use the window ends with, in basis points. Above 10000: it does not last. -/
  projected : Nat
  /-- The seconds until it is used up, when that comes before it starts over. -/
  runsOutIn : Option Nat := none
  deriving Repr, DecidableEq

/-- The pace of a window `length` seconds long, `used` so far, with `remaining` seconds to go.
Nothing in its first twentieth, when any use at all projects to a wild number. -/
def pace (used : Fraction) (length : Nat) (remaining : Int) : Option Pace :=
  if remaining ≤ 0 || remaining ≥ length then none
  else
    let elapsed := length - remaining.toNat
    if elapsed * 20 < length || used.bp == 0 then none
    else
      let projected := used.bp * length / elapsed
      some
        { projected
          runsOutIn := if projected > 10000 then some (elapsed * (10000 - used.bp) / used.bp) else none }

/-- A projection is never below what is used already. -/
theorem pace_ge_used (used : Fraction) (length : Nat) (remaining : Int) (p : Pace)
    (h : pace used length remaining = some p) : used.bp ≤ p.projected := by
  unfold pace at h
  split at h
  · contradiction
  · rename_i hr
    simp only [Bool.or_eq_true, decide_eq_true_eq, not_or, Int.not_le, Int.not_le] at hr
    simp only [] at h
    split at h
    · contradiction
    · rename_i he
      simp only [Bool.or_eq_true, decide_eq_true_eq, beq_iff_eq, not_or, Nat.not_lt] at he
      injection h with h
      subst h
      have hpos : 0 < length - remaining.toNat := by omega
      show used.bp ≤ used.bp * length / (length - remaining.toNat)
      rw [Nat.le_div_iff_mul_le hpos]
      exact Nat.mul_le_mul_left _ (Nat.sub_le _ _)

namespace Limit

/-- The length of the window in seconds, where its kind tells. -/
def length? (l : Limit) : Option Nat :=
  match l.window with
  | "Session" => some (5 * 3600)
  | "Weekly" => some (7 * 86400)
  | _ => none

def severity (l : Limit) : Severity := l.used.severity

def pace? (l : Limit) (now : Moment) : Option Pace := do
  pace l.used (← l.length?) ((← l.resetsAt) - now)

end Limit

namespace Record

/-- The limits that are the agent's own, not one model's share of them. -/
def mainLimits (r : Record) : List Limit :=
  match r.limits.filter (·.title.isNone) with
  | [] => r.limits
  | main => main

/-- The most pressing any of the limits is. -/
def severity (r : Record) : Severity :=
  r.limits.foldl (fun s l => s.max l.severity) .ok

/-- The most used any of the limits is. -/
def peak (r : Record) : Fraction :=
  r.limits.foldl (fun f l => if l.used.bp > f.bp then l.used else f) Fraction.none

end Record

end Tallystick
