/-
Days and moments, without a time library: a day is a number, a moment is seconds since 1970.

The conversions between a day number and a calendar date are the ones Howard Hinnant published
("chrono-Compatible Low-Level Date Algorithms"); the tests run them over three centuries.
-/
namespace Tallystick

/-- A calendar day: days since 1970-01-01. Which zone's days is up to whoever made it. -/
structure Day where
  ord : Int
  deriving DecidableEq, Repr, Inhabited, Hashable, Ord

instance : LT Day := ⟨fun a b => a.ord < b.ord⟩
instance : LE Day := ⟨fun a b => a.ord ≤ b.ord⟩
instance (a b : Day) : Decidable (a < b) := inferInstanceAs (Decidable (a.ord < b.ord))
instance (a b : Day) : Decidable (a ≤ b) := inferInstanceAs (Decidable (a.ord ≤ b.ord))

namespace Day

/-- The day number of a calendar date. -/
def ofCivil (year : Int) (month day : Nat) : Day :=
  let y := if month ≤ 2 then year - 1 else year
  let era := y / 400
  let yoe := y - era * 400
  let mp : Int := if month > 2 then month - 3 else month + 9
  let doy := (153 * mp + 2) / 5 + day - 1
  let doe := yoe * 365 + yoe / 4 - yoe / 100 + doy
  ⟨era * 146097 + doe - 719468⟩

/-- Year, month and day of the month. -/
def civil (d : Day) : Int × Nat × Nat :=
  let z := d.ord + 719468
  let era := z / 146097
  let doe := z - era * 146097
  let yoe := (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
  let doy := doe - (365 * yoe + yoe / 4 - yoe / 100)
  let mp := (5 * doy + 2) / 153
  let day := doy - (153 * mp + 2) / 5 + 1
  let month := if mp < 10 then mp + 3 else mp - 9
  let year := yoe + era * 400 + (if month ≤ 2 then 1 else 0)
  (year, month.toNat, day.toNat)

/-- 0 is Monday, 6 is Sunday. 1970-01-01 was a Thursday. -/
def weekday (d : Day) : Nat := ((d.ord + 3) % 7).toNat

theorem weekday_lt (d : Day) : d.weekday < 7 := by
  unfold weekday; omega

def weekdayNames : Array String := #["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"]
def monthNames : Array String :=
  #["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]

def weekdayName (d : Day) : String := weekdayNames[d.weekday]!

def pad2 (n : Nat) : String := if n < 10 then s!"0{n}" else toString n

/-- `2026-12-23`. -/
def iso (d : Day) : String :=
  let (y, m, dd) := d.civil
  s!"{y}-{pad2 m}-{pad2 dd}"

instance : ToString Day := ⟨iso⟩

def addDays (d : Day) (n : Int) : Day := ⟨d.ord + n⟩

/-- The `n` days ending with `d`, oldest first. -/
def lastDays (d : Day) (n : Nat) : List Day :=
  (List.range n).map fun i => ⟨d.ord - (n - 1 - i : Nat)⟩

@[simp] theorem lastDays_length (d : Day) (n : Nat) : (d.lastDays n).length = n := by
  simp [lastDays]

/-- The week a panel shows: seven days, today last. -/
def week (today : Day) : List Day := today.lastDays 7

/-- A week has seven days. -/
@[simp] theorem week_length (today : Day) : today.week.length = 7 := by simp [week]

/-- The week ends today and begins six days before, with every day in between, in order. -/
theorem week_eq (today : Day) :
    today.week = [⟨today.ord - 6⟩, ⟨today.ord - 5⟩, ⟨today.ord - 4⟩, ⟨today.ord - 3⟩,
      ⟨today.ord - 2⟩, ⟨today.ord - 1⟩, today] := by
  simp [week, lastDays, List.range, List.range.loop]

/-- The day a moment falls on, where clocks are `offset` seconds ahead of UTC. -/
def ofEpoch (seconds : Int) (offset : Int := 0) : Day := ⟨(seconds + offset) / 86400⟩

/-- `2026-12-23`, read back. -/
def ofIso? (s : String) : Option Day :=
  match s.splitOn "-" with
  | [y, m, d] => do
    let y ← y.toNat?
    let m ← m.toNat?
    let d ← d.toNat?
    if 1 ≤ m && m ≤ 12 && 1 ≤ d && d ≤ 31 then some (ofCivil y m d) else none
  | _ => none

end Day

/-- A moment: seconds since 1970-01-01T00:00:00Z. -/
abbrev Moment := Int

namespace Moment

/-- A decimal number in `b[i:j]`, when every byte there is a digit. -/
def digits? (b : ByteArray) (i j : Nat) : Option Nat := Id.run do
  if i ≥ j || j > b.size then return none
  let mut n := 0
  for k in [i:j] do
    let c := b[k]!
    if c < 48 || c > 57 then return none
    n := n * 10 + (c.toNat - 48)
  return some n

/-- A moment written as ISO 8601: `2026-12-23T17:30:00Z`, with or without a fraction of a
second, with `Z` or an offset like `+01:00`. The fraction is dropped. -/
def ofIso? (s : String) : Option Moment := do
  let b := s.toUTF8
  if b.size < 20 then none
  let y ← digits? b 0 4
  let mo ← digits? b 5 7
  let d ← digits? b 8 10
  let h ← digits? b 11 13
  let mi ← digits? b 14 16
  let sec ← digits? b 17 19
  if b[4]! != 45 || b[7]! != 45 || (b[10]! != 84 && b[10]! != 32) || b[13]! != 58 || b[16]! != 58 then none
  if mo < 1 || mo > 12 || d < 1 || d > 31 || h > 23 || mi > 59 || sec > 60 then none
  -- Past the fraction, if there is one.
  let mut i := 19
  if b[i]! == 46 then
    i := i + 1
    while i < b.size && 48 ≤ b[i]! && b[i]! ≤ 57 do i := i + 1
  let offset : Int ←
    if i ≥ b.size then some 0  -- no zone: taken as UTC
    else if b[i]! == 90 && i + 1 == b.size then some 0
    else if (b[i]! == 43 || b[i]! == 45) && i + 6 == b.size && b[i + 3]! == 58 then do
      let oh ← digits? b (i + 1) (i + 3)
      let om ← digits? b (i + 4) (i + 6)
      let o : Int := oh * 3600 + om * 60
      some (if b[i]! == 45 then -o else o)
    else none
  let day := Day.ofCivil y mo d
  some (day.ord * 86400 + h * 3600 + mi * 60 + sec - offset)

/-- `2026-12-23T17:30:00+00:00`, the form the records carry. -/
def iso (m : Moment) : String :=
  let day : Day := ⟨m / 86400⟩
  let s := (m % 86400).toNat
  s!"{day.iso}T{Day.pad2 (s / 3600)}:{Day.pad2 (s % 3600 / 60)}:{Day.pad2 (s % 60)}+00:00"

end Moment

/-- How far local clocks are ahead of UTC at a moment, in seconds. -/
abbrev Zone := Moment → Int

/-- The length of a span as a person says it: `18m`, `3h 05m`, `3d 16h`. -/
def spanText (seconds : Int) : String :=
  if seconds ≤ 0 then "now"
  else
    let s := seconds.toNat
    let d := s / 86400
    let h := s % 86400 / 3600
    let m := s % 3600 / 60
    if d > 0 then s!"{d}d {h}h"
    else if h > 0 then s!"{h}h {Day.pad2 m}m"
    else if m > 0 then s!"{m}m"
    else "<1m"

/-- A count as a person reads it: `467.4K`, `29.8M`, `1.6B`. One decimal, rounded down, so a
number never claims more than was used. -/
def compact (n : Nat) : String :=
  let unit (scale : Nat) (suffix : String) : String :=
    let tenths := n * 10 / scale
    s!"{tenths / 10}.{tenths % 10}{suffix}"
  if n < 1000 then toString n
  else if n < 1000000 then unit 1000 "K"
  else if n < 1000000000 then unit 1000000 "M"
  else unit 1000000000 "B"

end Tallystick
