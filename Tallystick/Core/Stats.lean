/-
From rows of usage to what a panel shows, with the guarantees stated as theorems:
breaking usage down by model neither loses nor invents a token, and the week has seven days.
-/
import Std.Data.HashSet
import Tallystick.Core.Tokens
import Tallystick.Core.Time

namespace Tallystick

/-- One fact about usage: tokens a model was sent or wrote, a prompt a person typed, or simply
that a session was in use on a day. A row without a day counts toward lifetime totals only;
one without a session toward no session. -/
structure Row where
  day : Option Day := none
  session : Option String := none
  model : String
  tokens : Tokens := 0
  prompts : Nat := 0
  deriving Repr, Inhabited

namespace Stats

/-- Adds `t` to the bucket of `key`, making the bucket if there is none. -/
def bump (buckets : List (String × Tokens)) (key : String) (t : Tokens) : List (String × Tokens) :=
  match buckets with
  | [] => [(key, t)]
  | (k, v) :: rest => if k = key then (k, v + t) :: rest else (k, v) :: bump rest key t

/-- Usage by model, in the order the models were first seen. -/
def byModel (rows : List Row) : List (String × Tokens) :=
  rows.foldl (fun buckets r => bump buckets r.model r.tokens) []

/-- Everything in a set of buckets. -/
def grand (buckets : List (String × Tokens)) : Tokens :=
  buckets.foldr (fun b acc => b.2 + acc) 0

/-- Everything in a list of rows. -/
def rowsTotal (rows : List Row) : Tokens :=
  rows.foldr (fun r acc => r.tokens + acc) 0

theorem grand_bump (buckets : List (String × Tokens)) (key : String) (t : Tokens) :
    grand (bump buckets key t) = grand buckets + t := by
  induction buckets with
  | nil => simp [bump, grand]
  | cons b rest ih =>
    obtain ⟨k, v⟩ := b
    unfold bump
    split
    · simp only [grand, List.foldr_cons]
      ext <;> simp <;> omega
    · have step : grand ((k, v) :: bump rest key t) = v + grand (bump rest key t) := rfl
      have here : grand ((k, v) :: rest) = v + grand rest := rfl
      rw [step, ih, here, Tokens.add_assoc]

theorem grand_foldl (rows : List Row) (buckets : List (String × Tokens)) :
    grand (rows.foldl (fun buckets r => bump buckets r.model r.tokens) buckets)
      = grand buckets + rowsTotal rows := by
  induction rows generalizing buckets with
  | nil => simp [rowsTotal]
  | cons r rest ih =>
    have here : rowsTotal (r :: rest) = r.tokens + rowsTotal rest := rfl
    rw [List.foldl_cons, ih, grand_bump, here, Tokens.add_assoc]

/-- **Conservation.** The buckets of the model breakdown add up to exactly what the rows
hold, kind of token by kind of token. No reply is dropped and none is counted twice. -/
theorem byModel_conserves (rows : List Row) : grand (byModel rows) = rowsTotal rows := by
  have h := grand_foldl rows []
  have e : grand [] = 0 := rfl
  rw [e, Tokens.zero_add] at h
  exact h

/-- The same, for the one number a person reads. -/
theorem byModel_total (rows : List Row) : (grand (byModel rows)).total = (rowsTotal rows).total := by
  rw [byModel_conserves]

/-- Tokens of the rows dated `day`. -/
def dayTotal (rows : List Row) (day : Day) : Nat :=
  rows.foldr (fun r acc => if r.day = some day then r.tokens.total + acc else acc) 0

/-- Tokens on each of `days`. -/
def perDay (rows : List Row) (days : List Day) : List (Day × Nat) :=
  days.map fun d => (d, dayTotal rows d)

/-- **The week has seven days**, whatever the rows are: an empty history draws seven empty
bars, not none. -/
theorem perDay_week_length (rows : List Row) (today : Day) :
    (perDay rows today.week).length = 7 := by
  simp [perDay]

/-- The days of the week chart are the week, in order, today last. -/
theorem perDay_week_days (rows : List Row) (today : Day) :
    (perDay rows today.week).map (·.1) = today.week := by
  simp [perDay, Function.comp_def]

/-- A day's bar never shows more than was used in total. -/
theorem dayTotal_le (rows : List Row) (day : Day) : dayTotal rows day ≤ (rowsTotal rows).total := by
  induction rows with
  | nil => simp [dayTotal, rowsTotal]
  | cons r rest ih =>
    have here : rowsTotal (r :: rest) = r.tokens + rowsTotal rest := rfl
    have step : dayTotal (r :: rest) day
        = if r.day = some day then r.tokens.total + dayTotal rest day else dayTotal rest day := rfl
    rw [here, step, Tokens.total_add]
    split <;> omega

end Stats

/-- What a panel shows of one agent's local usage. -/
structure Summary where
  today : Day
  /-- Lifetime usage by model, the most used first. Models that used nothing are left out. -/
  models : List (String × Tokens) := []
  /-- Seven days, oldest first, today last. -/
  recent : List (Day × Nat) := []
  todayByModel : List (String × Nat) := []
  todayTokens : Nat := 0
  todayPrompts : Nat := 0
  todaySessions : Nat := 0
  totalPrompts : Nat := 0
  totalSessions : Nat := 0
  /-- Every day with usage, oldest first. -/
  activeDates : List Day := []
  deriving Repr, Inhabited

namespace Summary

def distinct (xs : List String) : Nat :=
  (xs.foldl (fun (s : Std.HashSet String) x => s.insert x) {}).size

def sortDesc {α : Type} (xs : List (String × α)) (weight : α → Nat) : List (String × α) :=
  (xs.toArray.qsort fun a b => weight a.2 > weight b.2 || (weight a.2 == weight b.2 && a.1 < b.1)).toList

/-- The summary of `rows` as seen on `today`. -/
def ofRows (rows : List Row) (today : Day) : Summary :=
  let todays := rows.filter (·.day == some today)
  let days := (rows.filterMap (·.day)).foldl (fun (s : Std.HashSet Day) d => s.insert d) {}
  { today
    models := sortDesc ((Stats.byModel rows).filter (·.2.total > 0)) Tokens.total
    recent := Stats.perDay rows today.week
    todayByModel :=
      sortDesc (((Stats.byModel todays).filter (·.2.total > 0)).map fun (m, t) => (m, t.total)) id
    todayTokens := (Stats.rowsTotal todays).total
    todayPrompts := todays.foldl (· + ·.prompts) 0
    todaySessions := distinct (todays.filterMap (·.session))
    totalPrompts := rows.foldl (· + ·.prompts) 0
    totalSessions := distinct (rows.filterMap (·.session))
    activeDates := (days.toArray.qsort (· < ·)).toList }

/-- Tokens over the whole history. -/
def totalTokens (s : Summary) : Nat := (Stats.grand s.models).total

/-- Tokens over the seven days shown. -/
def weekTokens (s : Summary) : Nat := s.recent.foldl (· + ·.2) 0

end Summary

end Tallystick
