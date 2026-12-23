/-
A record as text: for a terminal, and for the one line a status bar has room for.
-/
import Tallystick.Core.Record

namespace Tallystick.Text

/-- A meter `width` cells wide. -/
def bar (f : Fraction) (width : Nat := 24) : String :=
  let filled := (f.bp * width + 5000) / 10000
  "".pushn '━' filled ++ "".pushn '─' (width - filled)

/-- A meter for a count against the largest of its kind. -/
def barOf (n largest : Nat) (width : Nat := 24) : String :=
  bar (Fraction.clamp (if largest == 0 then 0 else (n * 10000 / largest : Nat))) width

def padRight (s : String) (n : Nat) : String := s ++ "".pushn ' ' (n - s.length)
def padLeft (s : String) (n : Nat) : String := "".pushn ' ' (n - s.length) ++ s

/-- A model's name as a person says it: `claude-opus-5-5` is `Opus 5.5`,
`claude-haiku-4-5-20251001` is `Haiku 4.5`, `gpt-5.2-codex` stays as it is. -/
def modelName (id : String) : String :=
  match id.splitOn "-" with
  | "claude" :: family :: rest =>
    -- Version numbers, up to a date stamp or a word.
    let nums := rest.takeWhile fun p => p.length ≤ 2 && p.all Char.isDigit
    family.capitalize ++ (if nums.isEmpty then "" else " " ++ ".".intercalate nums)
  | _ => id

/-- When a limit starts over, as seen at `now`. -/
def resetText (l : Limit) (now : Moment) : String :=
  match l.resetsAt with
  | some t => s!"resets in {spanText (t - now)}"
  | none => "not in use"

/-- How old the limits are, when that is worth saying. -/
def ageText (r : Record) (now : Moment) : String :=
  if r.limitsFetchedAt == 0 then ""
  else spanText (now - (r.limitsFetchedAt / 1000 : Nat)) ++ " ago"

/-- The record on a terminal. -/
def render (r : Record) (now : Moment) : String := Id.run do
  let s := r.summary
  let mut out := s!"{r.name}" ++ (if r.tier == "" then "" else s!"  ·  {r.tier}") ++ "\n"
  if r.status != "" then out := out ++ s!"  {r.status}. {r.help}\n"
  if !r.limits.isEmpty then
    out := out ++ "\nLIMITS" ++ (if r.limitsStale then s!"  (as of {ageText r now})" else "") ++ "\n"
    for l in r.limits do
      out := out ++ s!"  {padRight l.name 16} {bar l.used}  {padLeft (toString l.used.percent) 3}%  {resetText l now}\n"
  let largest := s.recent.foldl (fun m (_, n) => max m n) 0
  out := out ++ "\nTOKENS BY DAY\n"
  for (d, n) in s.recent do
    let name := if d == s.today then "Today" else d.weekdayName
    out := out ++ s!"  {padRight name 16} {barOf n largest}  {padLeft (compact n) 7}\n"
  if !s.models.isEmpty then
    let top := s.models.foldl (fun m (_, t) => max m t.total) 0
    out := out ++ "\nTOKENS BY MODEL\n"
    for (m, t) in s.models do
      out := out ++ s!"  {padRight (modelName m) 16} {barOf t.total top}  {padLeft (compact t.total) 7}\n"
  out := out ++ s!"\n  {compact s.totalTokens} tokens · {s.totalPrompts} prompts · {s.totalSessions} sessions · {s.activeDates.length} days\n"
  return out

end Tallystick.Text
