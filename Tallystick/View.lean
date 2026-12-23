/-
What a panel says about a record, in words and proportions. No widgets: the same view is drawn
by GTK, and can be checked without a screen.
-/
import Tallystick.Core.Pace
import Tallystick.Text

namespace Tallystick

/-- A number with its thousands apart: `1,636,204,118`. -/
def grouped (n : Nat) : String :=
  let digits := (toString n).toList.reverse
  let rec go : List Char → Nat → List Char
    | [], _ => []
    | c :: rest, i => (if i > 0 && i % 3 == 0 then [c, ','] else [c]) |> fun cs => cs.reverse ++ go rest (i + 1)
  String.ofList (go digits 0).reverse

/-- `1 prompt`, `2 prompts`. -/
def counted (n : Nat) (thing : String) : String :=
  s!"{grouped n} {thing}" ++ (if n == 1 then "" else "s")

/-- A moment on the local clock: `Sat 26 Dec, 01:00`. -/
def clock (m : Moment) (zone : Zone) : String :=
  let t := m + zone m
  let day := Day.ofEpoch t
  let (_, month, dom) := day.civil
  let secs := (t % 86400).toNat
  s!"{day.weekdayName} {dom} {Day.monthNames[month - 1]!}, {Day.pad2 (secs / 3600)}:{Day.pad2 (secs % 3600 / 60)}"

namespace View

structure LimitRow where
  name : String
  percent : String
  used : Fraction
  severity : Severity
  /-- When it starts over, and where it is heading. -/
  detail : String
  tooltip : String
  deriving Repr

/-- A count drawn against the largest of its kind. -/
structure Bar where
  name : String
  amount : String
  share : Fraction
  tooltip : String
  /-- Today, among the days. -/
  marked : Bool := false
  deriving Repr

def paceText (p : Pace) : String :=
  match p.runsOutIn with
  | some s => s!"runs out in {spanText s}"
  | none => s!"on pace for {(p.projected + 50) / 100}%"

def limitRow (l : Limit) (now : Moment) (zone : Zone) : LimitRow :=
  let pace := l.pace? now
  let detail := Text.resetText l now ++ (match pace with | some p => " · " ++ paceText p | none => "")
  let lines :=
    [s!"{l.name}: {l.used.percent}% used, {l.used.remaining.percent}% left"]
    ++ (match l.resetsAt with | some t => [s!"Starts over {clock t zone}"] | none => [])
    ++ (match pace with
        | some p => [s!"At this pace the window ends at {(p.projected + 50) / 100}%"]
        | none => [])
  { name := l.name, percent := s!"{l.used.percent}%", used := l.used, severity := l.severity
    detail, tooltip := "\n".intercalate lines }

def share (n largest : Nat) : Fraction :=
  Fraction.clamp (if largest == 0 then 0 else (n * 10000 / largest : Nat))

def dayBar (today : Day) (largest : Nat) (entry : Day × Nat) : Bar :=
  let (d, n) := entry
  let (_, month, dom) := d.civil
  { name := d.weekdayName, amount := if n == 0 then "" else compact n, share := share n largest
    tooltip := s!"{d.weekdayName} {dom} {Day.monthNames[month - 1]!}: {counted n "token"}"
    marked := d == today }

def modelBar (largest : Nat) (entry : String × Tokens) : Bar :=
  let (m, t) := entry
  { name := Text.modelName m, amount := compact t.total, share := share t.total largest
    tooltip := "\n".intercalate
      [s!"{m}: {counted t.total "token"}", s!"Input {grouped t.input}", s!"Output {grouped t.output}",
       s!"Cache read {grouped t.cacheRead}", s!"Cache write {grouped t.cacheWrite}"] }

/-- How many models get a row of their own; the rest share one. -/
def modelRows : Nat := 5

def modelBars (models : List (String × Tokens)) : List Bar :=
  let largest := models.foldl (fun m (_, t) => max m t.total) 0
  let rest := models.drop modelRows
  let others : List Bar :=
    if rest.isEmpty then []
    else
      let sum := (Stats.grand rest).total
      [{ name := s!"{rest.length} more", amount := compact sum, share := share sum largest
         tooltip := "\n".intercalate (rest.map fun (m, t) => s!"{Text.modelName m}: {compact t.total}") }]
  (models.take modelRows).map (modelBar largest) ++ others

end View

/-- Everything the panel says about one agent. -/
structure View where
  id : String
  name : String
  tier : String
  /-- What stands in the way of the limits, and what to do about it. -/
  notice : Option (String × String) := none
  /-- How old the limits are, when they were kept past a failed check. -/
  limitsNote : String := ""
  limits : List View.LimitRow := []
  today : String := ""
  days : List View.Bar := []
  models : List View.Bar := []
  totals : String := ""
  updated : String := ""
  severity : Severity := .ok
  deriving Repr

namespace View

def of (r : Record) (now : Moment) (zone : Zone) : View :=
  let s := r.summary
  let largest := s.recent.foldl (fun m (_, n) => max m n) 0
  { id := r.id, name := r.name, tier := r.tier
    notice := if r.status == "" then none else some (r.status, r.help)
    limitsNote := if r.limitsStale then s!"as of {Text.ageText r now}" else ""
    limits := r.limits.map (limitRow · now zone)
    today := " · ".intercalate
      ([s!"{compact s.todayTokens} tokens"]
       ++ (if r.hasPromptStats then [counted s.todayPrompts "prompt"] else [])
       ++ [counted s.todaySessions "session"])
    days := s.recent.map (dayBar s.today largest)
    models := modelBars s.models
    totals := " · ".intercalate
      ([s!"{compact s.totalTokens} tokens"]
       ++ (if r.hasPromptStats then [counted s.totalPrompts "prompt"] else [])
       ++ [counted s.totalSessions "session", counted s.activeDates.length "day"])
    updated := if now - r.updatedAt < 60 then "updated just now" else s!"updated {spanText (now - r.updatedAt)} ago"
    severity := r.severity }

end View

end Tallystick
