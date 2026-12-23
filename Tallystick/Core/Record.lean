/-
The record: everything a panel shows for one agent, as one JSON document.

The format is the one Omarchy's agents panel reads (its `docs/agent-usage-collectors.md`,
schema version 1), so the two are interchangeable: Omarchy's panel can show a record written
here, and this panel one written by an Omarchy collector.
-/
import Tallystick.Json
import Tallystick.Core.Fraction
import Tallystick.Core.Stats

namespace Tallystick

/-- One rate-limit window: how much of it is used, and when it starts over. -/
structure Limit where
  label : String
  /-- What kind of window the label does not say: `Session`, `Weekly`, `Monthly`. -/
  title : Option String := none
  used : Fraction
  resetsAt : Option Moment := none
  deriving Repr, Inhabited

namespace Limit

/-- Which window this is, from the title or the label. -/
def window (l : Limit) : String :=
  let text := ((l.title.getD "") ++ " " ++ l.label).toLower
  let has (w : String) : Bool := (text.splitOn w).length > 1
  if has "session" || has "5-hour" || has "5h" then "Session"
  else if has "week" || has "7-day" then "Weekly"
  else if has "month" then "Monthly"
  else l.label

/-- The name a row carries: `Session`, `Weekly`, or the scoped title (`Fable Weekly`). -/
def name (l : Limit) : String :=
  match l.title with
  | some t => t
  | none => l.window

instance : ToJson Limit where
  toJson l := .obj <|
    #[("label", .str l.label), ("percent", .num l.used.bp (-4)),
      ("resetsAt", .str ((l.resetsAt.map Moment.iso).getD ""))]
    ++ (match l.title with | some t => #[("title", .str t)] | none => #[])

def ofJson? (j : Json) : Option Limit := do
  let label ← j.strAt? ["label"]
  let bp ← (← j.get? "percent").scaled? 4
  let resets := (j.strAt? ["resetsAt"]).bind Moment.ofIso?
  some { label, title := j.strAt? ["title"], used := Fraction.clamp bp, resetsAt := resets }

end Limit

/-! The states a collector reports, each read the same way for every agent. -/
namespace Status
def healthy := ""
def waitingForAuth := "Waiting for auth"
def signInExpired := "Sign-in expired"
def limitsPaused := "Limits paused"
end Status

structure Record where
  id : String
  name : String
  updatedAt : Moment
  /-- Whether the agent is in use on this machine at all. -/
  ready : Bool := false
  /-- The plan as the service names it, or nothing. Never a guess. -/
  tier : String := ""
  status : String := Status.healthy
  help : String := ""
  limits : List Limit := []
  /-- The limits were kept past a failed check. -/
  limitsStale : Bool := false
  /-- When the limits were measured, in milliseconds since 1970; 0 when never. -/
  limitsFetchedAt : Nat := 0
  retryAdvised : Bool := false
  hasLocalStats : Bool := true
  hasPromptStats : Bool := true
  summary : Summary
  deriving Repr, Inhabited

namespace Record

def tokensJson (t : Tokens) : Json := Json.mkObj
  [("inputTokens", toJson t.input), ("outputTokens", toJson t.output),
   ("cacheReadInputTokens", toJson t.cacheRead), ("cacheCreationInputTokens", toJson t.cacheWrite)]

def tokensOfJson (j : Json) : Tokens where
  input := (j.natAt? ["inputTokens"]).getD 0
  output := (j.natAt? ["outputTokens"]).getD 0
  cacheRead := (j.natAt? ["cacheReadInputTokens"]).getD 0
  cacheWrite := (j.natAt? ["cacheCreationInputTokens"]).getD 0

instance : ToJson Record where
  toJson r :=
    let s := r.summary
    Json.mkObj
      [("schemaVersion", toJson 1), ("id", toJson r.id), ("name", toJson r.name),
       ("updatedAt", toJson (Moment.iso r.updatedAt)), ("ready", toJson r.ready),
       ("tierLabel", toJson r.tier), ("usageStatusText", toJson r.status),
       ("authHelpText", toJson r.help), ("limits", toJson r.limits),
       ("limitsStale", toJson r.limitsStale), ("limitsFetchedAt", toJson r.limitsFetchedAt),
       ("retryAdvised", toJson r.retryAdvised), ("hasLocalStats", toJson r.hasLocalStats),
       ("hasPromptStats", toJson r.hasPromptStats),
       ("todayPrompts", toJson s.todayPrompts), ("todaySessions", toJson s.todaySessions),
       ("todayTotalTokens", toJson s.todayTokens),
       ("todayTokensByModel", .obj (s.todayByModel.toArray.map fun (m, n) => (m, toJson n))),
       -- The field is named for messages and holds tokens: that is the format.
       ("recentDays", .arr (s.recent.toArray.map fun (d, n) =>
          Json.mkObj [("date", toJson d.iso), ("messageCount", toJson n)])),
       ("totalPrompts", toJson s.totalPrompts), ("totalSessions", toJson s.totalSessions),
       ("activeDays", toJson s.activeDates.length),
       ("activeDates", toJson (s.activeDates.map Day.iso)),
       ("modelUsage", .obj (s.models.toArray.map fun (m, t) => (m, tokensJson t))),
       ("generator", toJson "tallystick")]

/-- A record read back. Fields a writer left out read as empty, so a record from another
collector, or an older one, still shows what it has. -/
def ofJson? (j : Json) : Option Record := do
  let id ← j.strAt? ["id"]
  let today := ((j.strAt? ["updatedAt"]).bind Moment.ofIso?).getD 0
  let fields (key : String) : Array (String × Json) :=
    match j.get? key with
    | some (.obj fs) => fs
    | _ => #[]
  let items (key : String) : Array Json := ((j.get? key).bind Json.arr?).getD #[]
  let nat (key : String) : Nat := (j.natAt? [key]).getD 0
  let flag (key : String) (default : Bool) : Bool := ((j.get? key).bind Json.bool?).getD default
  let recent := (items "recentDays").toList.filterMap fun d => do
    let day ← (d.strAt? ["date"]).bind Day.ofIso?
    some (day, (d.natAt? ["messageCount"]).getD 0)
  let summary : Summary :=
    { today := (recent.getLast?.map (·.1)).getD (Day.ofEpoch today)
      models := (fields "modelUsage").toList.map fun (m, t) => (m, tokensOfJson t)
      recent
      todayByModel := (fields "todayTokensByModel").toList.map fun (m, n) => (m, n.nat?.getD 0)
      todayTokens := nat "todayTotalTokens"
      todayPrompts := nat "todayPrompts"
      todaySessions := nat "todaySessions"
      totalPrompts := nat "totalPrompts"
      totalSessions := nat "totalSessions"
      activeDates := (items "activeDates").toList.filterMap fun d => d.str?.bind Day.ofIso? }
  some
    { id, name := (j.strAt? ["name"]).getD id, updatedAt := today
      ready := flag "ready" false, tier := (j.strAt? ["tierLabel"]).getD ""
      status := (j.strAt? ["usageStatusText"]).getD "", help := (j.strAt? ["authHelpText"]).getD ""
      limits := (items "limits").toList.filterMap Limit.ofJson?
      limitsStale := flag "limitsStale" false, limitsFetchedAt := nat "limitsFetchedAt"
      retryAdvised := flag "retryAdvised" false, hasLocalStats := flag "hasLocalStats" true
      hasPromptStats := flag "hasPromptStats" true, summary }

end Record

end Tallystick
