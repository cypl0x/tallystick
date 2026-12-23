/-
A record as the one object a Waybar custom module reads: `text`, `tooltip`, `class`,
`percentage`, `alt`.
-/
import Tallystick.View

namespace Tallystick.Waybar

/-- A window in two or three letters. -/
def short (l : Limit) : String :=
  match l.window with
  | "Session" => "5h"
  | "Weekly" => "7d"
  | "Monthly" => "30d"
  | other => other

/-- The text for the bar: the agent's own limits, `5h 42% · 7d 61%`. -/
def text (r : Record) : String :=
  match r.mainLimits with
  | [] => "–"
  | ls => " · ".intercalate (ls.map fun l => s!"{short l} {l.used.percent}%")

def tooltip (r : Record) (now : Moment) (zone : Zone) : String :=
  let v := View.of r now zone
  let head := r.name ++ (if r.tier == "" then "" else s!" · {r.tier}")
  let notice := match v.notice with
    | some (status, help) => [status ++ (if help == "" then "" else s!". {help}")]
    | none => []
  let limits := v.limits.map fun l => s!"{l.name}: {l.percent} · {l.detail}"
  let stale := if v.limitsNote == "" then [] else [s!"Limits {v.limitsNote}"]
  "\n".intercalate ([head] ++ notice ++ limits ++ stale ++ ["", s!"Today: {v.today}", s!"All: {v.totals}"])

/-- The module's object. Its classes: the agent, how pressing its limits are, and `stale` when
they were kept past a failed check. -/
def render (r : Record) (now : Moment) (zone : Zone) : Json :=
  let classes := [r.id, r.severity.name] ++ (if r.limitsStale || r.status != "" then ["stale"] else [])
  Json.mkObj
    [("text", toJson (text r)), ("tooltip", toJson (tooltip r now zone)), ("class", toJson classes),
     ("alt", toJson r.severity.name), ("percentage", toJson r.peak.percent)]

/-- What the bar shows when there is no record to show. -/
def missing (id : String) : Json :=
  Json.mkObj
    [("text", toJson "–"), ("tooltip", toJson s!"No usage recorded for {id} yet. Run `tallystick collect`."),
     ("class", toJson [id, "missing"]), ("alt", toJson "missing"), ("percentage", toJson 0)]

end Tallystick.Waybar
