import Tallystick
import Panel
open Tallystick Tallystick.Collect

def usage : String := "tallystick: agent usage at a glance

  tallystick collect [--force] [AGENT...]   read usage and limits, write the records
  tallystick panel [OPTION...]              the panel; started again, it shows the one running
  tallystick show [--demo] [AGENT...]       the records, on the terminal
  tallystick waybar [--demo] [AGENT]        one record, as a Waybar custom module reads it
  tallystick json [--demo] [AGENT...]       the records, as JSON
  tallystick help

Options of `panel`, for the panel that runs:
  --toggle    show it, or hide it      --show, --hide
  --refresh   measure again            --quit

Options of `panel`, for the one being started:
  --hidden          wait for --toggle before showing
  --agent ID        the agent shown first
  --place WHERE     top-right (the default), top-left, bottom-right, bottom-left, top, bottom
  --margin PIXELS   the gap to the screen's edge (8)
  --width PIXELS    (380)
  --stay            stay when a button is pressed elsewhere; other windows keep the keyboard
  --no-keyboard     never take the keyboard: for the pointer only, stays until toggled
  --window          an ordinary window, even where the panel could sit on the desktop
  --demo            made-up records
  --shot FILE       save a picture of the panel and leave; with --scale N (2)

Keys in the panel: Tab, arrows or 1-9 change the agent, r measures again, Escape hides.
So does a press of a button anywhere beside it.

Records are kept in $XDG_STATE_HOME/tallystick/usage, one file an agent.
A style sheet in $XDG_CONFIG_HOME/tallystick/style.css is laid over the built-in one."

/-- The options of `panel`, or what is wrong with them. -/
def panelOptions : List String → Panel.Options → Array String → Except String (Panel.Options × Array String)
  | [], o, fwd => .ok (o, fwd)
  | "--demo" :: rest, o, fwd => panelOptions rest { o with demo := true } fwd
  | "--hidden" :: rest, o, fwd => panelOptions rest { o with hidden := true } fwd
  | "--window" :: rest, o, fwd => panelOptions rest { o with window := true } fwd
  | "--stay" :: rest, o, fwd => panelOptions rest { o with stay := true } fwd
  | "--no-keyboard" :: rest, o, fwd => panelOptions rest { o with noKeyboard := true } fwd
  | "--agent" :: id :: rest, o, fwd => panelOptions rest { o with agent := some id } fwd
  | "--shot" :: path :: rest, o, fwd => panelOptions rest { o with shot := some path } fwd
  | "--place" :: p :: rest, o, fwd =>
    match Panel.Place.parse? p with
    | some place => panelOptions rest { o with place } fwd
    | none => .error s!"--place {p}: not a place"
  | "--margin" :: n :: rest, o, fwd =>
    match n.toNat? with
    | some margin => panelOptions rest { o with margin } fwd
    | none => .error s!"--margin {n}: not a number"
  | "--width" :: n :: rest, o, fwd =>
    match n.toNat? with
    | some width => panelOptions rest { o with width } fwd
    | none => .error s!"--width {n}: not a number"
  | "--scale" :: n :: rest, o, fwd =>
    match n.toNat? with
    | some scale => panelOptions rest { o with scale := scale.toFloat } fwd
    | none => .error s!"--scale {n}: not a number"
  | arg :: rest, o, fwd =>
    if ["--toggle", "--show", "--hide", "--refresh", "--quit"].contains arg then panelOptions rest o (fwd.push arg)
    else .error s!"{arg}: not an option of `panel`"

/-- The records asked for: made up with `--demo`, else the ones on disk; all, or those named. -/
def wanted (args : List String) : IO (List Record × List String) := do
  let only := args.filter (· != "--demo")
  let all ← if args.contains "--demo" then pure (Demo.records (← now) (← localZone)) else loadRecords
  return (all.filter fun r => only.isEmpty || only.contains r.id, only)

def main (args : List String) : IO UInt32 := do
  match args with
  | "collect" :: rest =>
    let force := rest.contains "--force"
    let (_, failures) ← collectAll (rest.filter (· != "--force")) force
    for f in failures do IO.eprintln s!"tallystick: {f}"
    return if failures.isEmpty then 0 else 1
  | "panel" :: rest =>
    match panelOptions rest {} #[] with
    | .ok (opts, forward) => Panel.run opts forward
    | .error e =>
      IO.eprintln s!"tallystick: {e}"
      return 2
  | "show" :: rest =>
    let (records, _) ← wanted rest
    if records.isEmpty then
      IO.eprintln "tallystick: no records yet; run `tallystick collect`"
      return 1
    let now ← now
    IO.print ("\n".intercalate (records.map (Text.render · now)))
    return 0
  | "waybar" :: rest =>
    let (records, only) ← wanted rest
    let now ← now
    let zone ← localZone
    let out := match records.head? with
      | some r => Waybar.render r now zone
      | none => Waybar.missing (only.head?.getD "agent")
    IO.println out.render
    return 0
  | "json" :: rest =>
    let (records, _) ← wanted rest
    IO.println (toJson records).pretty
    return 0
  | _ =>
    IO.println usage
    return if args.isEmpty || args == ["help"] || args == ["--help"] then 0 else 2
