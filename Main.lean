import Tallystick
open Tallystick Tallystick.Collect

def usage : String := "tallystick: agent usage at a glance

  tallystick collect [--force] [AGENT...]   read usage and limits, write the records
  tallystick show [AGENT...]                the records, on the terminal
  tallystick json [AGENT...]                the records, as JSON
  tallystick help

Records are kept in $XDG_STATE_HOME/tallystick/usage, one file an agent."

def main (args : List String) : IO UInt32 := do
  match args with
  | "collect" :: rest =>
    let force := rest.contains "--force"
    let (_, failures) ← collectAll (rest.filter (· != "--force")) force
    for f in failures do IO.eprintln s!"tallystick: {f}"
    return if failures.isEmpty then 0 else 1
  | "show" :: only =>
    let now ← now
    let records := (← loadRecords).filter fun r => only.isEmpty || only.contains r.id
    if records.isEmpty then
      IO.eprintln "tallystick: no records yet; run `tallystick collect`"
      return 1
    IO.print ("\n".intercalate (records.map (Text.render · now)))
    return 0
  | "json" :: only =>
    let records := (← loadRecords).filter fun r => only.isEmpty || only.contains r.id
    IO.println (toJson records).pretty
    return 0
  | _ =>
    IO.println usage
    return if args.isEmpty || args == ["help"] || args == ["--help"] then 0 else 2
