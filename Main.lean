import Tallystick
open Tallystick Tallystick.Collect

def main (_args : List String) : IO UInt32 := do
  let t0 ← IO.monoMsNow
  let zone ← localZone
  let now ← now
  let today := Day.ofEpoch now (zone now)
  let files ← Claude.scan ((← home) / ".claude" / "projects") ((← cacheDir) / "claude-index.json")
  let t1 ← IO.monoMsNow
  let rows := Claude.rows files zone today
  let s := Summary.ofRows rows today
  let t2 ← IO.monoMsNow
  IO.println s!"files {files.size} rows {rows.length} scan {t1 - t0}ms summarize {t2 - t1}ms"
  IO.println s!"total {s.totalTokens} prompts {s.totalPrompts} sessions {s.totalSessions} today {s.todayTokens}"
  for (m, t) in s.models do IO.println s!"  {m} {t.total}"
  for (d, n) in s.recent do IO.println s!"  {d} {d.weekdayName} {compact n}"
  return 0
