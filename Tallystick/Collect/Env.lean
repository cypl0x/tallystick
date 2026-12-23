/-
Where things are on this machine, what time it is, and files written so that a reader never
sees half of one.
-/
import Std.Time
import Tallystick.Sys
import Tallystick.Json
import Tallystick.Core.Time

namespace Tallystick.Collect

open System (FilePath)

def home : IO FilePath := do
  return ((← IO.getEnv "HOME").getD "/")

/-- An XDG base directory: the variable when it names an absolute path, else the default
below the home directory. -/
def xdg (var fallback : String) : IO FilePath := do
  match (← IO.getEnv var) with
  | some v => if v.startsWith "/" then return v else return (← home) / fallback
  | none => return (← home) / fallback

/-- Where the records are written, one file an agent; the panel watches this directory. -/
def usageDir : IO FilePath := do
  match (← IO.getEnv "TALLYSTICK_USAGE_DIR") with
  | some d => return d
  | none => return (← xdg "XDG_STATE_HOME" ".local/state") / "tallystick" / "usage"

/-- Where what can be computed again is kept: the transcript index, the last good limits. -/
def cacheDir : IO FilePath := do
  return (← xdg "XDG_CACHE_HOME" ".cache") / "tallystick"

def nowMs : IO Nat := do
  return (← Std.Time.Timestamp.now).toMillisecondsSinceUnixEpoch.val.toNat

def now : IO Moment := do
  return (← Std.Time.Timestamp.now).toSecondsSinceUnixEpoch.val

/-- This machine's time zone, from `$TZ` or `/etc/localtime`; UTC when neither can be read. -/
def localZone : IO Zone := do
  try
    let rules ← Std.Time.Database.defaultGetLocalZoneRules
    return fun m =>
      (Std.Time.DateTime.ofTimestamp (Std.Time.Timestamp.ofSecondsSinceUnixEpoch ⟨m⟩) rules)
        |>.timezone.offset.second.val
  catch _ => return fun _ => 0

/-- Writes a file under a temporary name and renames it into place, so that a reader sees the
old content or the new, never a part. -/
def writeAtomic (path : FilePath) (text : String) : IO Unit := do
  if let some dir := path.parent then IO.FS.createDirAll dir
  let tmp : FilePath := path.toString ++ s!".tmp{← IO.monoNanosNow}"
  IO.FS.writeFile tmp text
  IO.FS.rename tmp path

/-- The JSON document in a file, or nothing when the file is missing or is not JSON. -/
def readJson? (path : FilePath) (shape : Shape := .all) : IO (Option Json) := do
  try
    let bytes ← IO.FS.readBinFile path
    match Json.parseBytes bytes shape with
    | .ok j => return some j
    | .error _ => return none
  catch _ => return none

/-- The settings, `$XDG_CONFIG_HOME/tallystick/config.json`; nothing when there is no such
file. Every run reads them, whoever started it: the timer, the panel, a click on the bar. -/
def settings : IO (Option Json) := do
  readJson? ((← xdg "XDG_CONFIG_HOME" ".config") / "tallystick" / "config.json")

/-- More directories of transcripts: those of the same account on other machines, copied
here. They are named in the settings under `key`, as a list, and in the environment variable
`var`, with colons between them. `~/` is the home directory; other relative paths and empty
entries are left out. -/
def moreDirs (key var : String) : IO (List FilePath) := do
  let fromSettings := match (← settings).bind (·.get? key) with
    | some (.arr items) => items.toList.filterMap Json.str?
    | _ => []
  let fromEnv := ((← IO.getEnv var).getD "").splitOn ":"
  let home ← home
  return (fromSettings ++ fromEnv).filterMap fun d =>
    if d.startsWith "/" then some ⟨d⟩
    else if d.startsWith "~/" then some (home / (d.drop 2).toString)
    else none

/-- Whether `needle` occurs in `s`. -/
def contains (s needle : String) : Bool :=
  let hay := s.toUTF8
  let n := needle.toUTF8
  (Sys.findBytes hay n 0 hay.size.toUSize).toNat < hay.size || n.size == 0

/-- Whether the bytes of `s`, after leading white space, begin with `pre`. -/
def beginsWith (s pre : String) (skipSpace : Bool := false) : Bool := Id.run do
  let b := s.toUTF8
  let mut i := 0
  if skipSpace then
    while i < b.size && (b[i]! == 32 || b[i]! == 10 || b[i]! == 9 || b[i]! == 13) do i := i + 1
  return Sys.matchesAt b pre.toUTF8 i

/-- FNV-1a over bytes: enough to tell whether the end of a file is still what it was. -/
def fnv (b : ByteArray) : UInt64 := Id.run do
  let mut h : UInt64 := 0xcbf29ce484222325
  for c in b do
    h := (h ^^^ c.toUInt64) * 0x100000001b3
  return h

end Tallystick.Collect
