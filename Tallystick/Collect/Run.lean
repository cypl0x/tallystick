/-
Running the collectors and keeping their records where a panel finds them.
-/
import Tallystick.Collect.Claude
import Tallystick.Collect.Codex

namespace Tallystick.Collect

open System (FilePath)

/-- The agents there is a collector for, in the order they are shown. -/
def collectors : List (String × (Bool → IO Record)) :=
  [("claude", fun force => Claude.collect force), ("codex", fun force => Codex.collect force)]

def recordPath (id : String) : IO FilePath := return (← usageDir) / s!"{id}.json"

/-- Runs the collectors named in `only`, or all of them, and writes their records. A collector
that fails leaves its last record in place and is reported; the others still run. -/
def collectAll (only : List String) (force : Bool) : IO (List Record × List String) := do
  let mut records := []
  let mut failures := []
  for (id, collect) in collectors do
    if only.isEmpty || only.contains id then
      try
        let record ← collect force
        writeAtomic (← recordPath id) ((toJson record).pretty ++ "\n")
        records := records ++ [record]
      catch e => failures := failures ++ [s!"{id}: {e}"]
  return (records, failures)

/-- The records on disk that are worth showing, in the collectors' order, then any others. -/
def loadRecords : IO (List Record) := do
  let dir ← usageDir
  let entries ← try dir.readDir catch _ => pure #[]
  let mut found : List Record := []
  for e in entries.qsort (·.fileName < ·.fileName) do
    if e.path.extension == some "json" then
      if let some j ← readJson? e.path then
        if let some r := Record.ofJson? j then
          if r.ready then found := found ++ [r]
  let known := collectors.map (·.1)
  let rank (r : Record) : Nat := (known.idxOf? r.id).getD known.length
  return (found.toArray.qsort fun a b => rank a < rank b).toList

end Tallystick.Collect
