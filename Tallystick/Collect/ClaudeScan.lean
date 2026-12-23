/-
Claude Code's transcripts, read into facts: which replies cost what, which prompts a person
typed.

A transcript is a file of JSON lines under `~/.claude/projects`. The same reply appears on
several lines (once per streamed block) and in several files (a subagent's file replays its
parent's history), so replies carry a key and are told apart later, across all files. Summing
the lines as they come counts this machine's history 2.45 times over.

Reading is incremental. Transcripts only grow, so each file's facts are kept with how far the
file was read; the next run reads on from there.
-/
import Std.Data.HashMap
import Std.Data.HashSet
import Tallystick.Collect.Env
import Tallystick.Core.Stats

namespace Tallystick.Collect.Claude

open System (FilePath)

/-- A reply of a model, as one line of a transcript records it. -/
structure Reply where
  /-- The message and request this is a record of: what tells a repeat from a new reply. -/
  key : String
  /-- When; nothing when the line carried no time. -/
  time : Option Moment
  session : String
  model : String
  tokens : Tokens
  /-- Written by a subagent. -/
  side : Bool
  deriving Inhabited

/-- A prompt a person typed. -/
structure Prompt where
  key : String
  time : Moment
  session : String
  /-- The model that answered it, once one did. -/
  model : Option String
  deriving Inhabited

/-- What one transcript holds, and how far it was read. -/
structure FileFacts where
  id : Sys.FileId := default
  /-- Bytes read; always the start of a line. -/
  offset : Nat := 0
  /-- A hash of the last bytes before `offset`, to notice a file that was replaced. -/
  tail : UInt64 := 0
  replies : Array Reply := #[]
  prompts : Array Prompt := #[]
  deriving Inhabited

/-- The parts of a line worth building. Everything else, which is nearly everything (the text
of replies, tool output, file contents), is skipped unread. -/
def lineShape : Shape :=
  let s := Shape.all
  let usage := Shape.only
    [("input_tokens", s), ("inputTokens", s), ("output_tokens", s), ("outputTokens", s),
     ("cache_read_input_tokens", s), ("cacheReadInputTokens", s),
     ("cache_creation_input_tokens", s), ("cacheCreationInputTokens", s),
     ("iterations", .only
       [("type", s), ("model", s), ("input_tokens", s), ("output_tokens", s),
        ("cache_read_input_tokens", s), ("cache_creation_input_tokens", s)])]
  .only
    [("type", s), ("timestamp", s), ("sessionId", s), ("uuid", s), ("parentUuid", s),
     ("requestId", s), ("messageId", s), ("model", s), ("isSidechain", s), ("isMeta", s),
     ("isCompactSummary", s), ("promptSource", s), ("content", .only []), ("usage", usage),
     ("message", .only
       [("id", s), ("model", s), ("timestamp", s), ("usage", usage),
        ("content", .only [("type", s), ("text", s)])]),
     ("attachment", .only
       [("type", s), ("commandMode", s), ("isMeta", s), ("origin", .only [("kind", s)])])]

/-- A token count: the first spelling present, when it is a number of sensible size. -/
def count (usage : Json) (snake camel : String) : Nat :=
  match (usage.get? snake <|> usage.get? camel) with
  | some j =>
    match j.scaled? 0 with
    | some n => if 0 ≤ n && n < 1000000000000000 then n.toNat else 0
    | none => 0
  | none => 0

def tokensOf (usage : Json) : Tokens where
  input := count usage "input_tokens" "inputTokens"
  output := count usage "output_tokens" "outputTokens"
  cacheRead := count usage "cache_read_input_tokens" "cacheReadInputTokens"
  cacheWrite := count usage "cache_creation_input_tokens" "cacheCreationInputTokens"

def truthy (j : Json) (key : String) : Bool :=
  match j.get? key with
  | some (.bool b) => b
  | some .null | none => false
  | some (.str s) => s != ""
  | some _ => true

def machineSources : List String := ["system", "task-notification", "peer"]

def machinePrompts : List String :=
  ["<task-notification>", "<local-command-stdout>", "<local-command-stderr>",
   "<local-command-caveat>", "[Request interrupted"]

/-- What a person would have typed on a `user` line: the text itself, the first text block of
a list, or nothing when the line carries a tool's result. -/
def userText (line : Json) : Option String :=
  match line.at? ["message", "content"] with
  | some (.str s) => some s
  | some (.arr blocks) =>
    let objs := blocks.filter fun b => match b with | .obj _ => true | _ => false
    if objs.isEmpty || objs.any (fun b => b.strAt? ["type"] == some "tool_result") then none
    else
      match objs.find? (fun b => b.strAt? ["type"] == some "text") with
      | some b => some ((b.strAt? ["text"]).getD "")
      | none => some ""
  | _ => none

/-- Whether a line is a prompt a person typed, rather than one of the many lines a transcript
writes in a person's name: tool results, notifications, the output of local commands. -/
def typedPrompt (line : Json) : Bool :=
  if truthy line "isMeta" || truthy line "isSidechain" || truthy line "isCompactSummary" then false
  else
    let type := line.strAt? ["type"]
    if type == some "attachment" then
      match line.get? "attachment" with
      | some (q@(.obj _)) =>
        q.strAt? ["type"] == some "queued_command" && q.strAt? ["commandMode"] == some "prompt"
          && !truthy q "isMeta"
          && !(match q.strAt? ["origin", "kind"] with
               | some k => machineSources.contains k
               | none => false)
      | _ => false
    else if type != some "user" then false
    else if (match line.strAt? ["promptSource"] with
             | some src => machineSources.contains src
             | none => false) then false
    else
      match userText line with
      | some text => !machinePrompts.any (beginsWith text · (skipSpace := true))
      | none => false

/-- The output of a local command (`/model`, `/clear`), which takes back the prompt that was
booked for the command line itself: the key of that prompt. -/
def retracts (line : Json) : Option String :=
  let type := line.strAt? ["type"]
  let text :=
    if type == some "user" then userText line
    else if type == some "system" then line.strAt? ["content"]
    else none
  match text with
  | some t =>
    if beginsWith t "<local-command-stdout>" || beginsWith t "<local-command-stderr>" then
      line.strAt? ["parentUuid"]
    else none
  | none => none

/-- The facts of one line, added to those of its file. -/
def addLine (path : String) (lineNo : Nat) (line : Json) (facts : FileFacts) : FileFacts := Id.run do
  let mut facts := facts
  let type := (line.strAt? ["type"]).getD ""
  let session := (line.strAt? ["sessionId"]).getD path
  let stamp := (line.strAt? ["timestamp"] <|> line.strAt? ["message", "timestamp"])
  let side := line.get? "isSidechain" |>.bind Json.bool? |>.getD false
  if type == "assistant" then
    let usage := match line.at? ["message", "usage"] with
      | some (u@(.obj _)) => some u
      | _ => match line.get? "usage" with
        | some (u@(.obj _)) => some u
        | _ => none
    let some usage := usage | return facts
    let model := (line.strAt? ["message", "model"] <|> line.strAt? ["model"]).getD "claude"
    let id := (line.strAt? ["message", "id"] <|> line.strAt? ["messageId"]).getD ""
    let key :=
      if id == "" then (line.strAt? ["uuid"]).getD s!"{path}:{lineNo}"
      else match line.strAt? ["requestId"] with
        | some req => s!"{id}:{req}"
        | none => id
    -- A time that is there and cannot be read is not trusted; the line is left out.
    let time : Option (Option Moment) :=
      match stamp with
      | none => some none
      | some s => (Moment.ofIso? s).map some
    let some time := time | return facts
    let tokens := tokensOf usage
    if tokens.total > 0 then
      facts := { facts with replies := facts.replies.push { key, time, session, model, tokens, side } }
      if !side then
        -- The prompts still waiting for an answer were answered by this model.
        facts := { facts with prompts := facts.prompts.map fun p =>
          if p.model.isNone then { p with model := some model } else p }
    -- An advisor consulted during the reply is billed under its own model.
    if let some (.arr its) := usage.get? "iterations" then
      let mut i := 0
      for it in its do
        if it.strAt? ["type"] == some "advisor_message" then
          if let some m := it.strAt? ["model"] then
            let t := tokensOf it
            if m != "" && t.total > 0 then
              let advisor : Reply := { key := s!"{key}:advisor:{i}", time, session, model := m, tokens := t, side }
              facts := { facts with replies := facts.replies.push advisor }
        i := i + 1
    return facts
  if let some parent := retracts line then
    facts := { facts with prompts := facts.prompts.filter (·.key != parent) }
  if typedPrompt line then
    if let some time := stamp.bind Moment.ofIso? then
      let key := (line.strAt? ["uuid"]).getD s!"{path}:{lineNo}"
      if !facts.prompts.any (·.key == key) then
        facts := { facts with prompts := facts.prompts.push { key, time, session, model := none } }
  return facts

/-- The facts of every complete line in `bytes`, added to `facts`; and how many bytes those
lines took. A last line without its newline is left for the next read. -/
def addBytes (path : String) (bytes : ByteArray) (facts : FileFacts) : FileFacts × Nat := Id.run do
  let mut facts := facts
  let mut i := 0
  let mut lineNo := 0
  while i < bytes.size do
    let j := (Sys.findByte bytes 10 i.toUSize).toNat
    if j ≥ bytes.size then break
    if j > i then
      match Json.parseBytes bytes lineShape i j with
      | .ok line => facts := addLine path lineNo line facts
      | .error _ => pure ()
    i := j + 1
    lineNo := lineNo + 1
  return (facts, i)

/-- How many bytes before the offset vouch for a file being the one read before. -/
def tailSpan : Nat := 4096

def tailOf (path : String) (offset : Nat) : IO UInt64 := do
  let span := min tailSpan offset
  return fnv (← Sys.readRange path (offset - span).toUInt64 span.toUInt64)

/-- The facts of a transcript, given what an earlier run kept of it. Unchanged files cost one
`stat`; files that grew are read from where the last read stopped; anything else is read
again from the start. The flag says whether anything was read. -/
def readFile (path : String) (kept : Option FileFacts) : IO (FileFacts × Bool) := do
  let id ← Sys.fileId path
  let fresh : FileFacts := { id }
  let base ← match kept with
    | none => pure fresh
    | some k =>
      if k.id == id then return (k, false)
      else if k.id.dev == id.dev && k.id.ino == id.ino && k.offset ≤ id.size.toNat
          && (← tailOf path k.offset) == k.tail then
        pure { k with id }
      else pure fresh
  let bytes ← Sys.readRange path base.offset.toUInt64 (id.size - base.offset.toUInt64)
  let (facts, used) := addBytes path bytes base
  let offset := base.offset + used
  return ({ facts with offset, tail := ← tailOf path offset }, true)

/-! ## The index: every file's facts, kept between runs -/

def indexVersion : Nat := 1

def replyJson (r : Reply) : Json :=
  .arr #[.str r.key, toJson r.time, .str r.session, .str r.model, toJson r.tokens.input,
    toJson r.tokens.output, toJson r.tokens.cacheRead, toJson r.tokens.cacheWrite, .bool r.side]

def replyOfJson? (j : Json) : Option Reply := do
  let #[key, time, session, model, i, o, cr, cw, side] ← j.arr? | none
  some
    { key := ← key.str?, time := time.int?, session := ← session.str?, model := ← model.str?
      tokens := { input := ← i.nat?, output := ← o.nat?, cacheRead := ← cr.nat?, cacheWrite := ← cw.nat? }
      side := ← side.bool? }

def promptJson (p : Prompt) : Json :=
  .arr #[.str p.key, toJson p.time, .str p.session, toJson p.model]

def promptOfJson? (j : Json) : Option Prompt := do
  let #[key, time, session, model] ← j.arr? | none
  some { key := ← key.str?, time := ← time.int?, session := ← session.str?, model := model.str? }

def factsJson (f : FileFacts) : Json := Json.mkObj
  [("size", toJson f.id.size.toNat), ("mtimeNs", toJson f.id.mtimeNs.toNat),
   ("dev", toJson f.id.dev.toNat), ("ino", toJson f.id.ino.toNat), ("offset", toJson f.offset),
   ("tail", toJson f.tail.toNat), ("replies", .arr (f.replies.map replyJson)),
   ("prompts", .arr (f.prompts.map promptJson))]

def factsOfJson? (j : Json) : Option FileFacts := do
  let u (key : String) : Option UInt64 := (j.natAt? [key]).map (·.toUInt64)
  some
    { id := { size := ← u "size", mtimeNs := ← u "mtimeNs", dev := ← u "dev", ino := ← u "ino" }
      offset := ← j.natAt? ["offset"], tail := ← u "tail"
      replies := (← (← j.get? "replies").arr?).filterMap replyOfJson?
      prompts := (← (← j.get? "prompts").arr?).filterMap promptOfJson? }

abbrev Index := Std.HashMap String FileFacts

def loadIndex (path : FilePath) : IO Index := do
  let some j ← readJson? path | return {}
  if j.natAt? ["version"] != some indexVersion then return {}
  let some (.obj files) := j.get? "files" | return {}
  return files.foldl (init := {}) fun idx (file, facts) =>
    match factsOfJson? facts with
    | some f => idx.insert file f
    | none => idx

def saveIndex (path : FilePath) (files : Array (String × FileFacts)) : IO Unit :=
  writeAtomic path <| Json.render <| Json.mkObj
    [("version", toJson indexVersion), ("files", .obj (files.map fun (p, f) => (p, factsJson f)))]

/-- Every transcript below `dir`, subagents' included, in a fixed order. -/
partial def transcripts (dir : FilePath) : IO (Array String) := do
  let mut out := #[]
  let entries ← try dir.readDir catch _ => pure #[]
  for e in entries do
    if ← e.path.isDir then out := out ++ (← transcripts e.path)
    else if e.path.extension == some "jsonl" then out := out.push e.path.toString
  return out.qsort (· < ·)

/-- The facts of every transcript below the directories `projects`, through the index at
`indexPath`. -/
def scan (projects : List FilePath) (indexPath : FilePath) : IO (Array (String × FileFacts)) := do
  let index ← loadIndex indexPath
  let mut files := #[]
  for dir in projects do files := files ++ (← transcripts dir)
  let mut out := #[]
  let mut changed := files.size != index.size
  for file in files do
    try
      let (facts, read) ← readFile file index[file]?
      out := out.push (file, facts)
      changed := changed || read
    catch _ => changed := true  -- deleted while we looked: gone from the index too
  if changed then
    try saveIndex indexPath out catch _ => pure ()
  return out

/-! ## From facts to rows -/

/-- Whether a model is Anthropic's, and so this collector's to count. Claude Code can be
pointed at other providers; their replies are theirs. -/
def ours (model : String) : Bool := contains model.toLower "claude"

/-- One record a reply, across every file: of the lines that record the same reply, the one
that saw the most output, which is the last block of the stream; a later line wins a tie. -/
def dedupe (files : Array (String × FileFacts)) : Array Reply := Id.run do
  let mut best : Std.HashMap String Reply := {}
  let mut order : Array String := #[]
  for (_, facts) in files do
    for r in facts.replies do
      match best[r.key]? with
      | none =>
        best := best.insert r.key r
        order := order.push r.key
      | some old => if r.tokens.output ≥ old.tokens.output then best := best.insert r.key r
  return order.filterMap (best[·]?)

/-- The rows the statistics are made of. A line without a time counts as written today. -/
def rows (files : Array (String × FileFacts)) (zone : Zone) (today : Day) : List Row := Id.run do
  let dayOf (m : Moment) : Day := Day.ofEpoch m (zone m)
  let mut out : Array Row := #[]
  for r in dedupe files do
    if ours r.model then
      out := out.push
        { day := some ((r.time.map dayOf).getD today), session := some r.session, model := r.model
          tokens := r.tokens }
  -- A session was in use on a day when any record of a reply says so, repeats included:
  -- a fork keeps the session it came from alive.
  let mut seen : Std.HashSet (Int × String) := {}
  for (_, facts) in files do
    for r in facts.replies do
      if ours r.model then
        let day := (r.time.map dayOf).getD today
        if !seen.contains (day.ord, r.session) then
          seen := seen.insert (day.ord, r.session)
          out := out.push { day := some day, session := some r.session, model := r.model }
  let mut typed : Std.HashSet String := {}
  for (_, facts) in files do
    for p in facts.prompts do
      if !typed.contains p.key && (p.model.map ours).getD true then
        typed := typed.insert p.key
        out := out.push
          { day := some (dayOf p.time), session := some p.session, model := p.model.getD "claude"
            prompts := 1 }
  return out.toList

end Tallystick.Collect.Claude
