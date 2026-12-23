/-
The tests: `lake test`. What is proved is not tested again; this is for what meets the world:
parsing, the formats of other programs, files that grow.
-/
import Tallystick
open Tallystick Tallystick.Collect

structure Tally where
  passed : Nat := 0
  failed : Array String := #[]

abbrev TestM := StateT Tally IO

def check (name : String) (ok : Bool) : TestM Unit :=
  modify fun t => if ok then { t with passed := t.passed + 1 } else { t with failed := t.failed.push name }

def eq [BEq α] [ToString α] (name : String) (got want : α) : TestM Unit :=
  check s!"{name}: got {got}, want {want}" (got == want)

def parse! (s : String) (shape : Shape := .all) : Json :=
  match Json.parse s shape with
  | .ok j => j
  | .error e => .str s!"PARSE ERROR {e}"

/-! ## JSON -/

def jsonTests : TestM Unit := do
  let doc := "{\"a\":[1,-2.50,3e2,1.25e-1,true,null],\"s\":\"h\\u00e9\\n\\ud83d\\ude00\\\"x\",\"o\":{},\"e\":[]}"
  eq "json round trip" (parse! doc).render "{\"a\":[1,-2.5,300,0.125,true,null],\"s\":\"hé\\n😀\\\"x\",\"o\":{},\"e\":[]}"
  eq "json nat" ((parse! "{\"n\": 1.2e1}").natAt? ["n"]) (some 12)
  eq "json not a nat" ((parse! "{\"n\": 1.5}").natAt? ["n"]) none
  eq "json scaled" ((parse! "71.25").scaled? 2) (some 7125)
  eq "json scaled rounds down" ((parse! "7.999").scaled? 2) (some 799)
  eq "json fraction" (Json.num 840 (-4)).render "0.084"
  eq "json small fraction" (Json.num 5 (-4)).render "0.0005"
  eq "json negative fraction" (Json.num (-25) (-1)).render "-2.5"
  check "json rejects an open array" ((Json.parse "[1,2").toOption.isNone)
  check "json rejects trailing content" ((Json.parse "{\"a\":1}x").toOption.isNone)
  check "json rejects a bare word" ((Json.parse "nope").toOption.isNone)
  -- A shape builds what it names and skips the rest, however deep or strange.
  let shaped := parse! "{\"skip\":{\"x\":[1,{\"y\":\"}]\\\"\"}]},\"keep\":{\"a\":1,\"b\":[2]},\"also\":\"s\"}"
    (.only [("keep", .only [("a", .all)]), ("also", .all)])
  eq "json shape" shaped.render "{\"keep\":{\"a\":1},\"also\":\"s\"}"
  eq "json pretty" (parse! "{\"a\":[1],\"b\":{}}").pretty "{\n  \"a\": [\n    1\n  ],\n  \"b\": {}\n}"

/-! ## Days and moments -/

def timeTests : TestM Unit := do
  -- Every day of three centuries survives the trip to a date and back, and follows its
  -- predecessor: by a day, or to the first of the next month or year.
  let first := (Day.ofCivil 1900 1 1).ord
  let last := (Day.ofCivil 2200 1 1).ord
  let mut bad := 0
  let mut prev := (Day.mk (first - 1)).civil
  for i in [0:(last - first).toNat] do
    let d : Day := ⟨first + i⟩
    let (y, m, dd) := d.civil
    if (Day.ofCivil y m dd).ord != d.ord then bad := bad + 1
    let (py, pm, pd) := prev
    let follows := (y == py && m == pm && dd == pd + 1) || (y == py && m == pm + 1 && dd == 1)
      || (y == py + 1 && m == 1 && pm == 12 && dd == 1)
    if !follows then bad := bad + 1
    prev := (y, m, dd)
  eq "civil dates, 1900 to 2200" bad 0
  eq "epoch" (Day.ofCivil 1970 1 1).ord 0
  eq "a known Wednesday" (Day.ofCivil 2026 12 23).weekdayName "Wed"
  eq "leap day" (Day.ofCivil 2028 2 29).iso "2028-02-29"
  eq "iso Z" (Moment.ofIso? "2026-12-23T17:30:00Z") (some 1798047000)
  eq "iso millis" (Moment.ofIso? "2026-12-23T17:30:00.123Z") (some 1798047000)
  eq "iso micros and offset" (Moment.ofIso? "2026-12-23T18:30:00.676633+01:00") (some 1798047000)
  eq "iso negative offset" (Moment.ofIso? "2026-12-23T12:30:00-05:00") (some 1798047000)
  eq "iso junk" (Moment.ofIso? "2026-13-23T17:30:00Z") none
  eq "iso short" (Moment.ofIso? "yesterday") none
  eq "moment iso" (Moment.iso 1798047000) "2026-12-23T17:30:00+00:00"
  eq "local day, east" (Day.ofEpoch 1798066800 3600).iso "2026-12-24"
  eq "local day, utc" (Day.ofEpoch 1798066800).iso "2026-12-23"
  eq "before 1970" (Day.ofEpoch (-1)).iso "1969-12-31"
  eq "day iso back" ((Day.ofIso? "2026-12-23").map (·.ord)) (some (Day.ofCivil 2026 12 23).ord)
  eq "week" ((Day.ofCivil 2026 12 23).week.map Day.weekdayName) ["Thu", "Fri", "Sat", "Sun", "Mon", "Tue", "Wed"]
  eq "span minutes" (spanText 1080) "18m"
  eq "span hours" (spanText 11100) "3h 05m"
  eq "span days" (spanText 316800) "3d 16h"
  eq "span past" (spanText (-5)) "now"
  eq "compact small" (compact 999) "999"
  eq "compact K" (compact 467400) "467.4K"
  eq "compact M" (compact 29800000) "29.8M"
  eq "compact rounds down" (compact 1999999) "1.9M"
  eq "compact B" (compact 1614098957) "1.6B"

/-! ## Claude Code -/

def claudeLines : String := "\n".intercalate [
  -- A reply streamed in three blocks: one message, three lines, growing output.
  "{\"type\":\"user\",\"uuid\":\"u1\",\"timestamp\":\"2026-12-23T10:00:00.000Z\",\"sessionId\":\"s1\",\"promptSource\":\"typed\",\"message\":{\"role\":\"user\",\"content\":\"hello\"}}",
  "{\"type\":\"assistant\",\"timestamp\":\"2026-12-23T10:00:01.000Z\",\"sessionId\":\"s1\",\"requestId\":\"req_1\",\"message\":{\"id\":\"msg_1\",\"model\":\"claude-opus-5-5\",\"content\":[{\"type\":\"text\",\"text\":\"a } tricky \\\" string\"}],\"usage\":{\"input_tokens\":10,\"output_tokens\":1,\"cache_read_input_tokens\":100,\"cache_creation_input_tokens\":5}}}",
  "{\"type\":\"assistant\",\"timestamp\":\"2026-12-23T10:00:02.000Z\",\"sessionId\":\"s1\",\"requestId\":\"req_1\",\"message\":{\"id\":\"msg_1\",\"model\":\"claude-opus-5-5\",\"usage\":{\"input_tokens\":10,\"output_tokens\":40,\"cache_read_input_tokens\":100,\"cache_creation_input_tokens\":5}}}",
  "{\"type\":\"assistant\",\"timestamp\":\"2026-12-23T10:00:03.000Z\",\"sessionId\":\"s1\",\"requestId\":\"req_1\",\"message\":{\"id\":\"msg_1\",\"model\":\"claude-opus-5-5\",\"usage\":{\"input_tokens\":10,\"output_tokens\":40,\"cache_read_input_tokens\":100,\"cache_creation_input_tokens\":5}}}",
  -- A tool's result is written as a user line; it is no prompt.
  "{\"type\":\"user\",\"uuid\":\"u2\",\"timestamp\":\"2026-12-23T10:00:04.000Z\",\"sessionId\":\"s1\",\"message\":{\"role\":\"user\",\"content\":[{\"type\":\"tool_result\",\"content\":\"{ unbalanced [\"}]}}",
  -- A synthetic reply costs nothing and is nothing.
  "{\"type\":\"assistant\",\"timestamp\":\"2026-12-23T10:00:05.000Z\",\"sessionId\":\"s1\",\"message\":{\"id\":\"x\",\"model\":\"<synthetic>\",\"usage\":{\"input_tokens\":0,\"output_tokens\":0}}}",
  -- A local command: booked as a prompt, taken back by its output.
  "{\"type\":\"user\",\"uuid\":\"u3\",\"timestamp\":\"2026-12-23T10:01:00.000Z\",\"sessionId\":\"s1\",\"message\":{\"role\":\"user\",\"content\":\"/model\"}}",
  "{\"type\":\"user\",\"uuid\":\"u4\",\"parentUuid\":\"u3\",\"timestamp\":\"2026-12-23T10:01:01.000Z\",\"sessionId\":\"s1\",\"message\":{\"role\":\"user\",\"content\":\"<local-command-stdout>Set model</local-command-stdout>\"}}",
  -- Lines written in a person's name by the machine.
  "{\"type\":\"user\",\"uuid\":\"u5\",\"isMeta\":true,\"timestamp\":\"2026-12-23T10:02:00.000Z\",\"sessionId\":\"s1\",\"message\":{\"role\":\"user\",\"content\":\"meta\"}}",
  "{\"type\":\"user\",\"uuid\":\"u6\",\"promptSource\":\"system\",\"timestamp\":\"2026-12-23T10:02:01.000Z\",\"sessionId\":\"s1\",\"message\":{\"role\":\"user\",\"content\":\"sys\"}}",
  "{\"type\":\"user\",\"uuid\":\"u7\",\"timestamp\":\"2026-12-23T10:02:02.000Z\",\"sessionId\":\"s1\",\"message\":{\"role\":\"user\",\"content\":\"  <task-notification>done</task-notification>\"}}",
  "{\"type\":\"attachment\",\"uuid\":\"u8\",\"timestamp\":\"2026-12-23T10:02:03.000Z\",\"sessionId\":\"s1\",\"attachment\":{\"type\":\"queued_command\",\"commandMode\":\"prompt\"}}",
  "{\"type\":\"attachment\",\"uuid\":\"u9\",\"timestamp\":\"2026-12-23T10:02:04.000Z\",\"sessionId\":\"s1\",\"attachment\":{\"type\":\"queued_command\",\"commandMode\":\"prompt\",\"origin\":{\"kind\":\"peer\"}}}",
  -- Another provider's model, behind Claude Code: not ours to count.
  "{\"type\":\"assistant\",\"timestamp\":\"2026-12-23T10:03:00.000Z\",\"sessionId\":\"s1\",\"requestId\":\"req_9\",\"message\":{\"id\":\"msg_9\",\"model\":\"glm-4.6\",\"usage\":{\"input_tokens\":7,\"output_tokens\":7}}}",
  "this line is not JSON",
  "{\"type\":\"assistant\",\"timestamp\":\"2026-12-22T23:30:00.000Z\",\"sessionId\":\"s2\",\"requestId\":\"req_2\",\"message\":{\"id\":\"msg_2\",\"model\":\"claude-haiku-4-5-20251001\",\"usage\":{\"input_tokens\":1,\"output_tokens\":2}}}",
  ""]

/-- A subagent's file: its parent's reply again, and one of its own. -/
def claudeFork : String := "\n".intercalate [
  "{\"type\":\"assistant\",\"isSidechain\":true,\"timestamp\":\"2026-12-23T10:00:03.000Z\",\"sessionId\":\"s1\",\"requestId\":\"req_1\",\"message\":{\"id\":\"msg_1\",\"model\":\"claude-opus-5-5\",\"usage\":{\"input_tokens\":10,\"output_tokens\":40,\"cache_read_input_tokens\":100,\"cache_creation_input_tokens\":5}}}",
  "{\"type\":\"assistant\",\"isSidechain\":true,\"timestamp\":\"2026-12-23T10:05:00.000Z\",\"sessionId\":\"s1\",\"requestId\":\"req_3\",\"message\":{\"id\":\"msg_3\",\"model\":\"claude-opus-5-5\",\"usage\":{\"input_tokens\":3,\"output_tokens\":4}}}",
  ""]

def claudeTests : TestM Unit := do
  let (main, used) := Claude.addBytes "main.jsonl" claudeLines.toUTF8 {}
  eq "claude consumed everything" used claudeLines.toUTF8.size
  eq "claude reply lines" main.replies.size 5
  eq "claude prompts" (main.prompts.map (·.key)).toList ["u1", "u8"]
  eq "claude prompt model" (main.prompts.map (·.model)).toList [some "claude-opus-5-5", some "glm-4.6"]
  let (fork, _) := Claude.addBytes "fork.jsonl" claudeFork.toUTF8 {}
  let files := #[("fork.jsonl", fork), ("main.jsonl", main)]
  let replies := Claude.dedupe files
  eq "claude replies, told apart" replies.size 4
  let zone : Zone := fun _ => 3600
  let today := Day.ofCivil 2026 12 23
  let s := Summary.ofRows (Claude.rows files zone today) today
  -- msg_1 once (155), msg_3 (7), msg_2 (3, at 00:30 local: today); glm is not ours.
  eq "claude today" s.todayTokens 165
  eq "claude total" s.totalTokens 165
  eq "claude models" (s.models.map fun (m, t) => (m, t.total)) [("claude-opus-5-5", 162), ("claude-haiku-4-5-20251001", 3)]
  eq "claude prompts counted" s.totalPrompts 1
  eq "claude sessions" s.totalSessions 2
  eq "claude week" (s.recent.map (·.2)) [0, 0, 0, 0, 0, 0, 165]
  -- In UTC the haiku reply belongs to the day before.
  let utc := Summary.ofRows (Claude.rows files (fun _ => 0) today) today
  eq "claude week, utc" (utc.recent.map (·.2)) [0, 0, 0, 0, 0, 3, 162]
  -- A last line without its newline waits for the rest.
  let partialLine := "{\"type\":\"assistant\",\"timestamp\":\"2026-12-23T10:00:01.000Z\",\"sessionId\":\"s1\",\"requestId\":\"r\",\"message\":{\"id\":\"m\",\"model\":\"claude-x\",\"usage\":{\"input_tokens\":1"
  let (cut, usedNone) := Claude.addBytes "p" partialLine.toUTF8 {}
  eq "claude partial line read" usedNone 0
  eq "claude partial line replies" cut.replies.size 0

/-- Transcripts of the same account from two machines: every file is read, wherever it is, and
a transcript that was copied from one to the other is not counted twice. -/
def rootsTests : TestM Unit := do
  let dir ← IO.FS.createTempDir
  let here := dir / "here" / "projects" / "p"
  let there := dir / "there" / "projects" / "p"
  IO.FS.createDirAll here
  IO.FS.createDirAll there
  IO.FS.writeFile (here / "main.jsonl") (claudeLines ++ "\n")
  IO.FS.writeFile (there / "main.jsonl") (claudeLines ++ "\n")
  IO.FS.writeFile (there / "fork.jsonl") (claudeFork ++ "\n")
  let index := dir / "index.json"
  let one ← Claude.scan [dir / "here" / "projects"] index
  let both ← Claude.scan [dir / "here" / "projects", dir / "there" / "projects"] index
  eq "roots: one directory" one.size 1
  eq "roots: both directories" both.size 3
  eq "roots: a copy adds no reply" (Claude.dedupe both).size 4
  eq "roots: a directory that is not there" (← Claude.scan [dir / "here" / "projects", dir / "nowhere"] index).size 1
  -- A mirror: its rows are kept, and say the same as the replies they were made of.
  let zone : Zone := fun _ => 3600
  let today := Day.ofCivil 2026 12 23
  let full := Claude.rows one zone today
  let small := Claude.compact full
  let whole := Summary.ofRows full today
  let kept := Summary.ofRows small today
  check "mirror: fewer rows" (small.length < full.length)
  eq "mirror: same tokens" kept.totalTokens whole.totalTokens
  eq "mirror: same today" kept.todayTokens whole.todayTokens
  eq "mirror: same prompts" kept.totalPrompts whole.totalPrompts
  eq "mirror: same sessions" kept.totalSessions whole.totalSessions
  eq "mirror: same days" (kept.recent.map (·.2)) (whole.recent.map (·.2))
  eq "mirror: same models" (kept.models.map fun (m, t) => (m, t.total)) (whole.models.map fun (m, t) => (m, t.total))
  eq "mirror: rows survive being written" (small.filterMap (Claude.rowOfJson? ∘ Claude.rowJson)).length small.length
  let cache := dir / "cache"
  let mirror := dir / "there" / "projects"
  let first ← Claude.mirrorRows mirror cache {} "s" zone today
  eq "mirror: read" (Summary.ofRows first today).totalTokens
    (Summary.ofRows (Claude.rows (← Claude.scan [mirror] index) zone today) today).totalTokens
  -- Asked again with no file changed, the kept rows answer.
  let again ← Claude.mirrorRows mirror cache {} "s" zone today
  eq "mirror: kept" (Summary.ofRows again today).totalTokens (Summary.ofRows first today).totalTokens
  let own : Std.HashSet String := (∅ : Std.HashSet String).insert "main.jsonl"
  let rest ← Claude.mirrorRows mirror cache own "s" zone today
  check "mirror: a copy of a local transcript is left out"
    ((Summary.ofRows rest today).totalTokens < (Summary.ofRows first today).totalTokens)
  IO.FS.writeFile (mirror / "p" / "fork.jsonl") (claudeFork ++ "\n" ++ claudeLines ++ "\n")
  let grown ← Claude.mirrorRows mirror cache {} "s" zone today
  check "mirror: a file that grew is read again"
    ((Summary.ofRows grown today).totalTokens ≥ (Summary.ofRows first today).totalTokens)
  IO.FS.removeDirAll dir

def claudeLimitTests : TestM Unit := do
  let some answer ← readJson? "test/fixtures/claude-usage.json"
    | check "claude usage fixture is readable" false
  let limits := Claude.limitsOf answer
  eq "claude limit names" (limits.map Limit.name) ["Session", "Weekly", "Fable Weekly"]
  eq "claude limit shares" (limits.map (·.used.bp)) [7060, 790, 250]
  eq "claude limit percent" (limits.map (·.used.percent)) [71, 8, 3]
  eq "claude limit reset" (limits.map (·.resetsAt)) [some 1798082280, some 1798243200, some 1798243200]
  -- A window that is not open is simply absent.
  eq "claude no session" ((Claude.limitsOf (parse! "{\"five_hour\":null,\"seven_day\":{\"utilization\":8.0,\"resets_at\":null}}")).map Limit.name) ["Weekly"]
  eq "claude overshoot is clamped" ((Claude.limitsOf (parse! "{\"five_hour\":{\"utilization\":140}}")).map (·.used.bp)) [10000]
  eq "claude negative is dropped" ((Claude.limitsOf (parse! "{\"five_hour\":{\"utilization\":-1}}")).length) 0
  eq "plan max" (Claude.planLabel "max" "" "default_claude_max_20x") "Max 20x"
  eq "plan profile first" (Claude.planLabel "max" "default_claude_max_5x" "default_claude_max_20x") "Max 5x"
  eq "plan team" (Claude.planLabel "team" "" "default_claude_max_5x") "Team 5x"
  eq "plan pro" (Claude.planLabel "pro" "" "default_claude_ai") "Pro"
  eq "plan unknown" (Claude.planLabel "" "" "") ""
  let l : Limit := { label := "Weekly (7-day)", used := Fraction.clamp 5000, resetsAt := some 100 }
  eq "elapsed window is empty" ((Claude.elapse 200 l).used.bp, (Claude.elapse 200 l).resetsAt) (0, none)
  eq "open window is kept" ((Claude.elapse 50 l).used.bp) 5000

/-- A file that grows is read on from where the last read stopped, and gives what reading it
whole gives. -/
def incrementalTests : TestM Unit := do
  let dir ← IO.FS.createTempDir
  let path := (dir / "t.jsonl").toString
  let lines := claudeLines.splitOn "\n"
  let half := "\n".intercalate (lines.take 4) ++ "\n" ++ (lines[4]!.take 30).toString
  IO.FS.writeFile path half
  let (first, read1) ← Claude.readFile path none
  check "incremental: first read" read1
  eq "incremental: stopped at a line" first.offset ("\n".intercalate (lines.take 4) ++ "\n").toUTF8.size
  let (same, read2) ← Claude.readFile path (some first)
  check "incremental: unchanged is not read" (!read2)
  eq "incremental: unchanged facts" same.replies.size first.replies.size
  IO.FS.writeFile path claudeLines
  let (grown, read3) ← Claude.readFile path (some first)
  let (whole, _) ← Claude.readFile path none
  check "incremental: growth is read" read3
  eq "incremental: same replies" (grown.replies.map (·.key)).toList (whole.replies.map (·.key)).toList
  eq "incremental: same prompts" (grown.prompts.map (·.key)).toList (whole.prompts.map (·.key)).toList
  eq "incremental: same offset" grown.offset whole.offset
  -- Replaced by something else of the same length or more: read from the start.
  IO.FS.writeFile path (claudeFork ++ claudeFork ++ claudeFork ++ claudeFork ++ claudeFork ++ claudeFork)
  let (replaced, _) ← Claude.readFile path (some first)
  eq "incremental: a replaced file is read whole" replaced.replies.size 12
  IO.FS.removeDirAll dir

/-! ## Codex -/

def codexLines : String := "\n".intercalate [
  "{\"timestamp\":\"2026-03-07T01:33:00.000Z\",\"type\":\"session_meta\",\"payload\":{\"id\":\"thread-1\",\"source\":\"cli\",\"model_provider\":\"openai\",\"base_instructions\":{\"text\":\"long\"}}}",
  "{\"timestamp\":\"2026-03-07T01:33:01.000Z\",\"type\":\"session_meta\",\"payload\":{\"id\":\"a-parent-copied-by-a-fork\",\"source\":\"cli\",\"model_provider\":\"ollama\"}}",
  "{\"timestamp\":\"2026-03-07T01:33:30.000Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"hi\",\"images\":[]}}",
  "{\"timestamp\":\"2026-03-07T01:33:31.000Z\",\"type\":\"turn_context\",\"payload\":{\"cwd\":\"/x\",\"model\":\"gpt-5.2-codex\"}}",
  "{\"timestamp\":\"2026-03-07T01:34:00.791Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"token_count\",\"info\":null,\"rate_limits\":{\"primary\":{\"used_percent\":5.0,\"window_minutes\":300,\"resets_at\":1772856232}}}}",
  "{\"timestamp\":\"2026-03-07T01:34:02.162Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"token_count\",\"info\":{\"total_token_usage\":{\"input_tokens\":8191,\"cached_input_tokens\":6656,\"output_tokens\":50,\"reasoning_output_tokens\":0,\"total_tokens\":8241},\"last_token_usage\":{\"input_tokens\":8191,\"cached_input_tokens\":6656,\"output_tokens\":50,\"reasoning_output_tokens\":0,\"total_tokens\":8241}}}}",
  "{\"timestamp\":\"2026-03-07T01:34:02.838Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"token_count\",\"info\":{\"total_token_usage\":{\"input_tokens\":8191,\"cached_input_tokens\":6656,\"output_tokens\":50,\"reasoning_output_tokens\":0,\"total_tokens\":8241},\"last_token_usage\":{\"input_tokens\":8191,\"cached_input_tokens\":6656,\"output_tokens\":50,\"reasoning_output_tokens\":0,\"total_tokens\":8241}}}}",
  "{\"timestamp\":\"2026-03-07T01:34:04.177Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"token_count\",\"info\":{\"total_token_usage\":{\"input_tokens\":17089,\"cached_input_tokens\":14848,\"output_tokens\":103,\"reasoning_output_tokens\":0,\"total_tokens\":17192},\"last_token_usage\":{\"input_tokens\":8898,\"cached_input_tokens\":8192,\"output_tokens\":53,\"reasoning_output_tokens\":0,\"total_tokens\":8951}}}}",
  "{\"timestamp\":\"2026-03-07T01:35:00.000Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"message\":\"never answered\"}}",
  "{\"timestamp\":\"2026-03-07T01:35:01.000Z\",\"type\":\"event_msg\",\"payload\":{\"type\":\"user_message\",\"kind\":\"environment\",\"message\":\"not typed\"}}"]

def codexTests : TestM Unit := do
  let dir ← IO.FS.createTempDir
  let path := (dir / "rollout.jsonl").toString
  IO.FS.writeFile path codexLines
  let f ← Codex.readFile path
  eq "codex provider" f.provider "openai"
  eq "codex session" f.session (some "thread-1")
  eq "codex requests" f.events.size 2
  eq "codex models" (f.events.map (·.model)).toList ["gpt-5.2-codex", "gpt-5.2-codex"]
  eq "codex prompts" f.prompts.size 2
  let today := Day.ofCivil 2026 3 7
  let s := Summary.ofRows (Codex.rows #[(path, f)] (fun _ => 3600)) today
  -- The running total of the thread: 17089 in (14848 of it cached), 103 out.
  eq "codex total" s.totalTokens 17192
  eq "codex buckets" (s.models.map fun (_, t) => (t.input, t.output, t.cacheRead, t.cacheWrite)) [(2241, 103, 14848, 0)]
  eq "codex prompts counted" s.totalPrompts 2
  eq "codex sessions" s.totalSessions 1
  -- Another provider's thread is not this subscription's.
  let other : Codex.FileFacts := { f with provider := "agent-maestro" }
  eq "codex other provider" (Codex.rows #[(path, other)] (fun _ => 0)).length 0
  IO.FS.removeDirAll dir
  eq "codex inclusive split" (let t := Tokens.ofInclusive 100 130 5; (t.input, t.cacheRead, t.total)) (0, 100, 105)
  eq "codex plan" (Codex.planName "prolite") "Pro 100"
  eq "codex plan unknown" (Codex.planName "sci_plus") "sci plus"
  eq "codex labels" ([300, 10080, 90, 0].map Codex.windowLabel) ["5h window", "Weekly (7-day)", "90m window", "Limit"]

def codexServerTests : TestM Unit := do
  let fake ← IO.FS.realPath "test/fixtures/fake-codex"
  let saved ← IO.getEnv "TALLYSTICK_CODEX"
  -- The collector finds its `codex` through the environment of the process; the test runs it
  -- in a child that has the fake one.
  let out ← IO.Process.output
    { cmd := (← IO.appPath).toString, args := #["--ask-codex"], env := #[("TALLYSTICK_CODEX", some fake.toString)] }
  let _ := saved
  eq "codex app-server exchange" out.stdout.trimAscii.toString
    "Session=4200 Weekly=5700 GPT-5.6-Sol Weekly=1200 | Plus"

/-! ## Records and text -/

def recordTests : TestM Unit := do
  let today := Day.ofCivil 2026 12 23
  let rows : List Row :=
    [{ day := some today, session := some "a", model := "claude-opus-5-5", tokens := { input := 5, output := 7 }, prompts := 1 },
     { day := some (today.addDays (-2)), session := some "b", model := "claude-fable-5-2", tokens := { cacheRead := 1000 } }]
  let r : Record :=
    { id := "claude", name := "Claude Code", updatedAt := 1798047000, ready := true, tier := "Max 20x"
      limits := [{ label := "Session (5-hour)", used := Fraction.clamp 7060, resetsAt := some 1798082280 },
                 { label := "Fable Weekly", title := some "Fable Weekly", used := Fraction.clamp 250 }]
      limitsFetchedAt := 1798047000123, summary := Summary.ofRows rows today }
  let text := (toJson r).render
  let some back := (Json.parse text).toOption.bind Record.ofJson?
    | check "record reads back" false
  eq "record round trip" (toJson back).render text
  eq "record week" (back.summary.recent.map (·.2)) [0, 0, 0, 0, 1000, 0, 12]
  eq "record limit" (back.limits.map fun l => (l.name, l.used.bp, l.resetsAt)) [("Session", 7060, some 1798082280), ("Fable Weekly", 250, none)]
  -- A record with only an id is still a record.
  check "record minimal" ((Json.parse "{\"id\":\"x\"}").toOption.bind Record.ofJson?).isSome
  check "record without id" ((Json.parse "{\"name\":\"x\"}").toOption.bind Record.ofJson?).isNone
  eq "model names" (["claude-opus-5-5", "claude-haiku-4-5-20251001", "claude-fable-5-2", "gpt-5.2-codex", "claude"].map Text.modelName)
    ["Opus 5.5", "Haiku 4.5", "Fable 5.2", "gpt-5.2-codex", "claude"]
  eq "meter" (Text.bar (Fraction.clamp 5000) 8) "━━━━────"
  eq "meter full" (Text.bar (Fraction.clamp 99999) 4) "━━━━"

def sysTests : TestM Unit := do
  let hay := "hello\nworld\n".toUTF8
  eq "find byte" (Sys.findByte hay 10 0).toNat 5
  eq "find byte from" (Sys.findByte hay 10 6).toNat 11
  eq "find byte, none" (Sys.findByte hay 0 0).toNat hay.size
  eq "find bytes" (Sys.findBytes hay "world".toUTF8 0 hay.size.toUSize).toNat 6
  eq "find bytes, cut short" (Sys.findBytes hay "world".toUTF8 0 9).toNat 9
  let dir ← IO.FS.createTempDir
  let path := (dir / "f").toString
  IO.FS.writeFile path "0123456789"
  eq "read range" (String.fromUTF8! (← Sys.readRange path 3 4)) "3456"
  eq "read range past the end" (← Sys.readRange path 8 100).size 2
  eq "read range beyond" (← Sys.readRange path 50 100).size 0
  eq "file size" (← Sys.fileId path).size 10
  IO.FS.removeDirAll dir

/-! ## What the panel says -/
instance : ToString Pace where
  toString p := s!"{p.projected}/{p.runsOutIn}"


def viewTests : TestM Unit := do
  eq "grouped small" (grouped 999) "999"
  eq "grouped thousand" (grouped 1000) "1,000"
  eq "grouped large" (grouped 1636204118) "1,636,204,118"
  eq "grouped zero" (grouped 0) "0"
  eq "counted one" (counted 1 "prompt") "1 prompt"
  eq "counted many" (counted 1846 "prompt") "1,846 prompts"
  let utc : Zone := fun _ => 0
  let berlin : Zone := fun _ => 3600
  -- 2026-12-26T00:00:00Z is a Saturday.
  let reset : Moment := (Moment.ofIso? "2026-12-26T00:00:00Z").getD 0
  eq "clock utc" (clock reset utc) "Sat 26 Dec, 00:00"
  eq "clock east of it" (clock reset berlin) "Sat 26 Dec, 01:00"
  eq "clock the evening before" (clock (reset - 60) utc) "Fri 25 Dec, 23:59"
  -- Severity turns at 75 and 90.
  eq "severity below" (Fraction.clamp 7499).severity.name "ok"
  eq "severity warning" (Fraction.clamp 7500).severity.name "warning"
  eq "severity still warning" (Fraction.clamp 8999).severity.name "warning"
  eq "severity critical" (Fraction.clamp 9000).severity.name "critical"
  -- Pace: half a week gone, 30% used, heads for 60%.
  let week := 7 * 86400
  eq "pace on track" (pace (Fraction.clamp 3000) week (week / 2)) (some { projected := 6000 })
  -- Half gone and 80% used: the rest lasts an eighth of the window.
  eq "pace runs out" (pace (Fraction.clamp 8000) week (week / 2))
    (some { projected := 16000, runsOutIn := some (week / 8) })
  eq "pace too early" (pace (Fraction.clamp 500) week (week - 3600)) none
  eq "pace unused" (pace Fraction.none week (week / 2)) none
  eq "pace overdue" (pace (Fraction.clamp 3000) week (-5)) none
  eq "pace longer than its window" (pace (Fraction.clamp 3000) week (week + 5)) none
  -- The demo records, as the panel words them.
  let now : Moment := reset - 2 * 86400 - 5 * 3600
  let claude := Demo.claude now (Day.ofEpoch now)
  let v := View.of claude now utc
  eq "view limits" (v.limits.map (·.name)) ["Session", "Weekly", "Fable Weekly"]
  eq "view percent" (v.limits.map (·.percent)) ["42%", "61%", "79%"]
  eq "view severity" (v.limits.map (·.severity.name)) ["ok", "ok", "warning"]
  eq "view detail" ((v.limits.map (·.detail))[1]!) "resets in 2d 5h · on pace for 89%"
  eq "view runs out" ((v.limits.map (·.detail))[2]!) "resets in 2d 5h · runs out in 1d 6h"
  eq "view days" v.days.length 7
  eq "view marks today" (v.days.map (·.marked)) [false, false, false, false, false, false, true]
  eq "view tallest day" ((v.days.map (·.share.bp)).foldl max 0) 10000
  eq "view empty day" ((v.days.map (·.amount))[3]!) ""
  eq "view models" (v.models.map (·.name)) ["Fable 5.2", "Opus 5.6", "Sonnet 5.6", "Haiku 5.5"]
  eq "view totals" v.totals "2.9B tokens · 1,846 prompts · 212 sessions · 58 days"
  eq "view updated" v.updated "updated just now"
  eq "view overall severity" v.severity.name "warning"
  -- More models than rows: the rest share one.
  let many := (List.range 8).map fun i => (s!"m{i}", ({ input := 100 * (8 - i) } : Tokens))
  let bars := View.modelBars many
  eq "model rows" bars.length (View.modelRows + 1)
  eq "model rest" (bars.getLast?.map (·.name)) (some "3 more")
  eq "model rest amount" (bars.getLast?.map (·.amount)) (some "600")
  -- Waybar reads one object; it has to survive our own parser.
  let bar := Waybar.render claude now utc
  let back := parse! bar.render
  eq "waybar text" (back.strAt? ["text"]) (some "5h 42% · 7d 61%")
  eq "waybar percentage" (back.natAt? ["percentage"]) (some 79)
  eq "waybar alt" (back.strAt? ["alt"]) (some "warning")
  eq "waybar classes" ((back.get? "class").map (·.render)) (some "[\"claude\",\"warning\"]")
  check "waybar tooltip names the limits" (contains ((back.strAt? ["tooltip"]).getD "") "Fable Weekly: 79%")
  let out := Demo.signedOut now (Day.ofEpoch now)
  eq "waybar without limits" (Waybar.text out) "–"
  eq "waybar stale class" (((parse! (Waybar.render out now utc).render).get? "class").map (·.render))
    (some "[\"opencode\",\"ok\",\"stale\"]")
  eq "notice" (View.of out now utc).notice (some ("Waiting for auth", "Sign in to show your limits."))
  -- A demo record written and read back says the same.
  let again := (Record.ofJson? (parse! (toJson claude).render)).map (View.of · now utc)
  eq "demo round trip" (again.map (·.totals)) (some v.totals)
  eq "demo round trip limits" (again.map (·.limits.map (·.detail))) (some (v.limits.map (·.detail)))

def main (args : List String) : IO UInt32 := do
  if args == ["--ask-codex"] then
    match ← Codex.askLimits with
    | .ok result =>
      let limits := Codex.limitsOf result
      IO.println (" ".intercalate (limits.map fun l => s!"{l.name}={l.used.bp}") ++ s!" | {Codex.planOf result}")
    | .error e => IO.println s!"error: {e}"
    return 0
  let tests : TestM Unit := do
    jsonTests; timeTests; sysTests; claudeTests; rootsTests; claudeLimitTests; incrementalTests; codexTests
    codexServerTests; recordTests; viewTests
  let (_, tally) ← tests.run {}
  for f in tally.failed do IO.eprintln s!"FAIL {f}"
  IO.println s!"{tally.passed} passed, {tally.failed.size} failed"
  return if tally.failed.isEmpty then 0 else 1
