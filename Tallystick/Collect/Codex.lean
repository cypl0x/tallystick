/-
The Codex collector: the local history from Codex's rollout files, and the limits as Codex's
own app-server reports them.

A rollout is a file of JSON lines under `~/.codex/sessions`, one a thread. Each request leaves
a `token_count` event carrying what that request used and the thread's running total; quota
updates repeat the event, and only an unchanged running total tells a repeat from a second
request that happened to cost the same.

Unlike the collector this follows, the whole history is read, not the last thirty days.
-/
import Tallystick.Collect.Env
import Tallystick.Core.Record

namespace Tallystick.Collect.Codex

open System (FilePath)

/-- Tokens one request used. -/
structure Event where
  time : Moment
  model : String
  tokens : Tokens
  deriving Inhabited

/-- A prompt a person typed, and the model that answered it. -/
structure Typed where
  time : Moment
  model : String
  deriving Inhabited

/-- What one rollout holds. -/
structure FileFacts where
  id : Sys.FileId := default
  /-- Who served the thread: `openai` or nothing for Codex's own backend. -/
  provider : String := ""
  /-- The session the thread counts under; none for a thread no person started. -/
  session : Option String := none
  events : Array Event := #[]
  prompts : Array Typed := #[]
  deriving Inhabited

def lineShape : Shape :=
  let s := Shape.all
  let model := Shape.only [("model", s), ("collaboration_mode", .only [("settings", .only [("model", s)])])]
  let payload : List (String × Shape) :=
    [("type", s), ("kind", s), ("id", s), ("session_id", s), ("parent_thread_id", s), ("source", s),
     ("model_provider", s), ("model", s), ("model_slug", s), ("response_id", s), ("usage", s),
     ("thread_token_usage", s), ("item", .only [("type", s)]), ("thread_settings", model),
     ("info", .only [("total_token_usage", s), ("last_token_usage", s)])]
  -- A `token_count` of old versions sits one level deeper, inside a `response_item`.
  .only [("type", s), ("timestamp", s), ("payload", .only (payload ++ [("payload", .only payload)]))]

def count (usage : Json) (key : String) : Nat :=
  match (usage.get? key).bind (·.scaled? 0) with
  | some n => if 0 ≤ n && n < 1000000000000000 then n.toNat else 0
  | none => 0

/-- Codex reports input including what the cache served, and output including reasoning. -/
def tokensOf (usage : Json) : Tokens :=
  Tokens.ofInclusive (count usage "input_tokens") (count usage "cached_input_tokens")
    (count usage "output_tokens") (count usage "cache_write_input_tokens")

/-- A thread a person started, rather than one Codex started for itself: a subagent, a review,
a consolidation of memories. -/
def typedThread (head : Json) : Bool :=
  match head.get? "source" with
  | some (src@(.obj _)) => (src.get? "subagent").isNone && (src.get? "internal").isNone
  | _ => true

def sessionOf (head : Json) (typed : Bool) (path : String) : Option String :=
  let thread := head.strAt? ["id"]
  if typed then some (thread.getD path)
  else
    [head.strAt? ["session_id"], head.strAt? ["parent_thread_id"]].findSome? fun starter =>
      match starter with
      | some s => if s != "" && some s != thread then some s else none
      | none => none

structure State where
  facts : FileFacts
  seenMeta : Bool := false
  typed : Bool := true
  model : String := "local"
  previousTotal : String := ""
  seenRecords : Bool := false
  seenResponses : List String := []
  /-- Prompts typed since the last request, waiting for the model that answers them. -/
  pending : Array Moment := #[]

def flush (st : State) : State :=
  { st with
    facts := { st.facts with prompts := st.facts.prompts ++ st.pending.map fun t => { time := t, model := st.model } }
    pending := #[] }

def book (st : State) (time : Moment) (tokens : Tokens) : State :=
  flush { st with facts := { st.facts with events := st.facts.events.push { time, model := st.model, tokens } } }

def addLine (path : String) (mtime : Moment) (line : Json) (st : State) : State := Id.run do
  let type := (line.strAt? ["type"]).getD ""
  let payload := (line.get? "payload").getD .null
  let time : Option Moment :=
    match line.get? "timestamp" with
    | none => some mtime
    | some t => t.str?.bind Moment.ofIso?
  let mut st := st
  if type == "session_meta" then
    -- Only the first one is the thread's own: a fork copies its parent's after it.
    if st.seenMeta then return st
    let typed := typedThread payload
    let provider := ((payload.strAt? ["model_provider"]).getD "").trimAscii.toString.toLower
    return { st with
      seenMeta := true, typed := typed, model := "codex",
      facts := { st.facts with provider, session := sessionOf payload typed path } }
  let relevant := type == "turn_context" || type == "token_usage_record" || type == "event_msg"
    || type == "response_item"
  if !relevant then return st
  if !st.seenMeta then
    -- A rollout from before threads described themselves.
    let legacy : FileFacts := { st.facts with provider := "", session := some path }
    st := { st with seenMeta := true, typed := true, model := "codex", facts := legacy }
  if type == "turn_context" then
    match (payload.strAt? ["model"] <|> payload.strAt? ["model_slug"]) with
    | some m => return if m == "" then st else { st with model := m }
    | none => return st
  if type == "token_usage_record" then
    st := { st with seenRecords := true }
    let running := (payload.get? "thread_token_usage").getD .null
    let key := s!"{(payload.strAt? ["response_id"]).getD ""}|{running.render}"
    if st.seenResponses.contains key then return st
    st := { st with seenResponses := key :: st.seenResponses }
    let tokens := tokensOf ((payload.get? "usage").getD .null)
    let some time := time | return st
    return if tokens.total == 0 then st else book st time tokens
  let inner := if type == "response_item" then (payload.get? "payload").getD payload else payload
  let kind := (inner.strAt? ["type"]).getD ""
  if type == "event_msg" && kind == "thread_settings_applied" then
    let settings := (inner.get? "thread_settings").getD .null
    match (settings.strAt? ["model"] <|> settings.strAt? ["collaboration_mode", "settings", "model"]) with
    | some m => return if m == "" then st else { st with model := m }
    | none => return st
  let prompt := type == "event_msg" &&
    ((kind == "user_message" && (match inner.get? "kind" with
        | none | some .null => true
        | some k => k.str? == some "plain"))
     || (kind == "item_completed" && inner.strAt? ["item", "type"] == some "UserMessage"))
  if prompt then
    match time with
    | some t => return if st.typed then { st with pending := st.pending.push t } else st
    | none => return st
  if kind == "token_count" && !st.seenRecords then
    let info := (inner.get? "info").getD .null
    let tokens := tokensOf ((info.get? "last_token_usage").getD .null)
    if tokens.total == 0 then return st
    match info.get? "total_token_usage" with
    | some (total@(.obj fields)) =>
      if !fields.isEmpty then
        let text := total.render
        if text == st.previousTotal then return st
        st := { st with previousTotal := text }
    | _ => pure ()
    let some time := time | return st
    return book st time tokens
  return st

def readFile (path : String) : IO FileFacts := do
  let id ← Sys.fileId path
  let bytes ← Sys.readRange path 0 id.size
  let mtime : Moment := (id.mtimeNs / 1000000000).toNat
  let mut st : State := { facts := { id } }
  let mut i := 0
  while i < bytes.size do
    let j := (Sys.findByte bytes 10 i.toUSize).toNat
    -- The last line counts also without its newline.
    if j > i then
      match Json.parseBytes bytes lineShape i j with
      | .ok line => st := addLine path mtime line st
      | .error _ => pure ()
    i := j + 1
  -- A prompt nothing answered still counts once.
  return (flush st).facts

/-! ## The index -/

def indexVersion : Nat := 1

def tokensJson (t : Tokens) : Array Json :=
  #[toJson t.input, toJson t.output, toJson t.cacheRead, toJson t.cacheWrite]

def factsJson (f : FileFacts) : Json := Json.mkObj
  [("size", toJson f.id.size.toNat), ("mtimeNs", toJson f.id.mtimeNs.toNat),
   ("dev", toJson f.id.dev.toNat), ("ino", toJson f.id.ino.toNat),
   ("provider", toJson f.provider), ("session", toJson f.session),
   ("events", .arr (f.events.map fun e => .arr (#[toJson e.time, .str e.model] ++ tokensJson e.tokens))),
   ("prompts", .arr (f.prompts.map fun p => .arr #[toJson p.time, .str p.model]))]

def factsOfJson? (j : Json) : Option FileFacts := do
  let u (key : String) : Option UInt64 := (j.natAt? [key]).map (·.toUInt64)
  let events ← (← j.get? "events").arr?
  let prompts ← (← j.get? "prompts").arr?
  some
    { id := { size := ← u "size", mtimeNs := ← u "mtimeNs", dev := ← u "dev", ino := ← u "ino" }
      provider := ← j.strAt? ["provider"], session := j.strAt? ["session"]
      events := events.filterMap fun e => do
        let #[time, model, i, o, cr, cw] ← e.arr? | none
        some { time := ← time.int?, model := ← model.str?
               tokens := { input := ← i.nat?, output := ← o.nat?, cacheRead := ← cr.nat?, cacheWrite := ← cw.nat? } }
      prompts := prompts.filterMap fun p => do
        let #[time, model] ← p.arr? | none
        some { time := ← time.int?, model := ← model.str? } }

partial def rollouts (dir : FilePath) : IO (Array String) := do
  let mut out := #[]
  let entries ← try dir.readDir catch _ => pure #[]
  for e in entries do
    if ← e.path.isDir then out := out ++ (← rollouts e.path)
    else if e.path.extension == some "jsonl" then out := out.push e.path.toString
  return out.qsort (· < ·)

/-- The facts of every rollout below `sessions`, through the index at `indexPath`: a rollout
that has not changed is not read again. -/
def scan (sessions : List FilePath) (indexPath : FilePath) : IO (Array (String × FileFacts)) := do
  let kept : Std.HashMap String FileFacts ← do
    match ← readJson? indexPath with
    | some j =>
      if j.natAt? ["version"] != some indexVersion then pure {}
      else match j.get? "files" with
        | some (.obj files) =>
          pure <| files.foldl (init := {}) fun idx (file, facts) =>
            match factsOfJson? facts with
            | some f => idx.insert file f
            | none => idx
        | _ => pure {}
    | none => pure {}
  let mut files := #[]
  for dir in sessions do files := files ++ (← rollouts dir)
  let mut out := #[]
  let mut changed := files.size != kept.size
  for file in files do
    try
      let id ← Sys.fileId file
      match kept[file]? with
      | some f =>
        if f.id == id then out := out.push (file, f)
        else
          out := out.push (file, ← readFile file)
          changed := true
      | none =>
        out := out.push (file, ← readFile file)
        changed := true
    catch _ => changed := true
  if changed then
    try
      writeAtomic indexPath <| Json.render <| Json.mkObj
        [("version", toJson indexVersion), ("files", .obj (out.map fun (p, f) => (p, factsJson f)))]
    catch _ => pure ()
  return out

/-- Only threads Codex's own backend served are this subscription's. A thread sent to Ollama,
LM Studio or a provider of one's own is billed there, if anywhere. -/
def ours (provider : String) : Bool := provider == "" || provider == "openai"

def rows (files : Array (String × FileFacts)) (zone : Zone) : List Row := Id.run do
  let dayOf (m : Moment) : Day := Day.ofEpoch m (zone m)
  let mut out : Array Row := #[]
  for (_, f) in files do
    if ours f.provider then
      for e in f.events do
        out := out.push { day := some (dayOf e.time), session := f.session, model := e.model, tokens := e.tokens }
      for p in f.prompts do
        out := out.push { day := some (dayOf p.time), session := f.session, model := p.model, prompts := 1 }
  return out.toList

/-! ## The limits, from the app-server's answer -/

/-- The plan as OpenAI sells it. A name not in the table is shown as it is. -/
def planName (plan : String) : String :=
  let names := [("free", "Free"), ("go", "Go"), ("plus", "Plus"), ("pro", "Pro 200"),
    ("prolite", "Pro 100"), ("promax", "Pro 500"), ("team", "Business"),
    ("self_serve_business_usage_based", "Business"), ("self_serve_business_prolite", "Business Premium"),
    ("business", "Enterprise"), ("enterprise_cbp_automation", "Enterprise (Automation)"),
    ("enterprise_cbp_usage_based", "Enterprise"), ("ent26", "Enterprise"), ("enterprise", "Enterprise"),
    ("edu", "Edu"), ("edu_plus", "Edu Plus"), ("edu_pro", "Edu Pro")]
  (names.lookup plan).getD (plan.replace "_" " ")

def windowLabel (minutes : Nat) : String :=
  if minutes == 10080 then "Weekly (7-day)"
  else if minutes > 0 && minutes % 60 == 0 then s!"{minutes / 60}h window"
  else if minutes > 0 then s!"{minutes}m window"
  else "Limit"

def windowTitle (minutes : Nat) : String :=
  if minutes ≥ 28 * 24 * 60 then "Monthly"
  else if minutes ≥ 24 * 60 then "Weekly"
  else if minutes > 0 then "Session"
  else ""

/-- Every metered bucket of an answer, the subscription's general one first. An answer names
them either one by one or, from older app-servers, as a single view; never both are counted. -/
def buckets (result : Json) : List (String × Json) :=
  match result.get? "rateLimitsByLimitId" with
  | some (.obj entries) =>
    let entries := entries.toList.filter fun (_, v) => match v with | .obj _ => true | _ => false
    if entries.isEmpty then legacy
    else entries.filter (·.1 == "codex") ++ entries.filter (·.1 != "codex")
  | _ => legacy
where
  legacy := match result.get? "rateLimits" with
    | some (b@(.obj _)) => [("codex", b)]
    | _ => []

def limitsOf (result : Json) : List Limit := Id.run do
  let bs := buckets result
  let mut out : Array Limit := #[]
  for (id, bucket) in bs do
    let limitName := (bucket.strAt? ["limitName"]).getD ""
    let general := id == "codex" || (bs.length == 1 && limitName == "")
    let name := (if limitName == "" then id else limitName).trimAscii.toString
    for key in ["primary", "secondary"] do
      let some (window@(.obj _)) := bucket.get? key | continue
      let some bp := (window.get? "usedPercent").bind (·.scaled? 2) | continue
      let minutes := (window.natAt? ["windowDurationMins"]).getD 0
      let resets := (window.get? "resetsAt").bind Json.int? |>.bind fun t => if t > 0 then some t else none
      let title :=
        if general then none
        else some (if windowTitle minutes == "" then name else s!"{name} {windowTitle minutes}")
      out := out.push { label := windowLabel minutes, title, used := Fraction.clamp bp, resetsAt := resets }
  return out.toList

def planOf (result : Json) : String :=
  let fromBuckets := (buckets result).findSome? fun (_, b) =>
    (b.strAt? ["planType"]).bind fun p => if p == "" then none else some p
  planName ((fromBuckets <|> result.strAt? ["rateLimits", "planType"]).getD "")

/-! ## Asking the app-server -/

def codexHome : IO FilePath := do
  match (← IO.getEnv "CODEX_HOME") with
  | some d => if d != "" then return d else return (← home) / ".codex"
  | none => return (← home) / ".codex"

/-- One line of JSON to the app-server. -/
def send (stdin : IO.FS.Handle) (message : Json) : IO Unit := do
  stdin.putStr (message.render ++ "\n")
  stdin.flush

/-- The reply to request `id`. The app-server writes notifications in between; they are
passed over. -/
partial def reply (stdout : IO.FS.Handle) (id : Nat) : IO Json := do
  let line ← stdout.getLine
  if line == "" then throw (IO.userError "Codex's app-server closed before it answered")
  match Json.parse line with
  | .ok j => if j.natAt? ["id"] == some id then return j else reply stdout id
  | .error _ => reply stdout id

/-- The account's rate limits, as `codex app-server` answers `account/rateLimits/read`: the
result, or the server's error message. -/
def askLimits (timeoutMs : Nat := 16000) : IO (Except String Json) := do
  let codex := (← IO.getEnv "TALLYSTICK_CODEX").getD "codex"
  let child ← try
      IO.Process.spawn
        { cmd := codex, args := #["-s", "read-only", "-a", "on-request", "app-server"]
          stdin := .piped, stdout := .piped, stderr := .null }
    catch _ => return .error "codex not found in PATH"
  let (stdin, child) ← child.takeStdin
  let exchange : IO Json := do
    send stdin (Json.mkObj [("id", toJson 1), ("method", toJson "initialize"),
      ("params", Json.mkObj [("clientInfo", Json.mkObj [("name", toJson "tallystick"), ("version", toJson "1")])])])
    let _ ← reply child.stdout 1
    send stdin (Json.mkObj [("method", toJson "initialized"), ("params", Json.mkObj [])])
    send stdin (Json.mkObj [("id", toJson 2), ("method", toJson "account/rateLimits/read"), ("params", Json.mkObj [])])
    reply child.stdout 2
  let task ← IO.asTask exchange
  -- Reading a pipe cannot be given a deadline, so the deadline is kept here: a server that
  -- stays silent is stopped, which ends the read.
  let start ← IO.monoMsNow
  while !(← IO.hasFinished task) && (← IO.monoMsNow) - start < timeoutMs do
    IO.sleep 20
  let timedOut := !(← IO.hasFinished task)
  try child.kill catch _ => pure ()
  let _ ← try child.wait catch _ => pure 0
  if timedOut then return .error "Codex's app-server did not answer"
  match task.get with
  | .error e => return .error (toString e)
  | .ok message =>
    match message.get? "result" with
    | some (r@(.obj _)) => return .ok r
    | _ => return .error ((message.strAt? ["error", "message"]).getD "Codex's app-server answered without a result")

structure LimitsView where
  limits : List Limit := []
  tier : String := ""
  fetchedAt : Nat := 0
  stale : Bool := false
  status : String := Status.healthy
  help : String := ""

def keptPath : IO FilePath := return (← cacheDir) / "codex-limits.json"

/-- A saved answer this recent stands in for asking again. -/
def reuseSeconds : Nat := 60

/-- How Codex is signed in: not at all, with an API key (which has no plan limits), or with an
account, as far as the files say. A credential kept in the system keyring cannot be seen
here, and counts as possibly signed in. -/
inductive SignIn where
  | none
  | apiKey
  | account

def signIn (dir : FilePath) : IO SignIn := do
  if ((← IO.getEnv "CODEX_ACCESS_TOKEN").getD "") != "" then return .account
  let config ← try IO.FS.readFile (dir / "config.toml") catch _ => pure ""
  let keyring := (config.splitOn "\n").any fun line =>
    beginsWith line "cli_auth_credentials_store" (skipSpace := true) && !contains line "\"file\""
  if keyring then return .account
  let s := Shape.all
  match ← readJson? (dir / "auth.json") (.only [("auth_mode", s), ("OPENAI_API_KEY", .only [])]) with
  | none => return .none
  | some auth =>
    match auth.strAt? ["auth_mode"] with
    | some mode => return if mode == "apikey" then .apiKey else .account
    | none => return if ((auth.strAt? ["OPENAI_API_KEY"]).getD "") != "" then .apiKey else .account

def limits (force : Bool) : IO LimitsView := do
  let nowMs ← nowMs
  let now : Moment := nowMs / 1000
  let keptJson ← readJson? (← keptPath)
  let keptLimits := (((keptJson.bind (·.get? "limits")).bind Json.arr?).getD #[]).toList.filterMap Limit.ofJson?
    |>.map fun l => match l.resetsAt with
      | some t => if t ≤ now then { l with used := Fraction.none, resetsAt := none } else l
      | none => l
  let keptAt := ((keptJson.bind (·.natAt? ["fetchedAtMs"])).getD 0)
  let keptTier := ((keptJson.bind (·.strAt? ["tierLabel"])).getD "")
  let keep (status help : String) (live : Bool := false) : LimitsView :=
    { limits := keptLimits, tier := keptTier, fetchedAt := if keptLimits.isEmpty then 0 else keptAt
      stale := !live && !keptLimits.isEmpty, status, help }
  match ← signIn (← codexHome) with
  | .none => return keep Status.waitingForAuth "Run `codex login` to show your limits."
  | .apiKey => return { help := "Signed in with an API key, which has no plan limits." }
  | .account =>
    if !force && !keptLimits.isEmpty && keptAt ≤ nowMs && (nowMs - keptAt) / 1000 < reuseSeconds then
      return keep "" "" (live := true)
    match ← askLimits with
    | .ok result =>
      let fresh := limitsOf result
      if fresh.isEmpty then
        return keep (if keptLimits.isEmpty then "Codex limits unavailable" else "")
          "Codex's app-server answered without its rate limits."
      let tier := planOf result
      try
        writeAtomic (← keptPath) <| Json.render <| Json.mkObj
          [("fetchedAtMs", toJson nowMs), ("tierLabel", toJson tier), ("limits", toJson fresh)]
      catch _ => pure ()
      return { limits := fresh, tier, fetchedAt := nowMs }
    | .error why =>
      if contains why.toLower "auth" then
        return keep Status.waitingForAuth "Run `codex login` to show your limits."
      return keep (if keptLimits.isEmpty then "Codex limits unavailable" else "") why

def collect (force : Bool := false) : IO Record := do
  let dir ← codexHome
  let zone ← localZone
  let now ← now
  let today := Day.ofEpoch now (zone now)
  let files ← scan ((dir / "sessions") :: (← moreDirs "codexDirs" "TALLYSTICK_CODEX_DIRS")) ((← cacheDir) / "codex-index.json")
  let summary := Summary.ofRows (rows files zone) today
  let view ← limits force
  return {
    id := "codex", name := "Codex", updatedAt := now
    ready := summary.totalSessions > 0 || !view.limits.isEmpty
    tier := view.tier, status := view.status, help := view.help, limits := view.limits
    limitsStale := view.stale, limitsFetchedAt := view.fetchedAt, summary }

end Tallystick.Collect.Codex
