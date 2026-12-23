/-
The Claude Code collector: the local history from the transcripts, and the limits as
Anthropic's own usage endpoint reports them, the numbers `/usage` shows inside Claude Code.

The collector only ever reads Claude Code's files. It never renews a token: that is Claude
Code's to do, under its own lock.
-/
import Tallystick.Collect.ClaudeScan
import Tallystick.Collect.Http
import Tallystick.Core.Record

namespace Tallystick.Collect.Claude

open System (FilePath)

def usageEndpoint := "https://api.anthropic.com/api/oauth/usage"

/-- A saved answer this recent stands in for asking again. -/
def reuseSeconds : Nat := 60
/-- After the endpoint refused for asking too often, numbers this recent still describe the
account; only older ones are shown as stale. -/
def currentEnoughSeconds : Nat := 900
/-- How long to leave the endpoint alone after it refused, when it did not say. -/
def defaultBackoffSeconds : Nat := 300

/-- Where Claude Code keeps its files. -/
def configDir : IO FilePath := do
  match (← IO.getEnv "CLAUDE_CONFIG_DIR") with
  | some d => if d != "" then return d else return (← home) / ".claude"
  | none => return (← home) / ".claude"

/-! ## The limits, from the endpoint's answer -/

/-- A percentage between 0 and 100 as a share. The endpoint's numbers are percentages also
when they look like fractions: 0.6 is 0.6%. A precise value is preferred to a rounded one. -/
def share? (j : Json) (precise rounded : String) : Option Fraction := do
  let v ← (match j.get? precise with
    | some (n@(.num ..)) => some n
    | _ => match j.get? rounded with
      | some (n@(.num ..)) => some n
      | _ => none)
  let bp ← v.scaled? 2
  if bp < 0 then none else some (Fraction.clamp bp)

def resets? (j : Json) : Option Moment := (j.strAt? ["resets_at"]).bind Moment.ofIso?

/-- The window a scoped limit runs over, from the endpoint's name for its kind. -/
def windowOfKind (kind : String) : String :=
  let k := kind.toLower
  if contains k "month" then "Monthly"
  else if contains k "week" || contains k "day" then "Weekly"
  else if contains k "hour" || contains k "session" then "Session"
  else ""

/-- The limit rows of an answer: the session window, the weekly window, then the limits that
apply to one model, in the answer's order. A window that is not open is simply not there. -/
def limitsOf (answer : Json) : List Limit := Id.run do
  let mut out : Array Limit := #[]
  for (key, label) in [("five_hour", "Session (5-hour)"), ("seven_day", "Weekly (7-day)")] do
    if let some (bucket@(.obj _)) := answer.get? key then
      if let some used := share? bucket "utilization_precise" "utilization" then
        out := out.push { label, used, resetsAt := resets? bucket }
  let mut seen : List (String × String) := []
  for entry in ((answer.get? "limits").bind Json.arr?).getD #[] do
    let some (model@(.obj _)) := entry.at? ["scope", "model"] | continue
    let name := ((model.strAt? ["display_name"] <|> model.strAt? ["id"]).getD "").trimAscii.toString
    let kind := (entry.strAt? ["kind"]).getD ""
    if name == "" || seen.contains (name, kind) then continue
    let some used := share? entry "percent_precise" "percent" | continue
    seen := (name, kind) :: seen
    let window := windowOfKind kind
    let title := if window == "" then name else s!"{name} {window}"
    out := out.push { label := title, title := some title, used, resetsAt := resets? entry }
  return out.toList

/-! ## The plan -/

/-- The multiplier in a rate-limit tier such as `default_claude_max_20x`: `20x`. -/
def tierMultiplier? (tier : String) : Option String := Id.run do
  let b := tier.toLower.toUTF8
  let pre := "max_".toUTF8
  let mut i := 0
  while i + pre.size < b.size do
    if Sys.matchesAt b pre i then
      let mut j := i + pre.size
      while j < b.size && 48 ≤ b[j]! && b[j]! ≤ 57 do j := j + 1
      if j > i + pre.size && j < b.size && b[j]! == 120 then
        return String.fromUTF8? (b.extract (i + pre.size) (j + 1))
    i := i + 1
  return none

/-- The plan as Anthropic names it: the subscription, and the multiplier of a Max tier.
`max` with `default_claude_max_20x` is `Max 20x`. Nothing known gives nothing: never a guess. -/
def planLabel (subscription profileTier loginTier : String) : String :=
  let plan := if subscription == "" then "" else subscription.capitalize
  match (tierMultiplier? profileTier <|> tierMultiplier? loginTier) with
  | some x => (if plan == "" then "Max" else plan) ++ " " ++ x
  | none => plan

/-! ## The sign-in -/

structure Login where
  token : String := ""
  /-- Milliseconds since 1970; 0 when unknown. -/
  expiresAt : Nat := 0
  refreshExpiresAt : Nat := 0
  subscription : String := ""
  tier : String := ""
  deriving Inhabited

/-- Claude Code's sign-in. Only these fields are ever built in memory; nothing is logged. -/
def readLogin (dir : FilePath) : IO Login := do
  let s := Shape.all
  let shape := Shape.only [("claudeAiOauth", .only
    [("accessToken", s), ("expiresAt", s), ("refreshTokenExpiresAt", s), ("subscriptionType", s),
     ("rateLimitTier", s)])]
  let some j ← readJson? (dir / ".credentials.json") shape | return {}
  let o := (j.get? "claudeAiOauth").getD .null
  return {
    token := (o.strAt? ["accessToken"]).getD ""
    expiresAt := (o.natAt? ["expiresAt"]).getD 0
    refreshExpiresAt := (o.natAt? ["refreshTokenExpiresAt"]).getD 0
    subscription := (o.strAt? ["subscriptionType"]).getD ""
    tier := (o.strAt? ["rateLimitTier"]).getD "" }

/-- The rate-limit tier of the profile, which is restamped after an upgrade when the
credentials are not. -/
def profileTier (dir : FilePath) : IO String := do
  let s := Shape.all
  let shape := Shape.only [("oauthAccount", .only
    [("userRateLimitTier", s), ("organizationRateLimitTier", s)])]
  let inDir := dir / ".config.json"
  -- The default directory keeps its profile beside it, as `~/.claude.json`; any other, inside.
  let isDefault := dir == (← home) / ".claude"
  let path ←
    if ← inDir.pathExists then pure inDir
    else if isDefault then pure ((← home) / ".claude.json")
    else pure (dir / ".claude.json")
  let some j ← readJson? path shape | return ""
  let tier (key : String) := (j.strAt? ["oauthAccount", key]).getD ""
  return if tier "userRateLimitTier" != "" then tier "userRateLimitTier"
    else tier "organizationRateLimitTier"

/-! ## The last good answer -/

structure Kept where
  limits : List Limit := []
  /-- When they were measured, in milliseconds since 1970. -/
  fetchedAt : Nat := 0
  /-- The endpoint is left alone until then. -/
  notBefore : Nat := 0
  deriving Inhabited

def keptPath : IO FilePath := return (← cacheDir) / "claude-limits.json"

def loadKept : IO Kept := do
  let some j ← readJson? (← keptPath) | return {}
  return {
    limits := (((j.get? "limits").bind Json.arr?).getD #[]).toList.filterMap Limit.ofJson?
    fetchedAt := (j.natAt? ["fetchedAtMs"]).getD 0
    notBefore := (j.natAt? ["notBeforeMs"]).getD 0 }

def saveKept (k : Kept) : IO Unit := do
  writeAtomic (← keptPath) <| Json.render <| Json.mkObj
    [("fetchedAtMs", toJson k.fetchedAt), ("notBeforeMs", toJson k.notBefore),
     ("limits", toJson k.limits)]

/-- A window that has started over since it was measured is empty, not gone. -/
def elapse (now : Moment) (l : Limit) : Limit :=
  match l.resetsAt with
  | some t => if t ≤ now then { l with used := Fraction.none, resetsAt := none } else l
  | none => l

/-- What the limits are, and how much to trust them. -/
structure LimitsView where
  limits : List Limit := []
  fetchedAt : Nat := 0
  stale : Bool := false
  status : String := Status.healthy
  help : String := ""
  retryAdvised : Bool := false

/-- The limits: a saved answer when it is recent enough, else a fresh one, else the last good
one with the reason it is not current. -/
def limits (login : Login) (force : Bool) : IO LimitsView := do
  let nowMs ← nowMs
  let now : Moment := nowMs / 1000
  let kept ← loadKept
  let keptLimits := kept.limits.map (elapse now)
  let age := if nowMs ≥ kept.fetchedAt then (nowMs - kept.fetchedAt) / 1000 else 0
  let keep (status help : String) (live : Bool := false) (retry : Bool := false) : LimitsView :=
    { limits := keptLimits, fetchedAt := if keptLimits.isEmpty then 0 else kept.fetchedAt
      stale := !live && !keptLimits.isEmpty, status, help, retryAdvised := retry }
  if login.token == "" then
    return keep Status.waitingForAuth "Run `claude auth login` to show your limits."
  if login.expiresAt > 0 && login.expiresAt ≤ nowMs then
    -- Claude Code renews an access token the next time it runs. Only when the sign-in itself
    -- is known to have lapsed does a person have to sign in again.
    if login.refreshExpiresAt > 0 && login.refreshExpiresAt ≤ nowMs then
      return keep Status.signInExpired "Run `claude auth login` to sign in again."
    return keep Status.limitsPaused "Start Claude Code to renew its sign-in; signing in again is not needed."
  if !force && !keptLimits.isEmpty && kept.fetchedAt ≤ nowMs && age < reuseSeconds then
    return keep "" "" (live := true)
  if !force && nowMs < kept.notBefore then
    return keep "" "Anthropic asked not to be asked so often; these are the last numbers." (live := age < currentEnoughSeconds)
  let answer ← httpGet usageEndpoint
    [("Authorization", s!"Bearer {login.token}"), ("anthropic-beta", "oauth-2025-04-20"),
     ("Accept", "application/json")]
  match answer with
  | .unreachable why =>
    return keep (if keptLimits.isEmpty then "Claude limits unavailable" else "")
      s!"Anthropic could not be reached: {why}" (retry := true)
  | .answered 200 body _ =>
    match Json.parse body with
    | .ok j =>
      let fresh := limitsOf j
      if fresh.isEmpty then
        return keep (if keptLimits.isEmpty then "Claude limits unavailable" else "")
          "Anthropic's answer held no limits."
      saveKept { limits := fresh, fetchedAt := nowMs }
      return { limits := fresh, fetchedAt := nowMs }
    | .error _ =>
      return keep (if keptLimits.isEmpty then "Claude limits unavailable" else "")
        "Anthropic's answer could not be read."
  | .answered 429 _ retryAfter =>
    let wait := retryAfter.getD defaultBackoffSeconds
    try saveKept { kept with notBefore := nowMs + wait * 1000 } catch _ => pure ()
    return keep (if keptLimits.isEmpty then "Claude limits unavailable" else "")
      s!"Anthropic is being asked too often; asking again in {spanText wait}."
      (live := age < currentEnoughSeconds)
  | .answered status _ _ =>
    if status == 401 || status == 403 then
      return keep Status.signInExpired "Run `claude auth login` to sign in again."
    return keep (if keptLimits.isEmpty then "Claude limits unavailable" else "")
      s!"Anthropic answered with status {status}."

/-! ## The record -/

def collect (force : Bool := false) : IO Record := do
  let dir ← configDir
  let zone ← localZone
  let now ← now
  let today := Day.ofEpoch now (zone now)
  let cache ← cacheDir
  let files ← scan [dir / "projects"] (cache / "claude-index.json")
  -- This machine's transcripts are read whenever they grew. Those of other machines are
  -- copies that change when they are copied again: their rows are kept until then.
  let own : Std.HashSet String := files.foldl (init := {}) fun s (path, _) =>
    s.insert (((path : System.FilePath).fileName).getD path)
  let mut all := rows files zone today
  for root in ← moreDirs "claudeDirs" "TALLYSTICK_CLAUDE_DIRS" do
    all := all ++ (← mirrorRows root cache own s!"{today.ord} {zone now}" zone today)
  let summary := Summary.ofRows all today
  let login ← readLogin dir
  let view ← limits login force
  return {
    id := "claude", name := "Claude Code", updatedAt := now
    ready := login.token != "" || summary.totalSessions > 0 || !view.limits.isEmpty
    tier := planLabel login.subscription (← profileTier dir) login.tier
    status := view.status, help := view.help, limits := view.limits, limitsStale := view.stale
    limitsFetchedAt := view.fetchedAt, retryAdvised := view.retryAdvised, summary }

end Tallystick.Collect.Claude
