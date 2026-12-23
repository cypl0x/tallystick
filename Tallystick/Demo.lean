/-
Records that were never measured: for pictures, and for trying the panel without an account.
They are made relative to the moment asked for, so a picture taken any day looks the same.
-/
import Tallystick.Core.Record

namespace Tallystick.Demo

private def million : Nat := 1000000

private def tokens (input output cacheRead cacheWrite : Nat) : Tokens :=
  { input := input * 1000, output := output * 1000, cacheRead := cacheRead * 1000, cacheWrite := cacheWrite * 1000 }

private def summary (today : Day) (days : List Nat) (models : List (String × Tokens))
    (todayByModel : List (String × Nat)) (prompts sessions totalPrompts totalSessions active : Nat) : Summary :=
  { today, models
    recent := today.week.zip (days.map (· * million / 10))
    todayByModel := todayByModel.map fun (m, n) => (m, n * million / 10)
    todayTokens := (days.getLast?.getD 0) * million / 10
    todayPrompts := prompts, todaySessions := sessions
    totalPrompts, totalSessions
    activeDates := (today.lastDays active) }

def claude (now : Moment) (today : Day) : Record :=
  { id := "claude", name := "Claude Code", updatedAt := now - 40, ready := true, tier := "Max 20x"
    limits :=
      [{ label := "Session (5-hour)", used := Fraction.clamp 4200, resetsAt := some (now + 2 * 3600 + 47 * 60) },
       { label := "Weekly (7-day)", used := Fraction.clamp 6100, resetsAt := some (now + 2 * 86400 + 5 * 3600) },
       { label := "Fable Weekly", title := some "Fable Weekly", used := Fraction.clamp 7900,
         resetsAt := some (now + 2 * 86400 + 5 * 3600) }]
    limitsFetchedAt := ((now - 40) * 1000).toNat
    summary := summary today [412, 688, 157, 0, 934, 1210, 476]
      [("claude-fable-5-2", tokens 5120 3900 1804000 96400), ("claude-opus-5-6", tokens 2210 1480 612000 41800),
       ("claude-sonnet-5-6", tokens 1630 960 238000 22100), ("claude-haiku-5-5", tokens 940 310 61400 9800)]
      [("claude-fable-5-2", 391), ("claude-sonnet-5-6", 85)] 23 4 1846 212 58 }

def codex (now : Moment) (today : Day) : Record :=
  { id := "codex", name := "Codex", updatedAt := now - 95, ready := true, tier := "Pro"
    limits :=
      [{ label := "5h window", used := Fraction.clamp 1800, resetsAt := some (now + 2 * 3600 + 5 * 60) },
       { label := "Weekly", used := Fraction.clamp 9300, resetsAt := some (now + 86400 + 9 * 3600) }]
    limitsFetchedAt := ((now - 95) * 1000).toNat
    summary := summary today [96, 0, 241, 388, 173, 64, 129]
      [("gpt-5.2-codex", tokens 14800 2260 286000 0), ("gpt-5.2", tokens 3900 610 48200 0)]
      [("gpt-5.2-codex", 129)] 9 2 512 61 33 }

/-- An agent that is installed but not signed in. -/
def signedOut (now : Moment) (today : Day) : Record :=
  { id := "opencode", name := "OpenCode", updatedAt := now - 300, ready := true
    status := Status.waitingForAuth, help := "Sign in to show your limits."
    summary := summary today [0, 12, 0, 31, 8, 0, 5] [("glm-4.7", tokens 410 96 6100 0)] [("glm-4.7", 5)] 2 1 37 9 6 }

def records (now : Moment) (zone : Zone) : List Record :=
  let today := Day.ofEpoch now (zone now)
  [claude now today, codex now today]

end Tallystick.Demo
