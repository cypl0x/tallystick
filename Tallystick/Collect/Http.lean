/-
One HTTPS request, made by curl. Lean's library has no HTTP client, and curl is everywhere.
Headers go to curl on its standard input, never on its command line, where any process on the
machine could read a token.
-/
import Tallystick.Collect.Env

namespace Tallystick.Collect

inductive HttpResult where
  /-- The server answered. `retryAfter` is its `retry-after` header in seconds, if it sent one. -/
  | answered (status : Nat) (body : String) (retryAfter : Option Nat)
  /-- The server was never reached: no route, no name, no answer in time. -/
  | unreachable (why : String)

/-- How large an answer may be before it is taken for something else. -/
def httpBodyLimit : Nat := 1048576

def curlQuote (s : String) : String :=
  "\"" ++ ((s.replace "\\" "\\\\").replace "\"" "\\\"") ++ "\""

/-- `GET url` with `headers`. Redirects are not followed, so a token never travels on. -/
def httpGet (url : String) (headers : List (String × String)) (timeoutSeconds : Nat := 30) :
    IO HttpResult := do
  let config := "\n".intercalate (headers.map fun (k, v) => s!"header = {curlQuote s!"{k}: {v}"}") ++ "\n"
  let curl := (← IO.getEnv "TALLYSTICK_CURL").getD "curl"
  let out ← try
      IO.Process.output
        { cmd := curl
          args := #["--silent", "--show-error", "--max-redirs", "0", "--connect-timeout", "10",
            "--max-time", toString timeoutSeconds, "--max-filesize", toString httpBodyLimit,
            "--config", "-", "--write-out", "\n%{http_code}\n%header{retry-after}", url] }
        (some config)
    catch e => return .unreachable s!"curl could not be run: {e}"
  if out.exitCode != 0 then return .unreachable out.stderr.trimAscii.toString
  -- The answer, then a line with the status, then a line with the header.
  let lines := out.stdout.splitOn "\n"
  if lines.length < 3 then return .unreachable "curl printed no status"
  let retry := lines.getLast!.trimAscii.toString.toNat?
  let status := (lines.dropLast.getLast!.trimAscii.toString.toNat?).getD 0
  let body := "\n".intercalate (lines.dropLast.dropLast)
  return .answered status body retry

end Tallystick.Collect
