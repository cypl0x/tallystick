/-
Chores, inside `nix develop`:

  lake exe tasks shots    the pictures of the panel in doc/img, from made-up records
  lake exe tasks social   doc/img/social.png from doc/social.svg
  lake exe tasks all      both, in that order: the social preview shows a picture

The pictures are of the real panel. It is started in a headless compositor with `--demo`, which
shows records that were never measured, and saves itself with `--shot`.
-/

def say (text : String) : IO Unit := IO.println s!"tasks: {text}"

/-- Runs a command, and says so when it fails. -/
def run (cmd : String) (args : Array String) (env : Array (String × Option String) := #[]) : IO Bool := do
  let out ← IO.Process.output { cmd, args, env }
  if out.exitCode != 0 then
    say s!"{cmd} failed ({out.exitCode})"
    IO.eprint out.stderr
  return out.exitCode == 0

/-- One picture of the panel, `doc/img/NAME.png`. -/
def shot (name : String) (options : Array String := #[]) : IO Bool := do
  let path := s!"doc/img/{name}.png"
  -- A compositor of our own, with no screen: nothing appears on the desktop this runs from.
  let env : Array (String × Option String) :=
    #[("WLR_BACKENDS", some "headless"), ("WLR_RENDERER", some "pixman"),
      ("WLR_LIBINPUT_NO_DEVICES", some "1"), ("GSK_RENDERER", some "cairo"),
      ("WAYLAND_DISPLAY", none), ("DISPLAY", none),
      -- The pictures do not depend on the style sheet of whoever makes them.
      ("XDG_CONFIG_HOME", some "/nonexistent")]
  let ok ← run "cage"
    (#["--", ".lake/build/bin/tallystick", "panel", "--demo", "--shot", path] ++ options) env
  let there ← System.FilePath.pathExists path
  if ok && there then say s!"wrote {path}"
  return ok && there

def shots : IO Bool := do
  unless ← run "lake" #["build", "tallystick"] do return false
  IO.FS.createDirAll "doc/img"
  let a ← shot "panel-claude"
  let b ← shot "panel-codex" #["--agent", "codex"]
  -- Both, side by side, for the README.
  let c ← run "rsvg-convert" #["--output", "doc/img/panels.png", "doc/panels.svg"]
  if c then say "wrote doc/img/panels.png"
  return a && b && c

def social : IO Bool := do
  let ok ← run "rsvg-convert" #["--width", "1280", "--height", "640", "--output", "doc/img/social.png", "doc/social.svg"]
  if ok then say "wrote doc/img/social.png"
  return ok

def main (args : List String) : IO UInt32 := do
  let ok ← match args with
    | ["shots"] => shots
    | ["social"] => social
    | ["all"] => do
      let a ← shots
      let b ← social
      pure (a && b)
    | _ => do
      IO.println "usage: lake exe tasks shots | social | all"
      pure false
  return if ok then 0 else 1
