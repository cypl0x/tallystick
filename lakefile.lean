import Lake
open System Lake DSL

/-- Whitespace-separated flags from the environment variable `var` when it is set, else from
`pkg-config`. Runs when the lakefile is elaborated; `lake -R build` asks again. -/
def flagsFor (var mode : String) (pkgs : Array String) : IO (Array String) := do
  let raw ← match (← IO.getEnv var) with
    | some v => pure v
    | none =>
      let pc := (← IO.getEnv "PKG_CONFIG").getD "pkg-config"
      let out ← IO.Process.output { cmd := pc, args := #[mode] ++ pkgs }
      if out.exitCode != 0 then
        throw <| IO.userError s!"{pc} {mode} {pkgs} failed: {out.stderr}"
      pure out.stdout
  return (raw.split Char.isWhitespace).toArray.map (·.copy) |>.filter (· ≠ "")

-- The layer shell comes first: it has to be loaded before libwayland-client.
def gtkPkgs : Array String := #["gtk4-layer-shell-0", "gtk4"]
def gtkCFlags : Array String := run_io flagsFor "TALLYSTICK_GTK_CFLAGS" "--cflags" gtkPkgs
def gtkLibs : Array String := run_io flagsFor "TALLYSTICK_GTK_LIBS" "--libs" gtkPkgs

package tallystick where
  testDriver := "tests"
  -- On the package: link arguments of a library do not reach the executables importing it.
  moreLinkArgs := gtkLibs

/-- One C file of `c/` as an object file. -/
def cObject (pkg : Package) (name : String) (src : Job FilePath) (flags : Array String) :
    FetchM (Job FilePath) := do
  let oFile := pkg.buildDir / "c" / s!"{name}.o"
  let weakArgs := #["-I", (← getLeanIncludeDir).toString]
  buildO oFile src weakArgs (#["-fPIC", "-O2", "-Wall", "-Wextra"] ++ flags) "cc" getLeanTrace

input_file sys.c where
  path := "c" / "sys.c"
  text := true

input_file gtk.c where
  path := "c" / "gtk.c"
  text := true

target sys.o pkg : FilePath := do cObject pkg "sys" (← sys.c.fetch) #[]
target gtk.o pkg : FilePath := do cObject pkg "gtk" (← gtk.c.fetch) gtkCFlags

target libtallysys pkg : FilePath := do
  buildStaticLib (pkg.staticLibDir / nameToStaticLib "tallysys") #[← sys.o.fetch]

target libtallygtk pkg : FilePath := do
  buildStaticLib (pkg.staticLibDir / nameToStaticLib "tallygtk") #[← gtk.o.fetch]

/-- Records, their invariants, and the collectors that fill them. No GTK. -/
lean_lib Tallystick where
  moreLinkObjs := #[libtallysys]

/-- GTK 4 and the layer shell, as far as a panel needs them. -/
lean_lib Gtk where
  moreLinkObjs := #[libtallygtk]

/-- The panel. -/
lean_lib Panel

@[default_target]
lean_exe tallystick where
  root := `Main

lean_exe tests where
  root := `Tests

/-- Chores: `lake exe tasks shots`, `lake exe tasks social`. -/
lean_exe tasks where
  root := `Tasks
