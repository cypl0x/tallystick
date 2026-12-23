/-
The panel: a small window pinned to a corner of the screen that shows the records, one agent
at a time. One runs per session; starting it again, or asking it to `--toggle`, shows or hides
the one that runs.
-/
import Gtk
import Tallystick
import Panel.Style
import Panel.Widgets

namespace Panel
open Gtk Tallystick Tallystick.Collect

/-- A corner or an edge of the screen. -/
structure Place where
  top : Bool := true
  bottom : Bool := false
  left : Bool := false
  right : Bool := true
  deriving Repr

def Place.parse? (s : String) : Option Place :=
  let parts := s.splitOn "-"
  if parts.isEmpty || !parts.all (["top", "bottom", "left", "right"].contains ·) then none
  else
    some
      { top := parts.contains "top", bottom := parts.contains "bottom"
        left := parts.contains "left", right := parts.contains "right" }

structure Options where
  /-- Show made-up records instead of the measured ones. -/
  demo : Bool := false
  /-- Save a picture of the panel here and leave. -/
  shot : Option String := none
  scale : Float := 2.0
  /-- The agent shown first. -/
  agent : Option String := none
  /-- Start without showing: the first `--toggle` shows. -/
  hidden : Bool := false
  /-- An ordinary window, even where the panel could be part of the desktop. -/
  window : Bool := false
  /-- Stay when a button is pressed elsewhere, and leave the keyboard to other windows until
  clicked. -/
  stay : Bool := false
  /-- Never take the keyboard: the panel is for the pointer only, and stays until toggled. -/
  noKeyboard : Bool := false
  place : Place := {}
  margin : Nat := 8
  width : Nat := 380
  deriving Repr

structure Ui where
  opts : Options
  window : Widget
  root : Widget
  badge : Widget
  tabs : Widget
  body : Widget
  updated : Widget
  /-- The agent shown. -/
  selected : IO.Ref String
  /-- The agents there are, in the order of their tabs. -/
  ids : IO.Ref (List String)
  /-- When the collectors were last started, in milliseconds; 0 once they have answered. -/
  refreshing : IO.Ref Nat
  /-- A redraw is on its way. -/
  pending : IO.Ref Bool
  layered : Bool

/-- Says what happens on standard error when `TALLYSTICK_DEBUG` is set: for finding out why a
panel does not behave on some compositor. -/
def trace (text : String) : IO Unit := do
  if (← IO.getEnv "TALLYSTICK_DEBUG").isSome then IO.eprintln s!"tallystick: {text}"

def records (opts : Options) : IO (List Record) := do
  if opts.demo then return Demo.records (← now) (← localZone) else loadRecords

partial def render (ui : Ui) : IO Unit := do
  let rs ← records ui.opts
  let now ← now
  let zone ← localZone
  ui.ids.set (rs.map (·.id))
  let wanted ← ui.selected.get
  let shown := (rs.find? (·.id == wanted)).orElse fun _ => rs.head?
  ui.tabs.clear
  ui.tabs.setVisible (rs.length > 1)
  if rs.length > 1 then
    for r in rs do
      let tab ← button r.name do
        ui.selected.set r.id
        after 0 (render ui)
      tab.addClass "tab"
      tab.setFocusable false
      if r.severity != .ok then tab.addClass r.severity.name
      if (shown.map (·.id)) == some r.id then tab.addClass "active"
      ui.tabs.append tab
  ui.body.clear
  match shown with
  | some r =>
    let v := View.of r now zone
    ui.selected.set r.id
    ui.badge.setText v.tier
    ui.badge.setVisible (v.tier != "")
    ui.body.append (← content v)
    let since ← ui.refreshing.get
    ui.updated.setText (if since != 0 && (← nowMs) - since < 20000 then "refreshing…" else v.updated)
  | none =>
    ui.badge.setVisible false
    ui.body.append (← nothing)
    ui.updated.setText ""

/-- Draws again shortly: several changes in a row cost one drawing. -/
def renderSoon (ui : Ui) : IO Unit := do
  unless ← ui.pending.get do
    ui.pending.set true
    after 60 do
      ui.pending.set false
      render ui

/-- Starts the collectors, apart from the panel: it shows their records when they are written. -/
def refresh (ui : Ui) (force : Bool := false) : IO Unit := do
  if ui.opts.demo then return
  let t ← nowMs
  if t - (← ui.refreshing.get) < 10000 then return
  ui.refreshing.set t
  let exe ← IO.appPath
  discard <| IO.asTask (prio := .dedicated) do
    let child ← IO.Process.spawn
      { cmd := exe.toString, args := #["collect"] ++ (if force then #["--force"] else #[])
        stdin := .null, stdout := .null, stderr := .null }
    discard child.wait
  renderSoon ui

/-- The age above which showing the panel also measures again, in seconds. -/
def staleAfter : Int := 120

def «show» (ui : Ui) : IO Unit := do
  trace "show"
  render ui
  Window.present ui.window
  if !ui.opts.demo then
    let rs ← loadRecords
    let now ← now
    if rs.isEmpty || rs.any (fun r => now - r.updatedAt > staleAfter) then refresh ui

def hide (ui : Ui) : IO Unit := do
  trace "hide"
  ui.window.setVisible false

def toggle (ui : Ui) : IO Unit := do
  if ← ui.window.isVisible then hide ui
  else «show» ui

def step (ui : Ui) (by_ : Int) : IO Unit := do
  let ids ← ui.ids.get
  if ids.length < 2 then return
  let at_ := (ids.idxOf? (← ui.selected.get)).getD 0
  let next := ((at_ + by_ + ids.length) % ids.length).toNat
  ui.selected.set (ids[next]!)
  render ui

def key (ui : Ui) (code : UInt32) : IO Bool := do
  trace s!"key {code}"
  -- Escape, q
  if code == keyEscape || code == 0x71 then
    if ui.layered then hide ui else quit
    return true
  -- r, R
  if code == 0x72 then refresh ui; return true
  if code == 0x52 then refresh ui (force := true); return true
  -- Tab, Right, l
  if code == 0xff09 || code == 0xff53 || code == 0x6c then step ui 1; return true
  -- Shift-Tab, Left, h
  if code == 0xfe20 || code == 0xff51 || code == 0x68 then step ui (-1); return true
  -- 1 to 9
  if code ≥ 0x31 && code ≤ 0x39 then
    if let some id := (← ui.ids.get)[(code - 0x31).toNat]? then
      ui.selected.set id
      render ui
    return true
  return false

def build (opts : Options) : IO Ui := do
  loadCss Style.default
  let sheet := (← xdg "XDG_CONFIG_HOME" ".config") / "tallystick" / "style.css"
  if ← sheet.pathExists then loadCss (← IO.FS.readFile sheet) (user := true)
  let window ← Window.new
  window.addClass "tallystick"
  Window.setTitle window "Tallystick"
  let layered := !opts.window && opts.shot.isNone && (← Layer.supported)
  trace s!"layer shell {if layered then "in use" else "not in use"}"
  -- A popup covers the screen, unseen, so that a press beside the panel reaches it and closes
  -- it, and it holds the keyboard for as long as it shows. Watching for the keyboard to leave
  -- instead does not work: where the keyboard follows the pointer it leaves at once.
  let popup := layered && !opts.stay && !opts.noKeyboard
  let p := opts.place
  if layered then
    Layer.init window "tallystick" (overlay := true)
      (keyboard := if opts.noKeyboard then .none else if popup then .exclusive else .onDemand)
    for (edge, on) in [(Layer.Edge.top, p.top), (.bottom, p.bottom), (.left, p.left), (.right, p.right)] do
      if on || popup then Layer.anchor window edge
      if on then Layer.margin window edge opts.margin.toUInt32
  else
    Window.setDecorated window opts.shot.isNone
  let root ← column 10
  root.addClass "panel"
  root.setSizeRequest (Int32.ofNat opts.width) (-1)
  if opts.shot.isSome then
    root.setHalign .start
    root.setValign .start
  let head ← row 8
  head.append (← filling "Agents" ["title"])
  let badge ← text "" ["badge"]
  badge.setValign .center
  head.append badge
  root.append head
  let tabs ← row 4
  tabs.addClass "tabs"
  root.append tabs
  let body ← column
  root.append (← scrolled body 760)
  let foot ← row 8
  let updated ← filling "" ["tiny"]
  foot.append updated
  let ui : Ui :=
    { opts, window, root, badge, tabs, body, updated, layered
      selected := ← IO.mkRef (opts.agent.getD ""), ids := ← IO.mkRef []
      refreshing := ← IO.mkRef 0, pending := ← IO.mkRef false }
  let again ← button "↻" (refresh ui (force := true))
  again.addClass "quiet"
  again.setFocusable false
  again.setTooltip "Measure again (r)"
  foot.append again
  root.append foot
  Window.setChild window root
  Window.onKey window (key ui)
  if popup then
    root.setHalign (if p.right && !p.left then .end else if p.left && !p.right then .start else .center)
    root.setValign (if p.bottom && !p.top then .end else if p.top && !p.bottom then .start else .center)
    onClickOutside window root do
      trace "pressed beside the panel"
      hide ui
  Window.onActive window fun active => trace s!"keyboard {if active then "here" else "elsewhere"}"
  unless opts.demo do
    let dir ← usageDir
    IO.FS.createDirAll dir
    watchDir dir.toString do
      ui.refreshing.set 0
      renderSoon ui
  -- The countdowns move on while the panel is looked at.
  every 30000 do
    if ← window.isVisible then render ui
    return true
  return ui

def appId (opts : Options) : String :=
  if opts.demo || opts.shot.isSome then "io.github.cypl0x.tallystick.demo" else "io.github.cypl0x.tallystick"

/-- Runs the panel until it is told to quit. `forward` are the options for a panel that
already runs: `--toggle`, `--show`, `--hide`, `--refresh`, `--quit`. -/
def run (opts : Options) (forward : Array String) : IO UInt32 := do
  let state ← IO.mkRef (none : Option Ui)
  let first ← IO.mkRef true
  let failed ← IO.mkRef false
  let withUi (f : Ui → IO Unit) : IO Unit := do
    if let some ui ← state.get then f ui
  let startup : IO Unit := do state.set (some (← build opts))
  let activate : IO Unit := withUi fun ui => do
    let isFirst ← first.modifyGet fun f => (f, false)
    if isFirst && opts.hidden then return
    «show» ui
    if let some path := opts.shot then
      after 700 do
        let ok ← ui.root.savePng path opts.scale
        unless ok do
          failed.set true
          IO.eprintln s!"tallystick: could not save {path}"
        quit
  let actions : Array (String × IO Unit) :=
    #[("toggle", withUi toggle), ("show", withUi «show»), ("hide", withUi hide),
      ("refresh", withUi (refresh · (force := true))), ("quit", quit)]
  let status ← Gtk.run (appId opts) forward startup activate actions
    (unique := !(opts.demo || opts.shot.isSome))
  return if ← failed.get then 1 else status

end Panel
