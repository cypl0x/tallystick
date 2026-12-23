/-
GTK 4 and the layer shell, as far as a panel needs them. The other half is `c/gtk.c`.

A `Widget` is a reference to a GTK object, released when Lean lets go of it. Handlers are Lean
functions; GTK calls them on the thread that runs the main loop, which is the thread `run` was
called on.
-/
namespace Gtk

private opaque WidgetPointed : NonemptyType

/-- A GTK widget. -/
def Widget : Type := WidgetPointed.type
instance : Nonempty Widget := WidgetPointed.property

/-! ## The application -/

@[extern "tally_gtk_run"]
private opaque runRaw (appId : @& String) (unique : Bool) (args : @& Array String)
  (startup activate : IO Unit) (names : Array String) (actions : @& Array (IO Unit)) : IO UInt32

/-- Runs a GTK application until it quits, and answers its exit status.

With `unique`, one instance runs per session: `startup` runs in it once, `activate` whenever
it is started again. Each action is also a command-line option of its name; given that option,
a second start hands the action to the running instance and ends. -/
def run (appId : String) (args : Array String) (startup activate : IO Unit)
    (actions : Array (String × IO Unit) := #[]) (unique : Bool := true) : IO UInt32 :=
  runRaw appId unique args startup activate (actions.map (·.1)) (actions.map (·.2))

@[extern "tally_gtk_quit"]
opaque quit : IO Unit

/-! ## Windows -/

namespace Window

@[extern "tally_gtk_window_new"]
opaque new : IO Widget

@[extern "tally_gtk_window_set_child"]
opaque setChild (w : @& Widget) (child : @& Widget) : IO Unit

@[extern "tally_gtk_window_set_title"]
opaque setTitle (w : @& Widget) (title : @& String) : IO Unit

@[extern "tally_gtk_window_set_default_size"]
opaque setDefaultSize (w : @& Widget) (width height : UInt32) : IO Unit

@[extern "tally_gtk_window_set_decorated"]
opaque setDecorated (w : @& Widget) (on : Bool) : IO Unit

@[extern "tally_gtk_window_present"]
opaque present (w : @& Widget) : IO Unit

/-- Whether the window has the keyboard. -/
@[extern "tally_gtk_window_is_active"]
opaque isActive (w : @& Widget) : IO Bool

/-- Calls `handler` with each key pressed in the window, before any widget in it sees the
key; answering `true` keeps the key from them. -/
@[extern "tally_gtk_on_key"]
opaque onKey (w : @& Widget) (handler : UInt32 → IO Bool) : IO Unit

/-- Calls `handler` when the keyboard comes to the window or leaves it. -/
@[extern "tally_gtk_on_active"]
opaque onActive (w : @& Widget) (handler : Bool → IO Unit) : IO Unit

end Window

/-- Calls `handler` when a button of the pointer is pressed on `outer` but not on `inner` or
anything in it. -/
@[extern "tally_gtk_on_click_outside"]
opaque onClickOutside (outer : @& Widget) (inner : @& Widget) (handler : IO Unit) : IO Unit

/-- GDK's number for the Escape key. -/
def keyEscape : UInt32 := 0xff1b

/-! ## The layer shell: windows that are part of the desktop -/

namespace Layer

inductive Edge where
  | left | right | top | bottom

def Edge.code : Edge → UInt8
  | .left => 0 | .right => 1 | .top => 2 | .bottom => 3

/-- How a layer window takes the keyboard. -/
inductive Keyboard where
  /-- Never. -/
  | none
  /-- When clicked, like any window. -/
  | onDemand
  /-- Always, while it is shown. -/
  | exclusive

def Keyboard.code : Keyboard → UInt8
  | .none => 0 | .onDemand => 1 | .exclusive => 2

/-- Whether the compositor has a layer shell. Sway, Hyprland, niri and river do; GNOME does
not. -/
@[extern "tally_gtk_layer_supported"]
opaque supported : IO Bool

@[extern "tally_gtk_layer_init"]
private opaque initRaw (w : @& Widget) (nameSpace : @& String) (overlay : Bool) (keyboard : UInt8) : IO Unit

/-- Makes a window that has not been shown yet a layer surface. The name is what compositor
rules know it by. -/
def init (w : Widget) (nameSpace : String) (overlay : Bool := false)
    (keyboard : Keyboard := .onDemand) : IO Unit :=
  initRaw w nameSpace overlay keyboard.code

@[extern "tally_gtk_layer_anchor"]
private opaque anchorRaw (w : @& Widget) (edge : UInt8) (on : Bool) : IO Unit

/-- Pins the window to an edge of the screen. -/
def anchor (w : Widget) (edge : Edge) (on : Bool := true) : IO Unit := anchorRaw w edge.code on

@[extern "tally_gtk_layer_margin"]
private opaque marginRaw (w : @& Widget) (edge : UInt8) (pixels : UInt32) : IO Unit

def margin (w : Widget) (edge : Edge) (pixels : UInt32) : IO Unit := marginRaw w edge.code pixels

end Layer

/-! ## Widgets -/

@[extern "tally_gtk_box_new"]
private opaque boxNew (vertical : Bool) (spacing : UInt32) : IO Widget

/-- A column of widgets. -/
def column (spacing : UInt32 := 0) : IO Widget := boxNew true spacing
/-- A row of widgets. -/
def row (spacing : UInt32 := 0) : IO Widget := boxNew false spacing

namespace Widget

/-- Adds `child` at the end of a row or column. -/
@[extern "tally_gtk_box_append"]
opaque append (box : @& Widget) (child : @& Widget) : IO Unit

/-- Gives every child of a row or column the same room. -/
@[extern "tally_gtk_box_set_homogeneous"]
opaque setHomogeneous (box : @& Widget) (on : Bool) : IO Unit

/-- Removes every child of a row or column. -/
@[extern "tally_gtk_box_clear"]
opaque clear (box : @& Widget) : IO Unit

@[extern "tally_gtk_label_set_text"]
opaque setText (label : @& Widget) (text : @& String) : IO Unit

/-- Where a label's text sits in its room: 0 at the start, 1 at the end. -/
@[extern "tally_gtk_label_set_xalign"]
opaque setXalign (label : @& Widget) (x : Float) : IO Unit

@[extern "tally_gtk_label_set_ellipsize"]
opaque setEllipsize (label : @& Widget) (on : Bool) : IO Unit

@[extern "tally_gtk_label_set_wrap"]
opaque setWrap (label : @& Widget) (on : Bool) : IO Unit

@[extern "tally_gtk_label_set_width_chars"]
opaque setWidthChars (label : @& Widget) (n : UInt32) : IO Unit

/-- Adds a CSS class. -/
@[extern "tally_gtk_add_class"]
opaque addClass (w : @& Widget) (name : @& String) : IO Unit

@[extern "tally_gtk_remove_class"]
opaque removeClass (w : @& Widget) (name : @& String) : IO Unit

@[extern "tally_gtk_set_hexpand"]
opaque setHexpand (w : @& Widget) (on : Bool) : IO Unit

@[extern "tally_gtk_set_halign"]
private opaque setHalignRaw (w : @& Widget) (a : UInt8) : IO Unit

@[extern "tally_gtk_set_valign"]
private opaque setValignRaw (w : @& Widget) (a : UInt8) : IO Unit

@[extern "tally_gtk_set_size_request"]
opaque setSizeRequest (w : @& Widget) (width height : Int32) : IO Unit

/-- Sets the tooltip; an empty text removes it. -/
@[extern "tally_gtk_set_tooltip"]
opaque setTooltip (w : @& Widget) (text : @& String) : IO Unit

@[extern "tally_gtk_set_visible"]
opaque setVisible (w : @& Widget) (on : Bool) : IO Unit

@[extern "tally_gtk_get_visible"]
opaque isVisible (w : @& Widget) : IO Bool

@[extern "tally_gtk_set_can_focus"]
opaque setFocusable (w : @& Widget) (on : Bool) : IO Unit

/-- Saves the widget, as it was last drawn, as a PNG with `scale` pixels to each of its own.
It has to be in a window that has been shown and drawn; the answer is whether a picture was
written. -/
@[extern "tally_gtk_save_png"]
opaque savePng (w : @& Widget) (path : @& String) (scale : Float := 1.0) : IO Bool

end Widget

/-- Where a widget sits when it has more room than it needs. -/
inductive Align where
  | fill | start | «end» | center

def Align.code : Align → UInt8
  | .fill => 0 | .start => 1 | .end => 2 | .center => 3

def Widget.setHalign (w : Widget) (a : Align) : IO Unit := Widget.setHalignRaw w a.code
def Widget.setValign (w : Widget) (a : Align) : IO Unit := Widget.setValignRaw w a.code

/-- A line of text, starting at the left. -/
@[extern "tally_gtk_label_new"]
opaque label (text : @& String) : IO Widget

/-- A meter filled to `value`, between 0 and 1. -/
@[extern "tally_gtk_meter_new"]
opaque meter (value : Float) : IO Widget

@[extern "tally_gtk_button_new"]
opaque button (label : @& String) (onClick : IO Unit) : IO Widget

@[extern "tally_gtk_separator_new"]
opaque separator : IO Widget

/-- `child`, with `over` laid over it. -/
@[extern "tally_gtk_overlay_new"]
opaque overlay (child : @& Widget) (over : @& Widget) : IO Widget

/-- `child` in a view that grows with it up to `maxHeight` pixels and scrolls beyond. -/
@[extern "tally_gtk_scrolled_new"]
opaque scrolled (child : @& Widget) (maxHeight : UInt32) : IO Widget

/-! ## Style, time, files -/

/-- Loads a style sheet for every window. One loaded as the user's wins over one loaded as the
application's. -/
@[extern "tally_gtk_load_css"]
opaque loadCss (css : @& String) (user : Bool := false) : IO Unit

/-- Calls `action` every `ms` milliseconds until it answers `false`. -/
@[extern "tally_gtk_every"]
opaque every (ms : UInt32) (action : IO Bool) : IO Unit

/-- Calls `action` once, `ms` milliseconds from now. -/
def after (ms : UInt32) (action : IO Unit) : IO Unit :=
  every ms do action; return false

/-- Calls `action` whenever a file in the directory was written, replaced or removed. -/
@[extern "tally_gtk_watch_dir"]
opaque watchDir (path : @& String) (action : IO Unit) : IO Unit

end Gtk
