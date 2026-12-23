/-
A view, as widgets.
-/
import Gtk
import Tallystick.View

namespace Panel
open Gtk Tallystick

/-- A label with classes. -/
def text (s : String) (classes : List String := []) : IO Widget := do
  let l ← label s
  for c in classes do l.addClass c
  return l

/-- A label that takes the room left over, pushing what follows to the far side. -/
def filling (s : String) (classes : List String := []) : IO Widget := do
  let l ← text s classes
  l.setHexpand true
  l.setEllipsize true
  return l

def heading (title : String) (note : String := "") : IO Widget := do
  let r ← row 8
  r.append (← filling title ["section"])
  if note != "" then
    let n ← text note ["tiny"]
    n.setValign .end
    r.append n
  return r

def limitRow (l : View.LimitRow) : IO Widget := do
  let box ← column 4
  box.addClass "limit"
  let head ← row 8
  head.append (← filling l.name ["name"])
  head.append (← text l.percent ["percent", l.severity.name])
  box.append head
  let m ← meter l.used.toFloat
  m.addClass l.severity.name
  box.append m
  box.append (← text l.detail ["dim"])
  box.setTooltip l.tooltip
  return box

/-- The height of the tallest day, in pixels. -/
def dayHeight : Nat := 52

def dayColumn (b : View.Bar) : IO Widget := do
  let col ← column 3
  col.addClass "day"
  if b.marked then col.addClass "today"
  let height := if b.share.bp == 0 then 2 else max 3 (b.share.bp * dayHeight / 10000)
  let gap ← column
  gap.setSizeRequest (-1) (Int32.ofNat (dayHeight - height))
  col.append gap
  let amount ← text b.amount ["tiny"]
  amount.setHalign .center
  col.append amount
  let bar ← column
  bar.addClass "bar"
  if b.share.bp == 0 then bar.addClass "none"
  bar.setSizeRequest (-1) (Int32.ofNat height)
  col.append bar
  let name ← text b.name ["tiny", "weekday"]
  name.setHalign .center
  col.append name
  col.setTooltip b.tooltip
  return col

def modelRow (b : View.Bar) : IO Widget := do
  let box ← column 3
  box.addClass "model"
  let head ← row 8
  head.append (← filling b.name ["name"])
  head.append (← text b.amount ["amount"])
  box.append head
  let m ← meter b.share.toFloat
  m.addClass "thin"
  box.append m
  box.setTooltip b.tooltip
  return box

/-- Everything below the tabs, for one agent. -/
def content (v : View) : IO Widget := do
  let body ← column 10
  if let some (status, help) := v.notice then
    let n ← column 2
    n.addClass "notice"
    n.append (← text status ["status"])
    if help != "" then
      let h ← text help ["dim"]
      h.setWrap true
      n.append h
    body.append n
  if !v.limits.isEmpty then
    body.append (← heading "LIMITS" v.limitsNote)
    for l in v.limits do body.append (← limitRow l)
  body.append (← heading "TOKENS BY DAY" v.today)
  let days ← row 6
  days.setHomogeneous true
  for d in v.days do days.append (← dayColumn d)
  body.append days
  if !v.models.isEmpty then
    body.append (← heading "TOKENS BY MODEL")
    for m in v.models do body.append (← modelRow m)
  body.append (← separator)
  let totals ← text v.totals ["dim"]
  totals.setHalign .center
  body.append totals
  return body

/-- What is shown when no agent has a record. -/
def nothing : IO Widget := do
  let body ← column 6
  body.append (← text "No usage recorded yet" ["name"])
  let hint ← text "Run `tallystick collect`, or press r." ["dim"]
  hint.setWrap true
  body.append hint
  return body

end Panel
