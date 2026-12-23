import Tallystick
open Tallystick

def main (args : List String) : IO UInt32 := do
  for a in args do
    match Json.parse a with
    | .ok j => IO.println j.pretty
    | .error e => IO.eprintln e
  return 0
