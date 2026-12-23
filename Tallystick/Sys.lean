/-
What the collectors need from the system: reading a file from an offset, the identity of a
file, and searching bytes. Implemented in `c/sys.c`.
-/
namespace Tallystick.Sys

/-- What tells one state of a file from another. -/
structure FileId where
  size : UInt64
  mtimeNs : UInt64
  dev : UInt64
  ino : UInt64
  deriving BEq, Repr, Inhabited

/-- At most `max` bytes of the file from `offset`; fewer when the file ends earlier. -/
@[extern "tallystick_read_range"]
opaque readRange (path : @& String) (offset max : UInt64) : IO ByteArray

@[extern "tallystick_file_id"]
opaque fileId (path : @& String) : IO FileId

/-- The first index at or after `start` holding `c`, or the size of `hay`.
The definition is the specification; compiled code calls `memchr`. -/
@[extern "tallystick_find_byte"]
def findByte (hay : @& ByteArray) (c : UInt8) (start : USize) : USize := Id.run do
  let mut i := start.toNat
  while i < hay.size do
    if hay[i]! == c then return i.toUSize
    i := i + 1
  return hay.size.toUSize

/-- Whether `needle` begins at index `i` of `hay`. -/
def matchesAt (hay needle : ByteArray) (i : Nat) : Bool := Id.run do
  if i + needle.size > hay.size then return false
  for j in [0:needle.size] do
    if hay[i + j]! != needle[j]! then return false
  return true

/-- The first index in `[start, stop)` where `needle` begins and ends before `stop`, or `stop`.
The definition is the specification; compiled code calls `memmem`. -/
@[extern "tallystick_find_bytes"]
def findBytes (hay needle : @& ByteArray) (start stop : USize) : USize := Id.run do
  let stop := min stop.toNat hay.size
  let mut i := start.toNat
  while i + needle.size ≤ stop do
    if matchesAt hay needle i then return i.toUSize
    i := i + 1
  return stop.toUSize

end Tallystick.Sys
