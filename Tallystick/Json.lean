/-
JSON, as much as the collectors need and no more.

Lean ships a JSON library, but importing anything named `Lean.*` links the whole compiler into
the executable: 156 MB instead of 6, and a start four times slower. So this is a small one of
our own. It reads bytes rather than characters, since transcripts are hundreds of megabytes,
and it can read a document *through a shape*: only the fields the shape names are built, the
rest is skipped without allocating. A reply of a megabyte costs what its token counts cost.
-/
namespace Tallystick

/-- A JSON value. A number is kept exactly, as `mantissa × 10 ^ exponent`. -/
inductive Json where
  | null
  | bool (b : Bool)
  | num (mantissa : Int) (exponent : Int)
  | str (s : String)
  | arr (items : Array Json)
  | obj (fields : Array (String × Json))

instance : Inhabited Json := ⟨.null⟩

/-- Which parts of a document to build. -/
inductive Shape where
  /-- Everything below this point. -/
  | all
  /-- Of an object, these fields, each through its own shape; of an array, every element
  through this same shape. Anything else is kept whole only if it is a scalar. -/
  | only (fields : List (String × Shape))

namespace Json

/-! ## Reading values -/

def get? (j : Json) (key : String) : Option Json :=
  match j with
  | .obj fields => fields.findSome? fun (k, v) => if k == key then some v else none
  | _ => none

/-- The value at a path of keys. -/
def at? (j : Json) : List String → Option Json
  | [] => some j
  | k :: ks => j.get? k >>= (·.at? ks)

def str? : Json → Option String
  | .str s => some s
  | _ => none

def bool? : Json → Option Bool
  | .bool b => some b
  | _ => none

def arr? : Json → Option (Array Json)
  | .arr xs => some xs
  | _ => none

def isNull : Json → Bool
  | .null => true
  | _ => false

/-- A number that is an integer, however it was written (`12`, `1.2e1`, `120e-1`). -/
def int? : Json → Option Int
  | .num m e =>
    if e ≥ 0 then some (m * 10 ^ e.toNat)
    else
      let d : Int := 10 ^ (-e).toNat
      if m % d == 0 then some (m / d) else none
  | _ => none

def nat? (j : Json) : Option Nat :=
  j.int? >>= fun i => if i ≥ 0 then some i.toNat else none

def float? : Json → Option Float
  | .num m e =>
    if e ≥ 0 then some (Float.ofInt (m * 10 ^ e.toNat))
    else some (Float.ofInt m / Float.ofInt (10 ^ (-e).toNat))
  | _ => none

/-- A number scaled by `10 ^ digits` and rounded down: `(71.25).scaled? 1 = 712`. Exact, with
no detour through floating point. -/
def scaled? (j : Json) (digits : Nat) : Option Int :=
  match j with
  | .num m e =>
    let e := e + digits
    if e ≥ 0 then some (m * 10 ^ e.toNat) else some (m / 10 ^ (-e).toNat)
  | _ => none

def strAt? (j : Json) (path : List String) : Option String := j.at? path >>= str?
def natAt? (j : Json) (path : List String) : Option Nat := j.at? path >>= nat?

/-! ## Building values -/

def ofNat (n : Nat) : Json := .num n 0
def ofInt (i : Int) : Json := .num i 0
def mkObj (fields : List (String × Json)) : Json := .obj fields.toArray

end Json

class ToJson (α : Type) where
  toJson : α → Json

export ToJson (toJson)

instance : ToJson Json := ⟨id⟩
instance : ToJson String := ⟨.str⟩
instance : ToJson Bool := ⟨.bool⟩
instance : ToJson Nat := ⟨Json.ofNat⟩
instance : ToJson Int := ⟨Json.ofInt⟩
instance [ToJson α] : ToJson (Array α) := ⟨fun xs => .arr (xs.map toJson)⟩
instance [ToJson α] : ToJson (List α) := ⟨fun xs => .arr (xs.toArray.map toJson)⟩
instance [ToJson α] : ToJson (Option α) := ⟨fun | some a => toJson a | none => .null⟩

/-! ## Parsing -/

namespace Json.Parse

/-- The byte at `i`, or 0 past the end. No JSON token contains a 0 byte, so every test below
fails there. -/
@[inline] def peek (b : ByteArray) (i : Nat) : UInt8 :=
  if h : i < b.size then b[i] else 0

@[inline] def isWs (c : UInt8) : Bool := c == 32 || c == 10 || c == 13 || c == 9

partial def skipWs (b : ByteArray) (i : Nat) : Nat :=
  if isWs (peek b i) then skipWs b (i + 1) else i

@[inline] def isDigit (c : UInt8) : Bool := 48 ≤ c && c ≤ 57

def hexVal (c : UInt8) : Option Nat :=
  if 48 ≤ c && c ≤ 57 then some (c.toNat - 48)
  else if 97 ≤ c && c ≤ 102 then some (c.toNat - 87)
  else if 65 ≤ c && c ≤ 70 then some (c.toNat - 55)
  else none

def hex4 (b : ByteArray) (i : Nat) : Option Nat := do
  let a ← hexVal (peek b i)
  let c ← hexVal (peek b (i + 1))
  let d ← hexVal (peek b (i + 2))
  let e ← hexVal (peek b (i + 3))
  pure (((a * 16 + c) * 16 + d) * 16 + e)

abbrev Res (α : Type) := Except String (α × Nat)

def fail {α : Type} (b : ByteArray) (i : Nat) (what : String) : Res α :=
  .error s!"{what} at byte {i} of {b.size}"

/-- The index just past the closing quote of the string whose opening quote is before `i`,
without building the string. -/
partial def skipString (b : ByteArray) (i : Nat) : Res Unit :=
  if i ≥ b.size then fail b i "unterminated string"
  else
    let c := peek b i
    if c == 34 then .ok ((), i + 1)
    else if c == 92 then skipString b (i + 2)
    else skipString b (i + 1)

def pushChar (out : ByteArray) (c : Char) : ByteArray :=
  out ++ (String.singleton c).toUTF8

/-- The rest of a string that has escapes, from `i`, appended to `out`. -/
partial def stringSlow (b : ByteArray) (i : Nat) (out : ByteArray) : Res String :=
  if i ≥ b.size then fail b i "unterminated string"
  else
    let c := peek b i
    if c == 34 then
      match String.fromUTF8? out with
      | some s => .ok (s, i + 1)
      | none => fail b i "string is not UTF-8"
    else if c == 92 then
      let e := peek b (i + 1)
      let simple (ch : UInt8) := stringSlow b (i + 2) (out.push ch)
      if e == 110 then simple 10
      else if e == 116 then simple 9
      else if e == 114 then simple 13
      else if e == 98 then simple 8
      else if e == 102 then simple 12
      else if e == 34 || e == 92 || e == 47 then simple e
      else if e == 117 then
        match hex4 b (i + 2) with
        | none => fail b i "bad \\u escape"
        | some hi =>
          -- A high surrogate followed by a low one is one character.
          if 0xD800 ≤ hi && hi < 0xDC00 && peek b (i + 6) == 92 && peek b (i + 7) == 117 then
            match hex4 b (i + 8) with
            | some lo =>
              if 0xDC00 ≤ lo && lo < 0xE000 then
                let cp := 0x10000 + (hi - 0xD800) * 0x400 + (lo - 0xDC00)
                stringSlow b (i + 12) (pushChar out (Char.ofNat cp))
              else stringSlow b (i + 6) (pushChar out (Char.ofNat 0xFFFD))
            | none => fail b i "bad \\u escape"
          else if 0xD800 ≤ hi && hi < 0xE000 then
            -- A surrogate on its own is no character.
            stringSlow b (i + 6) (pushChar out (Char.ofNat 0xFFFD))
          else stringSlow b (i + 6) (pushChar out (Char.ofNat hi))
      else fail b i "bad escape"
    else stringSlow b (i + 1) (out.push c)

/-- The first index at or after `i` holding a quote or a backslash. -/
partial def plainEnd (b : ByteArray) (i : Nat) : Nat :=
  let c := peek b i
  if c == 34 || c == 92 || i ≥ b.size then i else plainEnd b (i + 1)

/-- The string whose opening quote is before `i`. -/
def string (b : ByteArray) (i : Nat) : Res String :=
  let j := plainEnd b i
  if peek b j == 34 then
    -- No escapes: the bytes are the string.
    match String.fromUTF8? (b.extract i j) with
    | some s => .ok (s, j + 1)
    | none => fail b i "string is not UTF-8"
  else stringSlow b j (b.extract i j)

partial def digits (b : ByteArray) (i : Nat) (acc : Nat) (count : Nat) : Nat × Nat × Nat :=
  let c := peek b i
  if isDigit c then digits b (i + 1) (acc * 10 + (c.toNat - 48)) (count + 1) else (acc, count, i)

def number (b : ByteArray) (i : Nat) : Res Json :=
  let neg := peek b i == 45
  let i₀ := if neg then i + 1 else i
  let (whole, n, i₁) := digits b i₀ 0 0
  if n == 0 then fail b i "expected a value"
  else
    let (mant, fracDigits, i₂) :=
      if peek b i₁ == 46 then
        let (m, k, j) := digits b (i₁ + 1) whole 0
        (m, k, j)
      else (whole, 0, i₁)
    let (exp, i₃) : Int × Nat :=
      let c := peek b i₂
      if c == 101 || c == 69 then
        let s := peek b (i₂ + 1)
        let j := if s == 43 || s == 45 then i₂ + 2 else i₂ + 1
        let (e, _, k) := digits b j 0 0
        ((if s == 45 then -(e : Int) else e), k)
      else (0, i₂)
    let m : Int := if neg then -(mant : Int) else mant
    .ok (.num m (exp - fracDigits), i₃)

def literal (b : ByteArray) (i : Nat) (word : String) (value : Json) : Res Json :=
  let w := word.toUTF8
  if b.extract i (i + w.size) == w then .ok (value, i + w.size) else fail b i "expected a value"

/-- The index just past the value at `i`, without building it. Containers are crossed by
counting brackets, strings by looking for their end. -/
partial def skipValue (b : ByteArray) (i : Nat) : Res Unit :=
  let c := peek b i
  if c == 34 then skipString b (i + 1)
  else if c == 123 || c == 91 then
    let rec go (i depth : Nat) : Res Unit :=
      if i ≥ b.size then fail b i "unterminated value"
      else
        let c := peek b i
        if c == 34 then
          match skipString b (i + 1) with
          | .ok ((), j) => go j depth
          | .error e => .error e
        else if c == 123 || c == 91 then go (i + 1) (depth + 1)
        else if c == 125 || c == 93 then
          if depth == 1 then .ok ((), i + 1) else go (i + 1) (depth - 1)
        else go (i + 1) depth
    go (i + 1) 1
  else
    let rec scalar (i : Nat) : Nat :=
      let c := peek b i
      if c == 44 || c == 125 || c == 93 || isWs c || i ≥ b.size then i else scalar (i + 1)
    let j := scalar i
    if j == i then fail b i "expected a value" else .ok ((), j)

mutual

partial def value (b : ByteArray) (i : Nat) (shape : Shape) : Res Json :=
  let i := skipWs b i
  let c := peek b i
  if c == 123 then object b (skipWs b (i + 1)) shape #[]
  else if c == 91 then array b (skipWs b (i + 1)) shape #[]
  else if c == 34 then
    match string b (i + 1) with
    | .ok (s, j) => .ok (.str s, j)
    | .error e => .error e
  else if c == 116 then literal b i "true" (.bool true)
  else if c == 102 then literal b i "false" (.bool false)
  else if c == 110 then literal b i "null" .null
  else number b i

partial def array (b : ByteArray) (i : Nat) (shape : Shape) (acc : Array Json) : Res Json :=
  if peek b i == 93 then .ok (.arr acc, i + 1)
  else
    match value b i shape with
    | .error e => .error e
    | .ok (v, j) =>
      let j := skipWs b j
      let c := peek b j
      if c == 44 then array b (skipWs b (j + 1)) shape (acc.push v)
      else if c == 93 then .ok (.arr (acc.push v), j + 1)
      else fail b j "expected , or ]"

partial def object (b : ByteArray) (i : Nat) (shape : Shape) (acc : Array (String × Json)) :
    Res Json :=
  if peek b i == 125 then .ok (.obj acc, i + 1)
  else if peek b i != 34 then fail b i "expected a key"
  else
    match string b (i + 1) with
    | .error e => .error e
    | .ok (key, j) =>
      let j := skipWs b j
      if peek b j != 58 then fail b j "expected :"
      else
        let j := skipWs b (j + 1)
        let sub : Option Shape :=
          match shape with
          | .all => some .all
          | .only fields => fields.lookup key
        let step : Res (Option Json) :=
          match sub with
          | some s =>
            match value b j s with
            | .ok (v, k) => .ok (some v, k)
            | .error e => .error e
          | none =>
            match skipValue b j with
            | .ok ((), k) => .ok (none, k)
            | .error e => .error e
        match step with
        | .error e => .error e
        | .ok (v?, k) =>
          let acc := match v? with
            | some v => acc.push (key, v)
            | none => acc
          let k := skipWs b k
          let c := peek b k
          if c == 44 then object b (skipWs b (k + 1)) shape acc
          else if c == 125 then .ok (.obj acc, k + 1)
          else fail b k "expected , or }"

end

end Json.Parse

namespace Json

/-- The document in `b[start:stop]`, built through `shape`. Bytes after the document other
than whitespace are an error. -/
def parseBytes (b : ByteArray) (shape : Shape := .all) (start : Nat := 0)
    (stop : Nat := b.size) : Except String Json :=
  -- A shorter array, so that the parser's notion of the end is the slice's.
  let b := if start == 0 && stop ≥ b.size then b else b.extract start stop
  match Parse.value b 0 shape with
  | .error e => .error e
  | .ok (v, i) =>
    let i := Parse.skipWs b i
    if i ≥ b.size then .ok v else .error s!"unexpected content at byte {i} of {b.size}"

def parse (s : String) (shape : Shape := .all) : Except String Json :=
  parseBytes s.toUTF8 shape

/-! ## Writing -/

def hexDigit (n : Nat) : Char :=
  if n < 10 then Char.ofNat (48 + n) else Char.ofNat (87 + n)

def escape (s : String) : String := Id.run do
  let mut out := "\""
  for c in s.toList do
    if c == '"' then out := out ++ "\\\""
    else if c == '\\' then out := out ++ "\\\\"
    else if c == '\n' then out := out ++ "\\n"
    else if c == '\t' then out := out ++ "\\t"
    else if c == '\r' then out := out ++ "\\r"
    else if c.toNat < 32 then
      out := out ++ "\\u00" |>.push (hexDigit (c.toNat / 16)) |>.push (hexDigit (c.toNat % 16))
    else out := out.push c
  return out.push '"'

/-- A number in the shortest plain form: no exponent, no trailing zeros. -/
def renderNum (m e : Int) : String :=
  if e ≥ 0 then toString (m * 10 ^ e.toNat)
  else
    -- Trailing zeros of the mantissa shorten the fraction.
    let rec trim (m : Int) (k fuel : Nat) : Int × Nat :=
      match fuel with
      | 0 => (m, k)
      | fuel + 1 => if k > 0 && m % 10 == 0 then trim (m / 10) (k - 1) fuel else (m, k)
    let (m, k) := trim m (-e).toNat (-e).toNat
    if k == 0 then toString m
    else
      let ds := toString m.natAbs
      let ds := if ds.length ≤ k then "".pushn '0' (k + 1 - ds.length) ++ ds else ds
      let whole := (ds.take (ds.length - k)).toString
      let frac := (ds.drop (ds.length - k)).toString
      (if m < 0 then "-" else "") ++ whole ++ "." ++ frac

partial def render : Json → String
  | .null => "null"
  | .bool true => "true"
  | .bool false => "false"
  | .num m e => renderNum m e
  | .str s => escape s
  | .arr xs => "[" ++ ",".intercalate (xs.toList.map render) ++ "]"
  | .obj fs => "{" ++ ",".intercalate (fs.toList.map fun (k, v) => escape k ++ ":" ++ render v) ++ "}"

/-- The document over several lines, two spaces a level, as a person reads it. -/
partial def pretty (j : Json) (indent : Nat := 0) : String :=
  let pad := "".pushn ' ' (indent + 2)
  let close := "".pushn ' ' indent
  match j with
  | .arr xs =>
    if xs.isEmpty then "[]"
    else "[\n" ++ ",\n".intercalate (xs.toList.map fun x => pad ++ pretty x (indent + 2)) ++ "\n" ++ close ++ "]"
  | .obj fs =>
    if fs.isEmpty then "{}"
    else
      "{\n" ++ ",\n".intercalate (fs.toList.map fun (k, v) => pad ++ escape k ++ ": " ++ pretty v (indent + 2))
        ++ "\n" ++ close ++ "}"
  | other => render other

instance : ToString Json := ⟨render⟩

end Json

end Tallystick
