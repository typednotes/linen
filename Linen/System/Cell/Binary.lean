/- Compact, bounded binary encoding for a Cell's existing wire values. -/
import Linen.System.Cell.Run
import Std.Data.HashSet

namespace System.Cell.Binary

open Lean (Json)

/-- Per-message byte ceiling, applied before allocating a frame. -/
def maxBytes : Nat := 1024 * 1024

/-- Media type used by the binary HTTP endpoint. The payload starts with a version byte. -/
def mediaType : String := "application/vnd.linen.cell-binary"

private def depthLimit : Nat := 64

private def putVar (out : ByteArray) (value : Nat) : ByteArray :=
  if value < 128 then out.push value.toUInt8
  else putVar (out.push ((value % 128 + 128).toUInt8)) (value / 128)
termination_by value
decreasing_by exact Nat.div_lt_self (by omega) (by decide)

private def putText (out : ByteArray) (text : String) : Except String ByteArray := do
  let bytes := text.toUTF8
  let out := putVar out bytes.size
  unless out.size + bytes.size ≤ maxBytes do throw "Cell binary frame exceeds 1 MiB"
  return out ++ bytes

private def putValue : Nat → ByteArray → Json → Except String ByteArray
  | 0, _, _ => .error "Cell binary value is nested too deeply"
  | depth + 1, out, value => do
    unless out.size < maxBytes do throw "Cell binary frame exceeds 1 MiB"
    match value with
    | .null => return out.push 0
    | .bool false => return out.push 1
    | .bool true => return out.push 2
    | .num n =>
      let zigzag := if n.mantissa < 0 then n.mantissa.natAbs * 2 - 1 else n.mantissa.natAbs * 2
      if n.exponent == 0 && zigzag < UInt64.size then
        return putVar (out.push 3) zigzag
      else
        let out ← putText (out.push 4) (toString n.mantissa)
        putText out (toString n.exponent)
    | .str text => putText (out.push 5) text
    | .arr values =>
      let mut out := putVar (out.push 6) values.size
      for value in values do out ← putValue depth out value
      return out
    | .obj fields =>
      let fields := fields.toList
      let mut out := putVar (out.push 7) fields.length
      for (key, value) in fields do
        out ← putValue depth (← putText out key) value
      return out

/-- Encode an exact Cell wire value with compact integer and length fields. -/
def encode (value : Json) : Except String ByteArray := do
  let payload ← putValue depthLimit (ByteArray.empty.push 1) value
  unless payload.size ≤ maxBytes do throw "Cell binary frame exceeds 1 MiB"
  return payload

private abbrev Decoder := StateT Nat (Except String)

private def readByte (bytes : ByteArray) : Decoder UInt8 := do
  let pos ← get
  let some byte := bytes[pos]? | throw "truncated Cell binary value"
  set (pos + 1)
  return byte

private def readVar (bytes : ByteArray) : Decoder Nat := do
  let mut value := 0
  for index in [0:10] do
    let byte := (← readByte bytes).toNat
    value := value + (byte % 128) * 128 ^ index
    if byte < 128 then
      unless value < UInt64.size && (index == 0 || byte != 0) do
        throw "invalid Cell binary integer"
      return value
  throw "invalid Cell binary integer"

private def readCount (bytes : ByteArray) : Decoder Nat := do
  let size ← readVar bytes
  unless size ≤ bytes.size - (← get) do throw "truncated Cell binary value"
  return size

private def readText (bytes : ByteArray) : Decoder String := do
  let size ← readCount bytes
  let pos ← get
  let some text := String.fromUTF8? (bytes.extract pos (pos + size))
    | throw "Cell binary text is not UTF-8"
  set (pos + size)
  return text

private def readValue (bytes : ByteArray) : Nat → Decoder Json
  | 0 => throw "Cell binary value is nested too deeply"
  | depth + 1 => do
    match ← readByte bytes with
    | 0 => return .null
    | 1 => return .bool false
    | 2 => return .bool true
    | 3 =>
      let value ← readVar bytes
      let real : Int := if value % 2 == 0 then Int.ofNat (value / 2) else -Int.ofNat (value / 2 + 1)
      return .num ⟨real, 0⟩
    | 4 =>
      let some mantissa := (← readText bytes).toInt? | throw "invalid Cell binary decimal"
      let some exponent := (← readText bytes).toNat? | throw "invalid Cell binary decimal"
      return .num ⟨mantissa, exponent⟩
    | 5 => return .str (← readText bytes)
    | 6 =>
      let size ← readCount bytes
      let mut values := #[]
      for _ in [0:size] do values := values.push (← readValue bytes depth)
      return .arr values
    | 7 =>
      let size ← readCount bytes
      let mut keys : Std.HashSet String := {}
      let mut fields := []
      for _ in [0:size] do
        let key ← readText bytes
        unless !keys.contains key do throw "duplicate Cell binary object key"
        keys := keys.insert key
        fields := (key, ← readValue bytes depth) :: fields
      return Json.mkObj fields
    | _ => throw "unknown Cell binary value tag"

/-- Decode one complete versioned value, preserving numbers without a
    floating-point conversion. Reject malformed, oversized and trailing data. -/
def decode (bytes : ByteArray) : Except String Json := do
  unless bytes.size ≤ maxBytes do throw "Cell binary frame exceeds 1 MiB"
  unless bytes[0]? == some 1 do throw "unsupported Cell binary version"
  let (value, endPos) ← (readValue bytes depthLimit).run 1
  unless endPos == bytes.size do throw "trailing bytes after Cell binary value"
  return value

private def readExact (input : IO.FS.Stream) (length : Nat) (initial : ByteArray := .empty) : IO ByteArray := do
  let mut bytes := initial
  while bytes.size < length do
    let more ← input.read (length - bytes.size).toUSize
    if more.isEmpty then throw (IO.userError "truncated Cell binary IPC frame")
    bytes := bytes ++ more
  return bytes

/-- Read a payload prefixed by its four-byte little-endian length.
    Clean EOF at a frame boundary ends the session. -/
def readFrame (input : IO.FS.Stream) : IO (Option ByteArray) := do
  let start ← input.read 4
  if start.isEmpty then return none
  let header ← readExact input 4 start
  let size := header[0]!.toNat + header[1]!.toNat * 256 +
    header[2]!.toNat * 65536 + header[3]!.toNat * 16777216
  unless 0 < size && size ≤ maxBytes do throw (IO.userError "invalid Cell binary IPC frame length")
  return some (← readExact input size)

/-- Write one bounded binary IPC frame and flush it. -/
def writeFrame (output : IO.FS.Stream) (payload : ByteArray) : IO Unit := do
  let size := payload.size
  unless 0 < size && size ≤ maxBytes do throw (IO.userError "invalid Cell binary IPC frame length")
  output.write (ByteArray.mk #[size.toUInt8, (size / 256).toUInt8,
    (size / 65536).toUInt8, (size / 16777216).toUInt8])
  output.write payload
  output.flush

/-- Exchange JSON-RPC envelopes as compact binary values with a pinned worker.
    The exact same positional codec and error rules apply as for text RPC. -/
def rpc (call : JsonCall) : IO Unit := do
  let input ← IO.getStdin
  let output ← IO.getStdout
  repeat
    let some frame ← readFrame input | break
    let request ← IO.ofExcept ((decode frame).mapError IO.userError)
    let response ← answer call request
    writeFrame output (← IO.ofExcept ((encode response).mapError IO.userError))

end System.Cell.Binary
