/- Operate on admitted native cell workers without recompiling. -/
import Linen.System.Cell
import Linen.Control.Observable
import Lean.Data.JsonRpc

namespace System.Cell

open Lean (Json FromJson ToJson toJson fromJson?)
open Lean.JsonRpc (Message)
open System (FilePath)

/-- Operator selection of an exact signed worker and its independent runtime profile. -/
structure PackageRef where
  location : String
  pin : Ref .manifest
  runtime : Runtime
  deriving ToJson, FromJson

/-- Interpret HTTPS locations with the cell URL validator; other paths are local. -/
def PackageRef.packageLocation (p : PackageRef) : Except String Location := do
  if p.location.startsWith "https://" then return .https (← HttpsBase.check p.location)
  if p.location.isEmpty || p.location.contains '\x00' || (p.location.splitOn "://").length > 1 then
    throw "expected a .cell file, package directory, or HTTPS URL"
  return .local ⟨p.location⟩

/-- Admit this package for a host runtime. A package for a different target is inspectable only. -/
def PackageRef.openLocal (p : PackageRef) (keyring : FilePath) : IO Verified := do
  unless p.runtime.target == System.Platform.target do
    throw (IO.userError s!"expected worker target {System.Platform.target}, got {p.runtime.target}")
  openPackage {pin := p.pin, runtime := p.runtime, keyring}
    (← IO.ofExcept (p.packageLocation.mapError IO.userError))

/-- Load an exact worker, including from `.cell`, and check the Lean contract
    and codec IDs before any worker process is started. -/
def PackageRef.openTyped (p : PackageRef) (keyring : FilePath) (codecs : Codecs sig) :
    IO (Loaded sig) := do
  let package ← p.openLocal keyring
  package.bind codecs

/-- A scoped positional JSON function backed by a verified worker. -/
abbrev JsonCall := List Json → IO (Except String Json)

/-- Decode a scheduled source's turn and reject a deadline that would spin
    without advancing the caller's clock. -/
def scheduledStep (now : Nat) (result : Json) : Except String (Control.Observable.Step Json Json) := do
  let step ← fromJson? result
  unless now < step.nextCallAt do throw "a scheduled Cell must return a future nextCallAt"
  return step

/-- Drive a subscription using the caller's transport. `wait` receives the
    remaining delay and returns false on cancellation. It can wake early for
    heartbeats; the monotonic clock still gates each worker turn. -/
def followWith [Monad m] [MonadLiftT IO m] (call : JsonCall) (args : List Json)
    (emit : Json → m Unit) (wait : Nat → m Bool) : m Unit := do
  let start ← (IO.monoMsNow : IO Nat)
  let mut cursor : Control.Observable.Cursor Json := .start
  let mut wake := 0
  repeat
    let remaining := wake - ((← (IO.monoMsNow : IO Nat)) - start)
    unless ← wait remaining do return ()
    let now := (← (IO.monoMsNow : IO Nat)) - start
    if now < wake then continue
    let result ← call (args ++ [toJson now, toJson cursor])
    let step ← IO.ofExcept ((result >>= scheduledStep now).mapError IO.userError)
    for value in step.values do emit value
    cursor := .resume step.state
    wake := step.nextCallAt

/-- Follow a scheduled Cell until the consumer stops or a call fails. The
    clock is monotonic milliseconds since subscription. -/
def follow (call : JsonCall) (args : List Json) (emit : Json → IO Unit) : IO Unit :=
  followWith call args emit fun remaining => do
    if remaining > 0 then IO.sleep (min remaining 60000).toUInt32
    return true

/-- Answer one worker JSON-RPC `call` envelope using the caller-selected function. -/
def answer (call : JsonCall) (input : Json) : IO Json := do
  match (fromJson? input : Except String Message) with
  | .error msg => return toJson (Message.responseError .null .invalidRequest msg none)
  | .ok (.request id "call" (some (.arr args))) =>
    let result ← try call args.toList catch error => pure (.error (toString error))
    return toJson (match result with
      | .ok value => Message.response id value
      | .error msg => Message.responseError id .invalidParams msg none)
  | .ok (.request id "call" _) =>
    return toJson (Message.responseError id .invalidParams "expected positional parameters" none)
  | .ok (.request id _ _) => return toJson (Message.responseError id .methodNotFound "expected call" none)
  | .ok _ => return toJson (Message.responseError .null .invalidRequest "expected a request" none)

end System.Cell
