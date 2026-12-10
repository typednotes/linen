/- Operate on admitted native cell workers without recompiling. -/
import Linen.System.Cell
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
