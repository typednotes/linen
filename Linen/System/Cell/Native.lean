/- Statically link a Cell's authenticated in-process library into a Lean program. -/
import Linen.System.Cell.Run

namespace System.Cell.Native

open Lean (Json toJson)

private def frameLimit : Nat := 64 * 1024 * 1024

/-- Identities a generated native binding checks against the consumer's codecs. -/
structure Interface where
  /-- Digest of the signed Lean contract record. -/
  contract : String
  /-- Digest of the signed wire adapter. -/
  codec : String

/-- Whether the selected contract and wire adapter match the linked Cell. -/
def Interface.matches (interface : Interface) (codecs : Codecs sig) : Bool :=
  codecs.contract.digest.hex == interface.contract && codecs.id.digest.hex == interface.codec

/-- A linked callable with a checked dependent Lean signature. -/
structure Linked (sig : Signature) where
  private mk ::
  private invoke : String → IO String
  private codecs : Codecs sig

/-- Bind an entry whose contract and codec identities have been checked by Lean. -/
def bindChecked (interface : Interface) (invoke : String → IO String) (codecs : Codecs sig)
    (_compatible : interface.matches codecs = true) : Linked sig :=
  ⟨invoke, codecs⟩

/-- Bind a trusted in-process entry point to compatible Lean codecs. Generated
    bindings supply the interface authenticated by the compiler key. -/
def bind (interface : Interface) (invoke : String → IO String) (codecs : Codecs sig) :
    IO (Linked sig) := do
  if h : interface.matches codecs = true then
    return bindChecked interface invoke codecs h
  else
    throw (IO.userError "the Lean contract or codecs do not match the linked Cell")

/-- Invoke the linked artifact in the current process and decode its response
    at the original input. The linker resolves the native symbol. -/
def Linked.call (linked : Linked sig) (input : sig.Input) : IO (Except String (sig.Output input)) := do
  let request := Worker.Rpc.request 0 (linked.codecs.encodeInput input)
  unless request.utf8ByteSize ≤ frameLimit do return .error "Cell native request exceeds 64 MiB"
  let response ← linked.invoke request
  unless response.utf8ByteSize ≤ frameLimit do return .error "Cell native response exceeds 64 MiB"
  return Worker.Rpc.reply 0 response >>= linked.codecs.decodeOutput input

/-- Adapt a checked positional Cell handler to the version 1 native entry point.
    A producer exports this `String → IO String` with a unique `linen_cell_`
    symbol and includes its code and initialization in a static library. -/
def endpoint (call : JsonCall) (request : String) : IO String := do
  let json ← IO.ofExcept ((Json.parse request).mapError IO.userError)
  return (← answer call json).compress

private def bindingModule (manifest : Manifest) (library : NativeLibrary) : String :=
  let scope := s!"CellLink.{library.symbol}"
  let literal (text : String) := (toJson text).compress
  s!"import Linen.System.Cell.Native\n\nnamespace {scope}\n\n" ++
  s!"#guard System.Platform.target == {literal manifest.runtime.target}\n" ++
  s!"#guard Lean.githash == {literal library.leanCommit}\n\n" ++
  "def interface : System.Cell.Native.Interface where\n" ++
  s!"  contract := {literal manifest.revision.contractSha256.digest.hex}\n" ++
  s!"  codec := {literal manifest.runtime.codecSha256.digest.hex}\n\n" ++
  s!"@[extern {literal library.symbol}]\nprivate opaque invoke (request : String) : IO String\n\n" ++
  "/-- Link to this Cell with a compile-time contract and codec check. -/\n" ++
  "def link (codecs : System.Cell.Codecs sig) (compatible : interface.matches codecs = true := by native_decide) :\n" ++
  "    System.Cell.Native.Linked sig :=\n" ++
  "  System.Cell.Native.bindChecked interface invoke codecs compatible\n\n" ++
  "/-- Bind the statically linked Cell to the consumer's typed codecs. -/\n" ++
  "def bind (codecs : System.Cell.Codecs sig) : IO (System.Cell.Native.Linked sig) :=\n" ++
  s!"  System.Cell.Native.bind interface invoke codecs\n\nend {scope}\n"

/-- Prepare a verified static library and its ABI binding for Lake to link
    (`libcell.a` and `Binding.lean`). The consumer independently pins the
    target, runtime and Lean contract. Linking itself is done by Lake. -/
def prepare (selection : PackageRef) (keyring : FilePath) (contract : Ref .contract)
    (destination : FilePath) : IO Unit := do
  let location ← IO.ofExcept ((selection.packageLocation).mapError IO.userError)
  let signed ← inspectPackage selection.pin keyring location
  unless signed.manifest.runtime == selection.runtime &&
      selection.runtime.target == System.Platform.target do
    throw (IO.userError "incompatible Cell native target or runtime")
  unless signed.manifest.revision.contractSha256 == contract do
    throw (IO.userError "the Lean contract does not match the linked Cell")
  let some (library, bytes) ← signed.readNativeLibrary
    | throw (IO.userError "Cell target does not provide a static library")
  unless library.leanCommit == Lean.githash do
    throw (IO.userError "Cell static library was compiled with a different Lean compiler")
  Archive.publish destination fun stage => do
    let output := stage / "link"
    IO.FS.createDir output
    IO.FS.writeBinFile (output / "libcell.a") bytes
    IO.FS.writeFile (output / "Binding.lean") (bindingModule signed.manifest library)
    return output

end System.Cell.Native
