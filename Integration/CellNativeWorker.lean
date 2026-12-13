/- The increment implementation shared by the standalone and static Cell fixtures. -/
import Linen.System.Cell.Native

namespace Integration.CellNativeWorker

open Lean (toJson fromJson?)
open System.Cell

private def increase (delta : Nat) : JsonCall := fun args => pure do
  let [value] := args | throw "expected one natural number"
  let input : Nat ← fromJson? value
  return toJson (input + delta)

/-- Positional JSON handler for the fixture's single natural number. -/
def increment : JsonCall := increase 1

/-- The native entry implementation, called after the shim initializes this module. -/
@[export linen_cell_fixture_increment_dispatch]
def native (request : String) : IO String :=
  Native.endpoint increment request

/-- A compatible replacement image with an observable change of behavior. -/
@[export linen_cell_fixture_increase_dispatch]
def replacement (request : String) : IO String :=
  Native.endpoint (increase 2) request

/-- Serve one fixture callback over the standard worker protocol. -/
def workerMain (call : JsonCall) : IO Unit := do
  let input ← IO.getStdin
  let output ← IO.getStdout
  repeat
    let line ← input.getLine
    if line.isEmpty then break
    let result ← match Lean.Json.parse line with
      | .ok request => answer call request
      | .error msg => pure (toJson (Lean.JsonRpc.Message.responseError .null .parseError msg none))
    output.putStrLn result.compress
    output.flush

end Integration.CellNativeWorker
