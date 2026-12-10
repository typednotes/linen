/- The increment implementation shared by the standalone and static Cell fixtures. -/
import Linen.System.Cell.Native

namespace Integration.CellNativeWorker

open Lean (toJson fromJson?)
open System.Cell

/-- Positional JSON handler for the fixture's single natural number. -/
def increment : JsonCall := fun args => pure do
  let [value] := args | throw "expected one natural number"
  let input : Nat ← fromJson? value
  return toJson (input + 1)

/-- The native entry implementation, called after the shim initializes this module. -/
@[export linen_cell_fixture_increment_dispatch]
def native (request : String) : IO String :=
  Native.endpoint increment request

end Integration.CellNativeWorker
