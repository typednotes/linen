/- A precompiled Nat → Nat worker for the CLI and graph example. -/
import Linen.System.Cell.Run

open Lean (toJson fromJson?)
open System.Cell

/-- Increment a natural number over the positional JSON-RPC protocol. -/
def main : IO Unit := do
  let call : JsonCall := fun args => pure do
    let [value] := args | throw "expected one natural number"
    let input : Nat ← fromJson? value
    return toJson (input + 1)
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
