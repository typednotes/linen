/- A precompiled Nat → Nat worker for the CLI and graph example. -/
import Integration.CellNativeWorker

open Lean (toJson)
open System.Cell

/-- Increment a natural number over the positional JSON-RPC protocol. -/
def main : IO Unit := do
  let call := Integration.CellNativeWorker.increment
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
