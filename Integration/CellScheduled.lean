/- A precompiled periodic source for the Cell subscription tests. -/
import Integration.CellNativeWorker

open Lean (fromJson? toJson)
open Control.Observable

/-- Emit tick indices every 50 ms, using a separate cursor for each subscriber. -/
def main : IO Unit :=
  Integration.CellNativeWorker.workerMain fun args => pure do
    let [clock, cursor] := args | throw "expected a clock and cursor"
    let now : Nat ← fromJson? clock
    let state : Cursor PeriodicState ← fromJson? cursor
    return toJson (periodicTurn 50 now state)
