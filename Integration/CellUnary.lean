/- A precompiled Nat → Nat worker for the CLI and graph example. -/
import Integration.CellNativeWorker

/-- Increment a natural number over the positional JSON-RPC protocol. -/
def main : IO Unit :=
  Integration.CellNativeWorker.workerMain Integration.CellNativeWorker.increment
