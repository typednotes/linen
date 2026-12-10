/- The positional JSON-RPC call envelope shared by worker clients. -/
import Lean.Data.JsonRpc

namespace System.Worker.Rpc

open Lean (Json toJson fromJson?)
open Lean.JsonRpc (Message)

/-- Encode a compact JSON-RPC `call` request with positional arguments. -/
def request (id : Nat) (args : List Json) : String :=
  (toJson (Message.request (.num id) "call" (some (.arr args.toArray)))).compress

/-- Read the result for `id`, or report the worker's error or a malformed reply. -/
def reply (id : Nat) (s : String) : Except String Json := do
  let msg : Message ← Json.parse s >>= fromJson?
  match msg with
  | .response (.num n) r => if n == id then pure r else throw s!"a reply to another request: {s}"
  | .responseError _ _ message _ => throw message
  | _ => throw s!"malformed reply: {s}"

end System.Worker.Rpc
