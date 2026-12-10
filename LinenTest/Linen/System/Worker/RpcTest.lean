import Linen.System.Worker.Rpc

open System.Worker.Rpc

-- The shared protocol retains positional arguments and matches successful replies by ID.
#guard request 7 [(1 : Nat), "a"] ==
  "{\"id\":7,\"jsonrpc\":\"2.0\",\"method\":\"call\",\"params\":[1,\"a\"]}"
#guard (reply 7 "{\"jsonrpc\":\"2.0\",\"id\":7,\"result\":42}").toOption ==
  some (Lean.toJson (42 : Nat))
#guard (reply 7 "{\"jsonrpc\":\"2.0\",\"id\":8,\"result\":42}") matches .error _
