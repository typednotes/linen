/- Linen's operator CLI for inspecting and running precompiled cells. -/
import Linen.System.Cell.Reactive
import Linen.System.Cell.Signature
import Linen.System.Cell.Native
import Linen.System.Cell.Binary
import Std.Http

namespace System.Cell.Cli

open Lean (Json FromJson toJson fromJson?)
open System (FilePath)

private def get {α} (result : Except String α) : IO α := IO.ofExcept (result.mapError IO.userError)

private def readConfig [FromJson α] (path : String) : IO α := do
  let bytes ← System.Process.readBounded (← IO.FS.Handle.mk ⟨path⟩ .read) (4 * 1024 * 1024)
  let some text := String.fromUTF8? bytes | throw (IO.userError "expected a UTF-8 configuration file")
  get (Json.parse text >>= fromJson?)

-- stdin is a sequence of bounded JSON lines. Preserve both the integer and decimal wire formats.
private def readLine (input : IO.FS.Stream) : IO (Option String) := do
  let mut bytes := ByteArray.empty
  repeat
    let byte ← input.read 1
    if byte.isEmpty then
      if bytes.isEmpty then return none else break
    if byte[0]! == 10 then break
    unless bytes.size < 1024 * 1024 do throw (IO.userError "input line exceeds 1 MiB")
    bytes := bytes.push byte[0]!
  let some line := String.fromUTF8? bytes | throw (IO.userError "input is not UTF-8")
  return some line

private inductive StreamMode where
  | value | args | rpc

private def stream (mode : StreamMode) (call : JsonCall) : IO Unit := do
  let input ← IO.getStdin
  let out ← IO.getStdout
  repeat
    let some line ← readLine input | break
    if line.trimAscii.isEmpty then continue
    let result ← match mode with
      | .rpc => match Json.parse line with
        | .ok value => answer call value
        | .error msg => pure (toJson (Lean.JsonRpc.Message.responseError .null .parseError msg none))
      | .value => get (← call [← get (Json.parse line)])
      | .args =>
        let values ← get (Json.parse line >>= (·.getArr?))
        get (← call values.toList)
    out.putStrLn result.compress
    out.flush

private def followStdout (call : JsonCall) (args : List Json) : IO Unit := do
  let out ← IO.getStdout
  follow call args fun value => do
    out.putStrLn value.compress
    out.flush

private def followLocal (workerPath : String) (args : List Json) : IO Unit := do
  let worker ← System.Worker.spawn workerPath
  try
    followStdout (fun params => do
      let request ← get (System.Worker.Line.check (System.Worker.Rpc.request 1 params))
      return System.Worker.Rpc.reply 1 (← worker.call request 30000)) args
  finally
    worker.stop

open Std Async Http Server in
private structure CellHttp where
  call : JsonCall
  package : Verified

open Std Async Http Server in
private def jsonResponse (status : Status) (json : Json) : Async (Response Body.Any) := do
  let response ← (Response.new |>.status status).json json.compress
  return (response : Response Body.Any)

open Std Async Http Server in
private def errorResponse (status : Status) (error : String) : Async (Response Body.Any) :=
  jsonResponse status (Json.mkObj [("error", toJson error)])

open Std Async Http Server in
private def notFound : Async (Response Body.Any) := do
  let response ← Response.notFound.text "not found"
  return (response : Response Body.Any)

open Std Async Http Server in
private def binaryResponse (self : CellHttp) (body : Body.Stream) : ContextAsync (Response Body.Any) := do
  let input ← try Binary.decode <$> (body.readAll (maximumSize := some Binary.maxBytes.toUInt64))
    catch _ => pure (.error "binary request exceeds 1 MiB or is unreadable")
  match input with
  | .error error => errorResponse .badRequest error
  | .ok input =>
    let result ← answer (fun args => dispatch self.package.pin args self.call) input
    match Binary.encode result with
    | .error error => errorResponse .internalServerError error
    | .ok bytes => do
      let response ← (Response.new |>.header! "Content-Type" Binary.mediaType).fromBytes bytes
      return (response : Response Body.Any)

open Std Async Http Server in
private def eventStream (package : Verified) (args : List Json) : Async (Response Body.Any) := do
  let response ← (Response.new
    |>.header! "Content-Type" "text/event-stream"
    |>.header! "Cache-Control" "no-cache").stream fun stream => do
      let send (line : String) := stream.send (Chunk.ofByteArray line.toUTF8)
      send ": subscribed\n\n"
      try
        package.withJsonCall fun call =>
          followWith call args (fun value => send s!"data: {value.compress}\n\n") fun remaining => do
            if ← stream.isClosed then return false
            if remaining > 0 then Async.sleep (.ofNat (min remaining 5000))
            if ← stream.isClosed then return false
            if remaining > 5000 then send ": keep-alive\n\n"
            return true
      catch error =>
        unless ← stream.isClosed do
          let data := Json.mkObj [("error", toJson (toString error))]
          send s!"event: error\ndata: {data.compress}\n\n"
  return (response : Response Body.Any)

open Std Async Http Server in
private instance : Handler CellHttp where
  onRequest self req := do
    match req.line.method, toString req.line.uri with
    | .get, "/health" => return ← jsonResponse .ok (Json.mkObj [("pin", toJson self.package.pin)])
    | .post, "/binary" => binaryResponse self req.body
    | .post, path =>
      unless path == "/call" || path == "/invoke" || path == "/stream" do
        return ← notFound
      let parsed ← try
        pure (Json.parse (← req.body.readAll (maximumSize := some (1024 * 1024))))
        catch _ => pure (.error "request body exceeds 1 MiB or is unreadable")
      match parsed with
      | .error msg => return ← errorResponse .badRequest msg
      | .ok input =>
        if path == "/call" then
          return ← jsonResponse .ok (← answer (fun args => dispatch self.package.pin args self.call) input)
        match input.getArr? with
        | .error _ => return ← errorResponse .badRequest "expected positional argument array"
        | .ok args =>
          if path == "/stream" then return ← eventStream self.package args.toList
          let result ← try self.call args.toList catch error => pure (.error (toString error))
          match result with
          | .ok value => return ← jsonResponse .ok value
          | .error msg => return ← errorResponse .badRequest msg
    | _, _ => return ← notFound

open Std Async Http Server in
private def serve (p : Verified) (port : UInt16) : IO Unit :=
  p.withJsonCall fun call => Std.Async.Async.block do
    let addr : Std.Net.SocketAddress := .v4 ⟨.ofParts 127 0 0 1, port⟩
    let server ← Std.Http.Server.serve addr (CellHttp.mk call p)
    let actual := match server.localAddr with
      | some (.v4 address) => address.port.toNat
      | _ => 0
    IO.eprintln s!"linen cell listening on 127.0.0.1:{actual}"
    server.waitShutdown

private def usage : String :=
  "Usage: linen cell COMMAND\n\n" ++
  "  pack KEYRING FINGERPRINT OUT.cell SELECTION.json [...]\n" ++
  "                                          Verify and sign one release archive for all selected targets\n" ++
  "  unpack KEYRING SELECTION.json NEW_DIR Verify and unpack a signed .cell archive\n" ++
  "  link KEYRING SELECTION.json CONTRACT_SHA256 NEW_DIR\n" ++
  "                                          Prepare a verified Lean native library and binding\n" ++
  "  inspect KEYRING SELECTION.json [...]   Print authenticated manifests for any target\n" ++
  "  verify KEYRING SELECTION.json [...]    Verify the compiled payload and any attached Lake project\n" ++
  "  records KEYRING SELECTION.json         Read authenticated intent, constraints and contract\n" ++
  "  signature KEYRING SELECTION.json [--json] [--checked-source]\n" ++
  "                                          Print an expanded Lean type without running the Cell\n" ++
  "  run KEYRING SELECTION.json             Pipe one JSON value per line into a unary cell\n" ++
  "  exec KEYRING SELECTION.json '[ARGS]'   Run once with a positional JSON array\n" ++
  "  args KEYRING SELECTION.json            Pipe a positional JSON array per line\n" ++
  "  rpc KEYRING SELECTION.json             Exchange newline-delimited JSON-RPC call messages\n" ++
  "  binary-rpc KEYRING SELECTION.json      Exchange length-prefixed binary RPC over stdio\n" ++
  "  exec-dynamic KEYRING SELECTION.json CONTRACT_SHA256 '[ARGS]'\n" ++
  "                                          Hot-load and call a signed Cell shared library\n" ++
  "  follow KEYRING SELECTION.json '[ARGS]' Follow a scheduled Cell from a signed package\n" ++
  "  follow-local WORKER '[ARGS]'          Follow a local scheduled Cell until stopped\n" ++
  "  serve KEYRING SELECTION.json [PORT]    Serve JSON, /binary and /stream on loopback (default 8080)\n" ++
  "  graph KEYRING PLAN.json EVENTS.json    Run a reactive graph of precompiled cells\n\n" ++
  "Selections supply location, exact pin and runtime. Local paths may name a .cell file.\n" ++
  "Use lake env with signature so Lean can find the compiled modules. --checked-source\n" ++
  "reads the declaration from your locally compiled, pinned source checkout.\n" ++
  "Example: printf '4\\n' | linen cell run trust.gpg increment.json\n"

private def signatureHelp : String :=
  "Usage: linen cell signature KEYRING SELECTION.json [--json] [--checked-source]\n\n" ++
  "Print the authenticated Cell's expanded Lean type without starting the worker.\n" ++
  "  --json            Output plain text and UTF-8 highlight ranges as JSON.\n" ++
  "  --checked-source  Resolve the manifest's declaration in the locally compiled,\n" ++
  "                    pinned checkout, for aliases not present in the archive.\n\n" ++
  "Run under lake env. Terminal colors respect NO_COLOR.\n" ++
  "Example: lake env linen cell signature trust.gpg increment.json --json\n"

private def packHelp : String :=
  "Usage: linen cell pack KEYRING FINGERPRINT OUT.cell SELECTION.json [...]\n\n" ++
  "Package one release from one to eight local compiler output directories.\n" ++
  "The first directory supplies the shared records and optional source/ tree.\n" ++
  "The fingerprint selects the compiler key that signs manifest.toml.\n" ++
  "Example: linen cell pack trust.gpg \"$COMPILER_FINGERPRINT\" inc.cell arm64.json amd64.json\n"

private def linkHelp : String :=
  "Usage: linen cell link KEYRING SELECTION.json CONTRACT_SHA256 NEW_DIR\n\n" ++
  "Verify the selected target's signed static library, exact host target,\n" ++
  "Lean compiler revision and expected Lean contract digest. Write Binding.lean\n" ++
  "and libcell.a for Lake to link into a Lean executable.\n" ++
  "Example: linen cell link trust.gpg inc.json \"$INC_CONTRACT_SHA256\" Linked\n"

private def execHelp : String :=
  "Usage: linen cell exec KEYRING SELECTION.json '[ARGS]'\n\n" ++
  "Execute one positional JSON call with the selected, verified worker.\n" ++
  "Example: linen cell exec trust.gpg inc.json '[41]'\n"

private def followHelp : String :=
  "Usage: linen cell follow-local WORKER '[ARGS]'\n\n" ++
  "Start a trusted local Cell executable. Append the monotonic clock and cursor to ARGS\n" ++
  "on each call. Print one JSON value per emission. Press Ctrl-C to stop.\n" ++
  "Example: linen cell follow-local .lake/build/bin/cell-worker '[]'\n"

private def serveHelp : String :=
  "Usage: linen cell serve KEYRING SELECTION.json [PORT]\n\n" ++
  "Bind to 127.0.0.1 (port 8080 by default). POST /invoke takes positional JSON;\n" ++
  "/call and /binary take pinned RPC messages. POST /stream takes positional JSON\n" ++
  "for a scheduled Cell and returns a live event stream until disconnected.\n" ++
  "Example: linen cell serve trust.gpg scheduled.json 8080\n"

private def operator (keyring : String) (selection : String) : IO Verified := do
  let p : PackageRef ← readConfig selection
  p.openLocal ⟨keyring⟩

private def inspect (keyring : String) (selection : String) : IO Attested := do
  let p : PackageRef ← readConfig selection
  inspectPackage p.pin ⟨keyring⟩ (← get p.packageLocation)

private def archiveInput (selection : String) : IO (Ref .manifest × FilePath) := do
  let package : PackageRef ← readConfig selection
  let .local path ← get package.packageLocation | throw (IO.userError "use a local package path")
  return (package.pin, path)

/-- The standalone cell subcommands keep stdout exclusively for response data. -/
def main (args : List String) : IO UInt32 := do
  try
    match args with
    | [] | ["-h"] | ["--help"] => IO.print usage
    | ["pack", "--help"] | ["pack", "-h"] => IO.print packHelp
    | ["link", "--help"] | ["link", "-h"] => IO.print linkHelp
    | ["exec", "--help"] | ["exec", "-h"] => IO.print execHelp
    | ["exec-dynamic", "--help"] | ["exec-dynamic", "-h"] =>
      IO.print ("Usage: linen cell exec-dynamic KEYRING SELECTION.json CONTRACT_SHA256 '[ARGS]'\n\n" ++
        "Verify and load the selected shared library in this process, then call it once.\n" ++
        "Example: linen cell exec-dynamic trust.gpg inc.json \"$CONTRACT_SHA256\" '[41]'\n")
    | ["follow", "--help"] | ["follow", "-h"] =>
      IO.print ("Usage: linen cell follow KEYRING SELECTION.json '[ARGS]'\n\n" ++
        "Follow a signed scheduled Cell, emitting one JSON value per line until stopped.\n" ++
        "Example: linen cell follow trust.gpg scheduled.json '[]'\n")
    | ["binary-rpc", "--help"] | ["binary-rpc", "-h"] =>
      IO.print ("Usage: linen cell binary-rpc KEYRING SELECTION.json\n\n" ++
        "Exchange versioned binary RPC frames over stdin and stdout (up to 1 MiB each).\n" ++
        "Example: linen cell binary-rpc trust.gpg inc.json < requests.bin > replies.bin\n")
    | ["serve", "--help"] | ["serve", "-h"] => IO.print serveHelp
    | ["follow-local", "--help"] | ["follow-local", "-h"] => IO.print followHelp
    | ["follow-local", worker, args] =>
      followLocal worker (← get (Json.parse args >>= (·.getArr?))).toList
    | "pack" :: keyring :: fingerprint :: output :: first :: rest =>
      packArchive ⟨keyring⟩ fingerprint ⟨output⟩ (← (first :: rest).mapM archiveInput)
    | ["unpack", keyring, selection, output] =>
      let (pin, path) ← archiveInput selection
      unpackArchive pin ⟨keyring⟩ path ⟨output⟩
    | ["link", keyring, selection, contract, output] =>
      let package : PackageRef ← readConfig selection
      Native.prepare package ⟨keyring⟩ ⟨← get (Digest.check contract)⟩ ⟨output⟩
    | ["exec-dynamic", keyring, selection, contract, args] =>
      let values ← get (Json.parse args >>= (·.getArr?))
      let package : PackageRef ← readConfig selection
      let call ← Native.openDynamic package ⟨keyring⟩ ⟨← get (Digest.check contract)⟩
      IO.println (← get (← call values.toList)).compress
    | "inspect" :: keyring :: first :: rest =>
      let variants ← (first :: rest).mapM fun selection => do
        let p ← inspect keyring selection
        return Json.mkObj [("pin", toJson p.pin), ("manifest", toJson p.manifest)]
      IO.println (toJson variants).compress
    | "verify" :: keyring :: first :: rest =>
      let verified ← (first :: rest).mapM fun selection => do
        let p ← inspect keyring selection
        let bytes ← p.verifyPayload
        return Json.mkObj [("pin", toJson p.pin), ("target", toJson p.manifest.runtime.target),
          ("bytes", toJson bytes)]
      IO.println (toJson verified).compress
    | ["records", keyring, selection] =>
      IO.println (← (← inspect keyring selection).readRecords).compress
    | ["signature", "--help"] | ["signature", "-h"] => IO.print signatureHelp
    | "signature" :: keyring :: selection :: flags =>
      unless flags.all (fun flag => flag == "--json" || flag == "--checked-source") do
        throw (IO.userError "signature accepts only --json and --checked-source")
      let document ← SignatureView.extract (← inspect keyring selection) (flags.contains "--checked-source")
      if flags.contains "--json" then IO.println (toJson document).compress
      else IO.println (document.terminal (← System.Console.Ansi.wanted))
    | ["serve", keyring, selection] => serve (← operator keyring selection) 8080
    | ["exec", keyring, selection, args] =>
      let values ← get (Json.parse args >>= (·.getArr?))
      (← operator keyring selection).withJsonCall fun call => do
        IO.println (← get (← call values.toList)).compress
    | ["follow", keyring, selection, args] =>
      let values ← get (Json.parse args >>= (·.getArr?))
      (← operator keyring selection).withJsonCall fun call => followStdout call values.toList
    | ["binary-rpc", keyring, selection] =>
      (← operator keyring selection).withJsonCall Binary.rpc
    | [mode, keyring, selection] =>
      let mode ← get (match mode with
        | "run" => .ok StreamMode.value | "args" => .ok .args | "rpc" => .ok .rpc
        | _ => .error "expected run, args or rpc")
      (← operator keyring selection).withJsonCall (stream mode)
    | ["serve", keyring, selection, text] =>
      let port ← get (match text.toNat? with
        | some n => if n ≤ 65535 then .ok n.toUInt16 else .error "invalid port"
        | none => .error "invalid port")
      serve (← operator keyring selection) port
    | ["graph", keyring, plan, events] =>
      let plan : ReactivePlan ← readConfig plan
      IO.println (← plan.run (← readConfig events) ⟨keyring⟩).compress
    | _ => IO.eprint usage; return 2
    return 0
  catch error =>
    IO.eprintln s!"linen cell: {error}"
    return 1

end System.Cell.Cli
