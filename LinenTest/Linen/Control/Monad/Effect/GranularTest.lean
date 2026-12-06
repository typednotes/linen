/- Granular authority and standalone Cell runtime regression tests. -/
import Linen.Control.Monad.Effect.HTTP.Restricted
import Linen.Control.Monad.Effect.Network
import Linen.Control.Monad.Effect.PostgreSQL.Restricted
import Linen.System.Cell.Standalone
import Linen.System.Process

namespace LinenTest.Effect.Granular

open Control.Monad.Effect
open Control.Monad.Effect.FileSystem

private abbrev namesOnly : DirectoryAccess := { canList := true, names := some ["file with spaces", "link"] }
private abbrev statOnly : DirectoryAccess := { canStat := true, names := some ["file with spaces"] }

#guard namesOnly.canList && !namesOnly.canStat
#guard statOnly.canStat && !statOnly.canList
#guard !(statOnly.allows "../outside") && !(statOnly.allows "link")
#guard !(DirectoryAccess.allows {} "nested/file")

#eval show IO Unit from IO.FS.withTempDir fun root => do
  let dir := root / "working"
  IO.FS.createDir dir
  let contents := "1234567"
  IO.FS.writeFile (dir / "file with spaces") contents
  IO.FS.writeFile (dir / "hidden") "hidden"
  let outside := root / "outside"
  IO.FS.writeFile outside "target contents"
  let link ← System.Process.run "ln" #["-s", outside.toString, (dir / "link").toString] 5000
  unless link.ok do throw (IO.userError "could not create fixture symlink")
  let names ← Directory.runAt (access := namesOnly) dir (Directory.list namesOnly)
  unless names.size == 2 && names.contains "file with spaces" && names.contains "link" do
    throw (IO.userError "listing escaped its name scope")
  let entry ← if valid : statOnly.allows "file with spaces" = true then
    Directory.runAt (access := statOnly) dir (Directory.stat statOnly "file with spaces" (inScope := valid))
  else throw (IO.userError "known name was denied")
  unless entry == some ⟨"file with spaces", .file, 7⟩ do
    throw (IO.userError "incorrect file metadata")
  let entries ← CurrentDirectory.runAt dir CurrentDirectory.entries
  let some link := entries.find? (·.name == "link") | throw (IO.userError "missing link metadata")
  unless link.kind == .symlink && link.sizeBytes == outside.toString.utf8ByteSize do
    throw (IO.userError "the scan followed the symlink")

private abbrev readyURL := u!"https://example.test/health/ready"
private abbrev httpCap : HTTP.Capability := HTTP.readOnlyWeb
private def httpRule : HTTP.RequestRule :=
  { method := .GET, url := readyURL, headers := [Network.HTTP.Types.hAccept], queryFields := ["detail"] }

private def request (url : HTTP.Url) (headers : Network.HTTP.Types.RequestHeaders := [])
    (query : Network.HTTP.Types.Query := []) (body : Option ByteArray := none) :
    HTTP.HTTP httpCap Network.HTTP.Client.Response :=
  .request .GET rfl url rfl headers query body

#guard httpRule.allows (request readyURL [(Network.HTTP.Types.hAccept, "application/json")] [("detail", some "1")])
#guard !httpRule.allows (request { readyURL with secure := false })
#guard !httpRule.allows (request { readyURL with path := readyURL.path ++ ["extra"] })
#guard !httpRule.allows (request readyURL [(Network.HTTP.Types.hHost, "other.test")])
#guard !httpRule.allows (request readyURL [(Network.HTTP.Types.hAccept, "value\r\nInjected: yes")])
#guard !httpRule.allows (request readyURL [] [("unknown", none)])
#guard !httpRule.allows (request readyURL [] [] (some "payload".toUTF8))

private def allowedHTTP : Eff [HTTP.RestrictedHTTP httpCap [httpRule]] Network.HTTP.Client.Response := do
  let req := request readyURL [(Network.HTTP.Types.hAccept, "application/json")]
  if allowed : httpRule.allows req = true then
    HTTP.sendRestricted [httpRule] req (by simp [allowed])
  else pure { statusCode := Network.HTTP.Types.status404, headers := [], body := ByteArray.empty }

#eval show IO Unit from do
  let response ← HTTP.runRestrictedHTTPWith (cap := httpCap) (rules := [httpRule])
    (fun req => do
      unless req.path == "/health/ready" do throw (IO.userError "HTTP transport received a different route")
      return { statusCode := Network.HTTP.Types.status200, headers := [], body := "ready".toUTF8 }) allowedHTTP
  unless String.fromUTF8? response.body == some "ready" do throw (IO.userError "HTTP rule declined its request")

private abbrev peer : Network.Peer := ⟨.v4 (.ofParts 127 0 0 1), 5555⟩
private abbrev peers : List Network.TcpRule := [{ peer, maxSendBytes := 4, maxReceiveBytes := 2 }]
#guard Network.ResolverPolicy.allows ["example.test"] "example.test"
#guard !Network.ResolverPolicy.allows ["example.test"] "example.test.other"
#guard peers.any (·.allows peer 4 2)
#guard !peers.any (·.allows { peer with port := 5556 } 4 2)
#guard !peers.any (·.allows peer 4 3)
#guard !peers.any (·.allows peer 5 2)

#eval show IO Unit from do
  let bytes ← Network.runTCPWith (rules := peers) (fun _ _ count => pure ("ok".toUTF8.extract 0 count))
    (Network.exchange peers peer "ping".toUTF8 2 (allowed := by native_decide))
  unless String.fromUTF8? bytes == some "ok" do throw (IO.userError "incorrect TCP transport result")

private abbrev table : PostgreSQL.Table := { name := "items" }
private abbrev tenant : PostgreSQL.Cond := .eq "tenant" (.text "north")
private def dbRule : PostgreSQL.StatementRule :=
  { table, operation := .select, columns := ["title"], predicateColumns := ["tenant", "visible"],
    requiredFilter := some tenant }

#guard dbRule.allows (.select table ["title"] (some (.and tenant (.eq "visible" (.text "true")))))
#guard !dbRule.allows (.select table [] (some tenant))
#guard !dbRule.allows (.select table ["private"] (some tenant))
#guard !dbRule.allows (.select table ["title"] none)
#guard !dbRule.allows (.select table ["title"] (some (.or tenant (.eq "visible" (.text "true")))))
#guard !dbRule.allows (.select table ["title"] (some (.and tenant (.eq "private" (.text "x")))))
#guard !dbRule.allows (.delete table (some tenant))

private abbrev dbCap := PostgreSQL.readOnly "fixture" "reader"
private abbrev dbQuery : PostgreSQL.Query := .select table ["title"] (some tenant)

private def dbAction : Eff [PostgreSQL.RestrictedPostgreSQL dbCap [dbRule]] PostgreSQL.ResultSet :=
  PostgreSQL.sendRestricted (cap := dbCap) [dbRule] (.query rfl dbQuery rfl rfl) (by native_decide)

#guard (PostgreSQL.renderedBy (Restricted.expand dbAction)).map Prod.snd == [#[some "north"]]

example : System.Cell.Standalone.Supported [] := inferInstance
example : System.Cell.Standalone.Supported [CurrentDirectory] := inferInstance

end LinenTest.Effect.Granular
