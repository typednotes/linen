/- Exact HTTP route and request-field permissions layered on method and origin scopes. -/
import Linen.Control.Monad.Effect.HTTP
import Linen.Control.Monad.Effect.Restricted

namespace Control.Monad.Effect.HTTP

open Network.HTTP.Types (StdMethod HeaderName)
open Network.HTTP.Client (Request Response)

/-- One exact method and URL with separately granted headers, query fields,
    and request body size. An empty field allowlist grants no caller fields. -/
structure RequestRule where
  /-- The single allowed method. -/
  method : StdMethod
  /-- Exact scheme, hostname, port and path. -/
  url : Url
  /-- Allowed caller-supplied header names, compared case-insensitively. -/
  headers : List HeaderName := []
  /-- Allowed query parameter names. -/
  queryFields : List String := []
  /-- Maximum body size in bytes. -/
  maxBodyBytes : Nat := 0

private def asciiAlnum (c : Char) : Bool := c.toNat < 128 && c.isAlphanum

private def simpleTarget (url : Url) : Bool :=
  url.port != 0 && !url.host.isEmpty &&
    url.host.all (fun label => !label.isEmpty && label.all (fun c => asciiAlnum c || c == '-')) &&
    url.path.all (fun part => !part.isEmpty && part != "." && part != ".." &&
      part.all (fun c => asciiAlnum c || "-._~".contains c))

private def safeHeader (header : HeaderName × String) : Bool :=
  let name := header.1.original
  !name.isEmpty && name.all (fun c => asciiAlnum c || c == '-') &&
    !["host", "connection", "content-length", "transfer-encoding", "upgrade", "te", "trailer",
      "proxy-authorization", "expect"].contains header.1.foldedCase &&
    header.2.all (fun c => 32 ≤ c.toNat && c.toNat != 127)

/-- Whether a request satisfies one exact route and all of its field limits. -/
def RequestRule.allows {cap : Capability} (rule : RequestRule) {α : Type} : HTTP cap α → Bool
  | .request method _ url _ headers query body =>
    rule.method == method && rule.url == url && simpleTarget url &&
    headers.all (fun field => safeHeader field && rule.headers.contains field.1) &&
    query.all (fun field => rule.queryFields.contains field.1) &&
    (body.map ByteArray.size).getD 0 ≤ rule.maxBodyBytes

/-- A scoped HTTP effect whose requests must also match an exact request rule. -/
abbrev RestrictedHTTP (cap : Capability) (rules : List RequestRule) :=
  Restricted (base := HTTP cap) (fun _ request => rules.any (·.allows request))

/-- Send a method- and origin-scoped request that also satisfies a request rule. -/
def sendRestricted {cap : Capability} {effects : List (Type → Type)} {α : Type}
    (rules : List RequestRule) [Data.OpenUnion.Member (RestrictedHTTP cap rules) effects]
    (request : HTTP cap α) (allowed : rules.any (·.allows request) = true := by decide) : Eff effects α :=
  send (effs := effects) (eff := RestrictedHTTP cap rules) (.request request allowed)

/-- Interpret the refined requests with the existing HTTP transport seam. -/
def runRestrictedHTTPWith {cap : Capability} {rules : List RequestRule} {α : Type}
    (send : Request → IO Response) (action : Eff [RestrictedHTTP cap rules] α) : IO α :=
  runHTTPWith cap send (Restricted.expand action)

/-- Issue one admitted HTTP request per effect using the ordinary transport. -/
def runRestrictedHTTP {cap : Capability} {rules : List RequestRule} {α : Type}
    (action : Eff [RestrictedHTTP cap rules] α) : IO α :=
  runRestrictedHTTPWith sendOnce action

end Control.Monad.Effect.HTTP
