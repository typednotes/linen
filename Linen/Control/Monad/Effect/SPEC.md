# Granular external effects

- **S1. Directory access.** `Directory access` separates enumeration from
  inspecting one entry. The host chooses the directory. An optional exact
  basename allowlist filters enumeration and constrains inspection. Names
  that can delegate path handling are rejected. Inspection returns file type
  and size without opening file contents or following the final symlink.
  A missing entry returns `none`. File contents, writes, and removals are
  still governed by the separate `FileSystem` effect.
- **S2. Network access.** `Resolve policy` grants individual host lookups.
  `TCP rules` opens only numeric IP addresses and ports named in its rules.
  A rule bounds sent bytes and one received chunk separately. The handler
  owns each connection, closes it when the operation ends, and returns data
  without exposing a socket. Resolution produces address information, not
  evidence of permission to connect.
- **S3. HTTP request access.** `RestrictedHTTP` intersects existing method and
  origin scopes with an exact method and URL, an allowlist of header and
  query field names, and a request body limit. URLs use simple path segments.
  Request headers may not override routing or framing. The standard runner
  issues one request per call through the existing client. The transport
  supplied to the alternative interpreter comes from the trusted host.
- **S4. PostgreSQL statement access.** `RestrictedPostgreSQL` intersects the
  database, role, operation and table capability with rules for projected,
  assigned and predicate columns. Projection must be explicit. A rule can
  require a condition to appear as a conjunct of `WHERE`. The existing
  parameterized renderer and connection settings apply. PostgreSQL grants
  and row-level security govern permissions outside the statement's shape,
  including triggers, views, and effects of database functions.
- **S5. Composition.** Use the narrowed effect row for a computation that
  requires these guarantees. A host runs the row through the corresponding
  interpreter. The standard standalone Cell worker admits the empty row,
  the current-directory metadata row and the bounded random row.
- **S6. Random choice.** `Random.index last` requests an index between zero
  and the inclusive `UInt32` bound `last`. Its `Fin` result carries the range
  proof. The default handler reads fresh system entropy, rejects words in the
  incomplete final bucket to avoid modulo bias, and propagates entropy errors.
