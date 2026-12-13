# Precompiled Lean cells

- **S1. Identity.** The manifest binds typed references to immutable
  intent, platform policy, contract and pinned Git source. A distinct build
  key covers admitted source, wrapper and codecs, transitive dependencies,
  link inputs and the runtime profile. The manifest records the executable
  digest and length. Unknown manifest versions and invalid coordinates are
  rejected.
- **S2. Admission.** A caller supplies the manifest pin, runtime and codec
  profile, and compiler keyring independently of the package. Admission
  verifies the detached OpenPGP signature over the exact UTF-8 manifest,
  then verifies the payload length and SHA-256. The manifest and signature
  are each limited to 64 KiB and the executable to 128 MiB. Local reads
  use fixed filenames in a caller-controlled directory. HTTPS reads use
  fixed paths, TLS verification, bounded I/O and no redirect following.
- **S3. Typed calls.** A Lean signature has ordered input, input-indexed
  output and an effect row. The compiler-side adapter decodes the input
  before interpreting the program. The caller pins the contract and codec
  identities and decodes with its original input, reconstructing dependent
  witnesses where needed. Invalid wire values return a decoding error.
- **S4. Execution.** The local interpreter writes the retained, verified
  bytes to its private directory and starts a bounded JSON-RPC worker.
  One scope supports repeated calls and reaps the worker on exit. A
  separate scope starts a fresh worker from the same admitted bytes.
  A trusted HTTPS worker must match the manifest pin and wire version
  on each request and response. Both transports execute existing code
  without compiling or evaluating Lean source at call time.
- **S5. Trust and effects.** The compiler signer attests the checked
  source, wrapper, audit and artifact correspondence. Lun supplies the
  process isolation, loaded identity for remote dispatch, effect
  interpreter and invocation authority. A manifest is metadata and
  carries no credentials, warrants, state, or authority. A local
  executable uses the host's provisioned runtime libraries.
- **S6. Semantic releases.** A compiler may add a signed `release` object
  with a project-scoped name and a canonical SemVer 2.0.0 version. Numeric
  components and prerelease identifiers follow SemVer precedence. Build
  metadata is part of exact equality and is ignored in precedence. Naming
  a release changes the manifest pin while preserving the native build key.
  Existing v2 manifests keep their encoding and can still be opened by pin.
- **S7. Resolution.** An in-memory catalog accepts manifests authenticated
  with independently supplied pins and project-authorized compiler keys.
  Each name and SemVer precedence has one exact version, revision, and
  dependency declaration, with one pin per full runtime profile.
  Re-registering an identical pin is
  idempotent. Resolution selects an exact version or the highest compatible
  stable version with the caller's exact runtime, Lean contract, and policy.
  Catalog insertion and lookup scan the entries once. The caller persists
  the selected pin and verifies and opens the worker by that pin. Persistence,
  project authorization, and deciding whether a change merits a major,
  minor, or patch bump belong to the host and publisher.
- **S8. Dependency declarations.** A named release with dependencies uses
  manifest format 3. Each edge pins the dependency name, SemVer requirement,
  Lean contract, approved policy, codec, runtime ABI, and audit version.
  Dependencies inherit the parent's exact target and toolchain. The compiler
  signs the canonical name-ordered declarations. Duplicate and self
  dependencies fail. Format 2 carries no dependencies. The single-package
  execution API refuses dependency manifests.
- **S9. Dependency resolution.** Given one or more authorized root queries,
  the resolver selects one compatible variant per reachable name. It tries
  candidates in descending SemVer precedence and backtracks on conflicts.
  Missing variants, incompatible requirements, and cycles fail resolution.
  The version 1 JSON lock lists exact signed manifests in dependency-first
  order and can itself be pinned. The search is exhaustive over the finite
  catalog and may take exponential time when many alternatives conflict.
- **S10. Locked admission.** Before returning a runnable closure, replay
  checks the expected lock pin, root constraints, all signed manifests and
  dependency edges, and the size and digest of every distinct worker. Replay
  uses exact pins and does not resolve ranges. Identical worker bytes are
  retained once and counted once against the configurable closure budget
  (512 MiB by default). The host makes typed calls from its checked plan and
  supplies fresh invocation authority. Compiled dependencies and native
  system libraries are accounted for in the build key and runtime profile.
- **S11. Worker scaffold.** The standalone project plan pins Linen to an exact
  commit and selects the caller's Lean toolchain. It supplies Lake files,
  an ignore rule, and a standard JSON-RPC stdio wrapper. The wrapper admits
  pure computations, read-only current-directory metadata and bounded random
  choices. Existing incompatible scaffold files cause refusal, existing ignore
  rules are preserved, and an identical scaffold needs no edits. The host
  supplies scoped reads and applies the plan. The author supplies the typed
  contract, codecs, and implementation at the two standard source paths.
- **S12. Inspection and portable invocation.** Inspection verifies the signed
  manifest across targets, can check compiled payload bytes, and checks attached
  authoring records against the signed intent, policy and contract digests.
  The CLI accepts JSON values, positional argument arrays or JSON-RPC over
  bounded input lines. HTTP serves positional JSON and pinned JSON-RPC on
  loopback. Execution uses an independently selected, host-target runtime and
  retains admitted bytes until its worker closes.
- **S13. Precompiled reactive graphs.** Operator plans bind named functions to
  exact packages or to releases in an independently pinned admitted closure.
  All placements are admitted before graph evaluation. A run reuses scoped
  worker processes and retains its exact selections. The next run can load a
  new plan without compiling. Observable edges carry JSON values with worker
  codec validation. The runner preserves exact numeric event and result values.
- **S14. Semantic contract.** `Contract` extends a call shape with an arbitrary
  Lean precondition on the input and a postcondition on each successful result
  at that input. `Contract.signature` requires a precondition witness in every
  input and a postcondition witness in every result. It preserves the shape's
  input-indexed result type and declared effect row. `Contract.Run` is the
  implementation type of that signature. The input decoder must construct the
  precondition witness before the interpreter is invoked. The typed result
  decoder must reconstruct the postcondition witness at the original input.
  The predicates need no global decidability assumption. The codec author
  provides a check or proof from a certificate that the decoder can verify.
  Existing signatures and manifest and transport formats continue to work.
- **S15. Standard wire codecs.** `ArgumentCodec` maps Lean values to a fixed
  number of positional JSON arguments. `none`, `one`, and `pair` describe
  empty, singleton, and concatenated layouts. `refine` validates a decoded
  input before constructing a subtype witness. `Codecs.ofJson` uses Lean
  instances for ordinary results, while `withArguments` accepts an
  input-indexed result decoder. The boundary rejects the wrong arity
  before decoding any typed argument.
- **S16. Release archive.** A `.cell` uses an indexed ZIP layout, with signed
  `manifest.toml` format 1 or 2, common intent, constraints, executable signature,
  and Lean system specification, and one to eight distinct targets. All
  variants agree on release, revision, dependencies and shared digests.
  The manifest maps targets to `workers/<ordinal>`, records their exact
  runtime profiles and digests, and reconstructs the canonical variant
  manifest pins used by callers and dependency locks. Packing checks those
  pins and compiler signatures on its inputs and signs the entire release.
  The reader checks the central directory against the signed member list,
  reads bounded members by exact name, and never extracts ZIP paths.
  Unpacking verifies every variant and shared attachment before publishing
  the staged output. Execution verifies the selected variant's payload
  without reading other workers or source.
- **S17. Expanded signature view.** The checker unfolds exposed project
  definitions in a declaration type and preserves library dependencies,
  dependent binders and effect rows. It refuses project names lacking an
  inlineable definition. Package inspection authenticates the manifest
  and signature record, interprets only plain type syntax in the trusted
  library environment, and never starts the worker. A local compiled
  declaration can supply the definitions absent from a package record.
   Plain text and highlighted UTF-8 byte ranges describe the same Lean type.
- **S18. Optional Lake source.** The compiler binds a deterministic archive
  member (`source.bundle`) by SHA-256. It stores sorted project-relative paths
  and exact regular-file bytes, including the root Lake configuration and
  `lean-toolchain`. Snapshots omit `.git` and `.lake`; links and special files
  are rejected. The attachment is limited to 64 MiB with a 1 MiB index and
  at most 4,096 entries. Unpacking checks the digest and path structure and
  writes to a new `source/` in private staging. It neither evaluates Lake
  configuration nor compiles or runs source and does not restore file modes.
- **S19. In-process linking.** A target may also attest an ordinary static
  archive (`lib/<ordinal>.a`), its unique entry symbol and exact Lean
  compiler revision. Verification checks the archive signature, variant pin,
  expected target and runtime, contract, compiler revision, and native
  artifact digest before emitting Lake inputs. The generated Lean binding
  checks the contract and codec identities by a proof at compile time or in
  `IO` for dynamically assembled codecs. The ABI exchanges bounded
  positional JSON-RPC strings; the caller decodes the result at the actual
  input. The producer owns native initialization, link dependencies and
  the ABI contract; the host trusts the library to run in its process.
- **S20. Typed runtime loading.** `PackageRef.openTyped` authenticates a
  selected host worker and checks the caller's contract and codec identities
  before returning `Loaded sig`. No worker starts until the caller runs a
  scoped `Local sig` program. Altering the archive after admission cannot
  change the retained executable bytes.
- **S21. Random and scheduled standalone Cells.** The `[Random]` row draws
  fresh indices from the host's entropy source. Rejection sampling avoids
  modulo bias; the result carries a proof it is in range, and entropy errors
  propagate. `linen cell follow-local` consumes a scheduled Cell through
  ordinary positional calls, appending a monotonic millisecond clock and a
  tagged cursor. Each turn must report a strictly future deadline. The
  caller waits for it, streams one JSON line per emission and retains only
  the returned continuation. Each underlying worker call has a 30 s timeout.
- **S22. Native shared images.** Format 2 signs a shared-library member per
  supporting variant. Admission checks the exact manifest pin, independent
  runtime and contract pins, target, Lean compiler and library bytes before
  loading. The entry uses the same bounded ABI as static linking. New calls
  can bind a replacement image; each existing callable retains its image for
  the life of the process. Dependency-bearing variants need a separate
  dependency-aware native admission path.
- **S23. Binary transports.** One versioned compact codec carries the existing
  positional JSON-RPC envelopes, with exact decimal values. `/binary` checks
  the same call pin and version as `/call`; `binary-rpc` over stdio uses
  bounded length-prefixed frames. Neither transport requires different Lean
  contract codecs.
- **S24. HTTP subscriptions.** `POST /stream` takes ordinary positional
  arguments. The reader gets JSON SSE events in emission order. Each
  subscription has its own worker, monotonic clock and cursor. Backpressure
  applies before sending another event, idle periods get comment heartbeats,
  and disconnecting ends the subscription and reaps its worker.
