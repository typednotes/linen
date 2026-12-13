# Cell packages

A Cell is a distributable package for a typed Lean executable. A Lean program
compiles against the signature and codecs. Its calls use a worker that was
compiled when the package was built, including after a restart or in a
second graph.

A [Git function reference](modules.md#systemgitfn--git-function-references)
identifies one Lean definition by its pinned repository and metadata. A Cell
package is a release artifact with its own contract and precompiled payload.
Each can be used independently.

## Release archive

The format is one ZIP-based `.cell` per release, comparable to a
Java `.jar` or a Python `.whl`. It contains:

- **Intent:** a natural-language description of what the Cell is meant to do.
- **System specification:** a Lean type describing the required behavior at
  the system level.
- **Cell signature:** the Lean type of the executable entry point, including
  its input, result, and effects. Consumers can inspect the signature without
  the implementation sources.
- **Optional source:** the complete standard Lake project hierarchy, with its
  toolchain, Lake configuration, and Lean modules in their original relative
  paths.
- **Precompiled artifacts:** a worker executable and, when available, a
  static archive or a hot-loadable shared library for each target. A target identifies the OS and architecture
  and carries the toolchain and ABI information needed for compatibility.
- **Manifest (`manifest.toml`):** the release version, dependencies, and a mapping from each
  supported target to its archive members. The manifest binds the intent,
  both Lean types, each target's artifacts, and any included source by digest.

The compiler signs the manifest to attest that each listed executable was
built against the packaged Cell signature. A consumer verifies the manifest
with a trusted compiler key, selects a compatible target, and checks its
artifact bytes against the signed digests before running it. The attestation
authenticates the compiler's claim about the build; a signature over the
manifest does not by itself prove that the Cell fulfills its
natural-language intent or system specification.

Linen provides the package format, typed call interface, and a portable runner
that Lun and other hosts can use. Lun's existing compiler-managed DAGs have a
separate invocation ABI. `System.Cell.ReactivePlan` runs ordinary positional
JSON-RPC workers without compiling their source. Persistent catalog storage
is tracked in [TODO.md](../TODO.md).

## Scaffold a standalone worker

Import `Linen.System.Cell.Project`. Use `System.Cell.Project.Config.check` with a Lean
toolchain and exact Linen commit, then pass the result and a scoped file
reader to `System.Cell.Project.scaffold`. The returned edits contain a pinned Lake
configuration and a stdio worker wrapper. The host checks and writes those
edits in its selected directory. `System.Cell.Project.Sources.files` supplies the two
standard paths for the typed contract and implementation. Build the resulting
project with `lake build cell-worker`.

The scaffold supports pure, current-directory metadata and random Cells.

For a directory listing, import `Linen.System.Cell`, open
`Control.Monad.Effect.FileSystem`, and use `effects := [CurrentDirectory]`.
`CurrentDirectory.entries` returns immediate entries with `name`, `kind`,
and `sizeBytes`. Keep the Cell's input and output in Lean types and format
sizes in the implementation. Filter `kind == .file` to list regular files.
Run the worker from the directory you want to inspect. The worker reports
symbolic links as links and reads neither their targets nor file contents.
[Granular effect contracts](../Linen/Control/Monad/Effect/SPEC.md).

For a random choice, use `effects := [Control.Monad.Effect.Random]` and call
`Control.Monad.Effect.Random.index last`. The `UInt32` upper bound is inclusive;
the returned `Fin (last.toNat + 1)` can index a nonempty vocabulary whose size
is known. The standalone handler reads the system entropy source on each draw.

An indefinite source uses the ordinary Cell call protocol as a sequence of
turns. Append a positional clock `Nat` and `Control.Observable.Cursor S` after
the caller's arguments. Return a `Control.Observable.Step B S` with `values`,
`state`, and `nextCallAt` on that clock. For a repeating source, use
`periodicTurn` for the schedule and sample each due tick in the declared `Eff`
row. The caller handles time and cancellation:

```sh
linen cell follow-local .lake/build/bin/cell-worker '[]'
```

This prints one JSON value per line until stopped with Ctrl-C. The supplied
array contains the caller's input only; the runner owns the clock and cursor.
A scheduled Cell's deadline must be strictly in the future.

For a signed package, use `linen cell follow trust.gpg selection.json '[ARGS]'`.
For HTTP, start `linen cell serve trust.gpg selection.json` and post the same
ordinary argument array to `/stream`:

```sh
curl --no-buffer -H 'Content-Type: application/json' -d '[]' http://127.0.0.1:8080/stream
```

The server keeps the response open and sends one SSE `data:` event per
emission. Each subscription gets its own worker and cursor. Quiet periods
send comment heartbeats; disconnecting closes the subscription. For
client-owned scheduling, reuse the HTTP connection for `/invoke` calls and
send the clock and cursor yourself.

For a caller-authored Lean interface, `Project.providedContract` preserves the
module and supplies the standard `Cell.spec` entry for a bare `Cell.signature`.
The worker and host continue to check the resulting contract and codecs.

## Specify a dependent contract

`System.Cell.Contract` combines the Lean call shape with semantic predicates.
`shape.Input` describes the candidate inputs, `shape.Output input` gives the
result type for that input, and `shape.effects` sets the effect row. `Requires`
selects the admissible inputs. `Ensures input result` specifies what every
successful result must establish. Use records, sums, and type families for the
shape. A state transition can take the previous state in its input, return the
next state, and relate both states with `Ensures`.

```lean
import Linen.System.Cell

open System.Cell

abbrev lookupSpec : Contract where
  shape := ⟨Array Nat × Nat, fun input => Fin input.1.size × Nat, []⟩
  Requires input := input.2 < input.1.size
  Ensures input result := result.1.val = input.2 ∧ result.2 = input.1[result.1]

def lookup : lookupSpec.Run := fun input =>
  let position : Fin input.val.1.size := ⟨input.val.2, input.property⟩
  pure ⟨(position, input.val.1[position]), ⟨rfl, rfl⟩⟩
```

`Contract.signature` gives the worker and Lean caller the same proof-bearing
boundary. Build `Codecs spec.signature` with the public contract and adapter
identities. The input decoder establishes `Requires` before execution. The
caller-side result decoder uses the original input to reconstruct the indexed
result and establish `Ensures`. Checks or verifiable certificates can supply
these proofs from wire values. The proof terms remain in Lean, and the codecs
choose the wire representation. The host still supplies the effect interpreter
and invocation authority. See the [executable lookup and rejection cases](../LinenTest/Linen/System/CellTest.lean).

## Map standard Lean types at the wire boundary

The signature and implementation use Lean domain types. `ArgumentCodec.none`
represents `Unit` as zero positional arguments. `ArgumentCodec.one Int` uses
Lean's standard JSON instances for one argument, and `pair` joins ordered
layouts. An array passed to `one` occupies a single argument position.

For an ordinary `Int × Int` to `Int` signature, build the adapter with
`Codecs.ofJson contract codecId ((ArgumentCodec.one Int).pair (.one Int))`.
For a refined input, use `ArgumentCodec.refine` with a validator that provides
its proof. `Codecs.withArguments` combines that adapter with a custom
input-dependent decoder that checks the output guarantee.

## Exchange a signed package as a `.cell` file

A `.cell` contains `manifest.toml`, its detached OpenPGP signature
`manifest.asc`, `intent.json`, `constraints.json`, `contract.json`,
`system-spec.lean`, and the compiled workers listed in `[[targets]]`.
The optional `source.bundle` holds the Lake project files. Each target has
one worker and can carry independently attested static and shared libraries.
All targets must agree on the release, authoring files, source revision, and
dependencies. Format 1 remains valid for archives without shared libraries;
format 2 adds the signed `lib/<ordinal>.shared` members.

Linen 6 requires this layout. To migrate a Linen 5.x `.cell`, repackage from
the original compiler outputs with a signed system specification and use the
new variant pins in selections and dependency locks.

To package a release, prepare one [selection](#inspect-or-run-an-existing-cell)
per target pointing to a compiler output directory. In each directory, save
the exact bytes produced by `Manifest.render` in `manifest.json` and sign them
with `Manifest.sign`. Bind the Lean type text from `system-spec.lean` using
`Manifest.withSystemSpec` before signing. `intent.json` must have a nonempty
`intent` string and `contract.json` must have a nonempty `signature` string.
The first directory supplies the common records and source, if any.

To attach source, use `SourceTree.capture` on a Lake project and
`Manifest.withSource` on each target manifest before signing. Use
`SourceTree.writeFiles` to place the snapshot under `source/` in the first
directory. It includes `lean-toolchain`, the Lake configuration, modules,
and other regular project files. It omits `.git` and `.lake`, rejects
links and special files, and preserves file bytes and paths. Empty directories
and filesystem permissions are not preserved. Pinned dependencies remain
Lake dependencies; include any local dependency files needed by the project
within the selected tree.

Use the compiler fingerprint and a trusted keyring. The packer checks each
target's signed compiler output and signs the combined TOML manifest.

```sh
linen cell pack trust.gpg "$COMPILER_FINGERPRINT" increment.cell increment-arm64.json increment-x86_64.json
unzip -l increment.cell
```

In a copy of either input selection, set `location` to `increment.cell` and keep
the pin and runtime. Use that selection for `inspect`, `verify`, `records`,
`run`, `rpc`, `serve`, or a reactive graph placement. Use `unpack` to
materialize all verified workers and records and restore the Lake project
under `source/` when present. The unpacked directory is for inspecting the
release files and working with the source; select the `.cell` itself to run
a worker. Create outputs in an existing parent using a new name.
Metadata inspection reads the ZIP index and signed manifest without loading
workers or sources. To read the TOML directly, use
`unzip -p increment.cell manifest.toml`.

```sh
linen cell verify trust.gpg increment-archive.json
linen cell unpack trust.gpg increment-archive.json increment-unpacked
```

## Inspect an expanded signature

```sh
lake env .lake/build/bin/linen cell signature trust.gpg increment-archive.json
lake env .lake/build/bin/linen cell signature trust.gpg increment-archive.json --json
```

The command verifies the selected manifest and reads its signed contract record.
It expands the type and prints fully qualified Lean and Linen constants.
Terminal output is syntax-colored; `NO_COLOR=1` disables ANSI escapes.
`--json` returns `text` and `spans`, whose offsets count UTF-8 bytes.

An archive can omit its source definitions. When a recorded type uses project
aliases, run with `--checked-source` and use `lake env` in the matching pinned
checkout after compiling the declaration's module. This reads the declaration
named in the signed manifest from the local Lean search path. It does not fetch
source, compile the Cell, or start its worker. To inspect a checked declaration
directly while authoring a Cell:

```lean
import Linen.System.Cell.Signature

abbrev Count := Nat
def increment (n : Count) : Count := n + 1
#cell_signature increment  -- Nat → Nat
```

Exposed definitions inline transitively. A project-defined nominal type, axiom,
or opaque definition has no equivalent structural expansion; extraction reports
the name instead of presenting a different type.

## From source to a typed call

1. Lode writes the Lean contract and implementation. Use `Contract.Run` for
   a semantic contract or `Signature.Run` for a bare signature. Use
   `Codecs.handler` to build the wire adapter. Keep the contract and codec
   definitions in the pinned Lean source.
2. The compiler checks the project against the separately approved platform
   ceiling, builds the worker, and uses `Manifest.make` and `Manifest.sign`.
   Supply digests of the actual admitted sources, generated wrapper,
   dependency closure and link inputs. Save the resulting worker and its
   detached signature beside the rendered compiler manifest as `worker`,
   `manifest.asc` and `manifest.json`. For distribution, pack the resulting
   targets into the signed `.cell`.
3. Lun or another Lean caller selects an exact manifest pin and compatible
   runtime profile from its own configuration or checked graph.
   `openPackage` verifies the signed record and payload bytes from a local
   directory or HTTPS base URL. The resulting `Verified` value retains
   those bytes.
4. The caller uses `Verified.runLocal` with a typed `Local.call` program, or
   `Verified.callHttp` with a trusted HTTPS worker. Lun can scope a local
   worker to a graph and reuse it for successive calls. `dispatch` checks
   the claimed pin against the loaded identity and invokes an executor
   supplied by the host. Lun resolves authority independently for each
   placement and keeps execution state with its checked plan.

For a signature whose result is `Vector Nat input.size`, both the worker's
encoder and the consumer's decoder receive the input. The decoder checks
the returned JSON array's length before constructing the vector. The
signature can be published as a narrow Lean package so callers can
type-check their own code against it without compiling the cell body.

```lean
import Linen.System.Cell

open System.Cell

def invoke (cell : Verified) (codec : Codecs sig) (input : sig.Input) :
    IO (Except String (sig.Output input)) :=
  cell.runLocal codec (Local.call (sig := sig) input)
```

Put multiple calls in one `runLocal` program to reuse the same process. Graph
hosts can use `Verified.withTypedCall` to bind a dependent call for the scope of
one worker process. `ReactivePlan.runWith` lets the host resolve exact locked
pins omitted from the plan's explicit location table.
The codec bundle pins both the Lean contract and its wire representation.

The wire protocol packages one native executable per variant. It uses
JSON-RPC `call` with positional arguments for local workers. The HTTPS
`/call` endpoint adds a leading version and pin object and echoes it
alongside the value. Version 2 manifests require compiler evidence.
A producer can decode Lode's version 1 `identity` authoring fields as a
`Revision`. The compiler supplies the new build and runtime evidence and
signs a version 2 record for the worker it checked.

## Semantic release versions

A publisher can name a release `math.addition@1.2.0`. The public interface
includes the ordered Lean inputs, outputs, effects and wire codecs. Use a
major bump for incompatible interface changes, a minor bump for compatible
additions and a patch bump for compatible fixes. The publisher decides
whether a change is compatible. [Semantic Versioning 2.0.0](https://semver.org/spec/v2.0.0.html)

Attach the release before signing the manifest. The signed v2 record then
contains `"release":{"name":"math.addition","version":"1.2.0"}`. Every target
for this release shares one exact version and authoring revision. The build
key still depends on compiler inputs. The release label changes the manifest
pin. Existing v2 records can still be opened by their exact pins.

```lean
import Linen.System.Cell

open System.Cell

def labelAddition (manifest : Manifest) : Except String Manifest := do
  let name ← ReleaseName.parse "math.addition"
  let version ← Version.parse "1.2.0"
  manifest.withRelease { name, version }
```

Load a project catalog by calling `inspectPackage` with each exact manifest
pin and the project's trusted keyring, then insert each authenticated record
with `Catalog.insert`. Inspection reads the manifest and detached signature.
The catalog rejects reassigning a published version to another revision or
manifest at the same runtime. Build metadata is retained for exact selection.
Versions that differ only in build metadata cannot claim separate releases
under the same name.

`VersionRequirement.parse "1.2.0-rc.1"` selects that exact prerelease.
`VersionRequirement.parse "^1.2.0"` selects the highest stable version from
`1.2.0` up to `2.0.0`. For major zero, `^0.2.0` stops before `0.3.0`, and
`^0.0.2` selects only patch `2`. Selection also requires the exact runtime,
contract and policy supplied by the caller. When a placement resolves the
range, save the returned manifest pin in the plan and open that worker by
pin. Later catalog additions affect future resolutions.

Linen supplies an in-memory catalog. Persistent project storage and
placement integration are tracked in [TODO.md](../TODO.md).

## Dependency locks

Declare direct cell dependencies with `Manifest.withRelease release deps`
before signing. Each dependency names a cell and an exact version or stable
range, and pins the expected Lean contract, policy, codecs, ABI and audit
version. Each edge inherits the parent's target and Lean toolchain. For
example, an `arm64` Linux root selects Linux `arm64` dependencies with their
own declared codec and ABI. A publisher can build the same immutable release
for different targets and resolve a separate lock for each target.

```lean
import Linen.System.Cell

open System.Cell

def lockForPlan (catalog : Catalog) (roots : List ReleaseQuery) :
    Except String Lockfile :=
  catalog.lock roots

def openLockedWorker (lock : Lockfile) (pin : Ref .lock)
    (roots : List ReleaseQuery) (keyring : System.FilePath)
    (locate : Ref .manifest → IO Location) (name : ReleaseName) : IO Verified := do
  let closure ← lock.admit pin roots keyring locate
  closure.openPackage name
```

1. Resolve a dependency graph from the project's attested catalog. Linen
   tries newer compatible releases first and backtracks when shared
   dependencies conflict. All roots in one lock agree on one version and
   native variant per name.
2. Store the lock's versioned JSON and its `Lockfile.pin` with the checked
   plan. The lock records every selected release and signed manifest hash.
   Each manifest in turn binds the source revision, runtime, and exact worker.
3. Replay by resolving package locations by manifest hash. Linen checks every
   signed manifest, required dependency and worker before exposing a runnable
   handle. The executor passes results through its checked Lean wiring and
   supplies fresh authority to each call.

The resolver uses Cargo's range-and-lock model and pins exact inputs in the
style of Nix flake locks. [Cargo resolver](https://doc.rust-lang.org/cargo/reference/resolver.html)
· [Nix flake locks](https://nix.dev/manual/nix/2.24/command-ref/new-cli/nix3-flake.html)

Cell dependency edges describe separately executed workers. When a build uses
another package at compile time, record those exact inputs in
`BuildInputs.dependenciesSha256`. System libraries are provisioned by the host
for the chosen runtime. Manifests with dependency declarations use format 3
and are opened through the locked closure.

## Inspect or run an existing cell

`linen cell` consumes an operator-authored selection JSON with a package
`location` (local directory, local `.cell` archive, or HTTPS base), exact `pin`, and independent
`runtime` profile. The profile includes the target, Lean toolchain, runtime
ABI, audit version, and codec digest. Always select the pin and keyring using
trusted configuration.

- `linen cell inspect trust.gpg arm64.json x86_64.json` shows signed variant manifests
  including pinned source coordinates, version, dependencies, worker size and
  hash, and compiler and runtime identities. `verify` checks the worker
  for each selected target and any signed shared files without executing them.
- `linen cell records trust.gpg increment.json` reads `intent.json`,
  `contract.json` and `constraints.json`, checking each exact byte digest
  against the signed manifest, along with `system-spec.lean` when present.
  Put the natural-language intent and documentation in the intent record,
  and the top-level Lean signature in the contract record.
- `run` reads one JSON value per line as the sole positional argument and
  writes one bare JSON result per line. `args` accepts an array of positional
  arguments. `rpc` accepts and responds to JSON-RPC `call` messages. Decoding
  and effect interpretation belong to the admitted worker.
- `linen cell exec trust.gpg increment-archive.json '[41]'` runs one call and
  prints `42`.

For two signed unary cells with compatible JSON codecs, a pipe can pass each
result straight into the next worker. To generate the two signed increment
fixtures and their graph in a new directory, run the offline integration
command below with `--output output/cell-pipeline`. From that directory the
two increments produce `42`:

```sh
printf '40\n' |
  linen cell run trust.gpg increment.json |
  linen cell run trust.gpg increment-new.json
```

Run `linen cell serve trust.gpg increment.json 8080` to expose a worker on
loopback. `POST /invoke` takes a positional JSON array and returns the raw
result. `POST /call` accepts the pinned JSON-RPC envelope used by
`Verified.callHttp`. `GET /health` reports the pinned worker. For example,
`curl -fsS -H 'Content-Type: application/json' --data '[41]' http://127.0.0.1:8080/invoke`
returns `42`. A remote deployment can terminate TLS and provide access
control in front of this loopback service.

## Load a Cell from Lean at runtime

Import `Linen.System.Cell.Run`. Given a `PackageRef` selecting an exact
manifest pin from a `.cell`, and the caller's `Codecs sig`, `openTyped`
authenticates the archive, checks the host target and runtime, verifies the
worker bytes, and checks the contract and codec identities. It returns a
`Loaded sig` without starting a worker. For example:

```lean
def callCell (selection : System.Cell.PackageRef) (keyring : System.FilePath)
    (codecs : System.Cell.Codecs sig) (input : sig.Input) :
    IO (Except String (sig.Output input)) := do
  let cell ← selection.openTyped keyring codecs
  cell.run (System.Cell.Local.call input)
```

`Loaded.run` can scope multiple calls to one worker. The dependent result is
decoded against the original input. Use an admitted dependency lock for
graphs with separately selected Cell dependencies.

## Link a Cell into a Lean executable

A compiler that supports in-process calls provides an ordinary static
archive (`libcell.a`) with a uniquely named `linen_cell_…` entry point. Its
Lean calling convention is `String → IO String`; the string is a positional
JSON-RPC request or response. The compiler can wrap its `Codecs.handler`
using `System.Cell.Native.endpoint`. It initializes the compiled Lean
module, provides the native link inputs, and uses `Manifest.withNativeLibrary`
before signing. See the [Lean fixture](../Integration/CellNativeWorker.lean)
and [initialization shim](../Integration/cell_native.c) for a working producer.

Keep the expected contract SHA-256 with the consumer's independently
defined codecs. To prepare the selected host target's authenticated static
library and binding:

```sh
lake env linen cell link trust.gpg increment-archive.json "$CONTRACT_SHA256" Linked
```

Add the resulting library and binding to the consumer's `lakefile.lean`:

```lean
input_file incrementNative where
  path := "Linked/libcell.a"

lean_lib Linked where
  roots := #[`Linked.Binding]
  moreLinkObjs := #[`@/incrementNative]
```

Import `Linked.Binding` from the consumer. Use
`CellLink.linen_cell_increment.link codecs` (substituting the actual
exported symbol) for a `Native.Linked sig` with a Lean proof that the
contract and codec IDs match. Its `.call input` returns the typed result.
For codecs assembled at runtime, `CellLink.linen_cell_increment.bind`
performs the same identity check in `IO`.

The generated binding checks the target and exact Lean compiler revision
during compilation. The static archive is linked into the executable:
the call runs in the current process and the `.cell` is no longer needed.
Only link libraries from a compiler trusted to run code in the consumer's
process. Targets without a static library are still usable as workers.

## Hot-load a shared library

The compiler can also build the same `String → IO String` entry as an ELF
shared object or Mach-O dylib. Link its initialization shim and call
`Manifest.withSharedLibrary symbol Lean.githash bytes` before signing. Put the
bytes at `libcell.shared` in the compiler's variant directory. The entry ABI,
underlying JSON-RPC codec, and contract checks are the same as for a static
library. The shared artifact must resolve against the receiving Lean process
and its approved native libraries. For a Lake executable that hosts a shared
Cell, set `supportInterpreter := true` so the image can resolve symbols from
the host.

```sh
linen cell exec-dynamic trust.gpg increment-archive.json "$CONTRACT_SHA256" '[41]'
```

A Lean program uses `System.Cell.Native.load selection keyring codecs` for a
dependent `Native.Linked sig`. Load a new signed selection to change behavior
for new calls. Existing callables keep their selected image; mappings are
retained until process exit because Lean initializers may retain code
pointers. Shared images are currently admitted for packages without declared
Cell dependencies.

## Binary calls over HTTP and IPC

`System.Cell.Binary.encode` and `decode` exchange the same exact value tree as
the checked JSON codecs, without serializing it as JSON text. A version-1
message starts with byte `1`. A value then starts with one of these tags:

- `0` null, `1` false, `2` true.
- `3` signed 64-bit integer, zig-zag encoded as a base-128 varint.
- `4` arbitrary decimal, as length-prefixed UTF-8 texts for the signed
  mantissa and the nonnegative exponent of its decimal denominator.
- `5` length-prefixed UTF-8 text.
- `6` array, with an element count followed by values.
- `7` object, with a pair count followed by UTF-8 keys and values.

String lengths and collection counts use unsigned base-128 varints. The
codec limits messages to 1 MiB and rejects trailing bytes, duplicate keys and
malformed values.

- `POST /binary` accepts one binary JSON-RPC envelope and returns one using
  `application/vnd.linen.cell-binary`. Use the same pin/version argument as
  `/call`. The connection can be kept alive across requests.
- `linen cell binary-rpc trust.gpg selection.json` uses the same message
  encoding over stdin and stdout, with each versioned message prefixed by
  its four-byte little-endian byte count. Calls use ordinary positional
  arguments like `linen cell rpc`. The parent can drive a scheduled Cell by
  sending clock/cursor calls over the same process.

## Load precompiled cells into a reactive DAG

Use `ReactivePlan.run` from a host such as Lun, or run
`linen cell graph trust.gpg plan.json events.json`. A plan contains a serialized
[`linen.reactive.graph/1`](../Linen/Control/Reactive/Json.lean) graph and a
`placements` array. Each placement maps a function `label` to a pinned
`package` selection, or to a `release` in the plan's admitted dependency
`closure`. The latter supplies an exact lock, lock pin, approved root queries,
and package locations. Events are ordered records with `subject`, `time`, and
`value`. Execution returns a trace of node values, errors, and completions.

The host can load another plan for a later invocation. Each run verifies
its selected workers before evaluating the graph, keeps those worker bytes
for the whole run, and reaps the processes afterward. It needs no Lake or
Lean compiler at runtime. Graph wiring uses observable operators such as
`map`, `combineLatest`, and `zip`. Workers decode their own positional
arguments. Hosts that have the Lean interface can also use the existing typed
`Verified.runLocal` and `Verified.callHttp` APIs.

## Offline integration test

```sh
lake build --wfail linen cell-integration cell-worker-fixture cell-unary-fixture cell-scheduled-fixture
python3 Integration/cell_package.py .lake/build/bin/cell-integration
python3 Integration/cell_portable.py .lake/build/bin/linen
```

The test builds a Lean consumer that imports the cell contract. A separate
executable contains the addition implementation. The test signs that worker
with a disposable key and reuses it across two local scopes and a loopback TLS
server. It exercises signed release selection, dependency backtracking and
lock replay, and checks refusal of altered versions, payloads, signatures,
manifest pins and runtime ABIs. The portable check also links a static library,
hot-loads two signed images in the same Lean process, checks binary IPC and
HTTP keep-alive, follows an SSE subscription, and round-trips a Lake source
project. The tests need
`gpg`, `gpgv`, `curl` and `openssl`. See the
[format and execution contract](../Linen/System/Cell/SPEC.md).
