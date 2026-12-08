/- Bind a portable reactive graph to already admitted native cell processes. -/
import Linen.System.Cell.Run
import Linen.Control.Reactive.Json
import Linen.Data.Json.Bridge

namespace System.Cell

open Lean (Json ToJson FromJson toJson)
open Control.Reactive

/-- The approved cell behind a function label in a serialized reactive graph. -/
structure Placement where
  label : String
  package : Option PackageRef := none
  release : Option ReleaseName := none
  deriving ToJson, FromJson

/-- The approved lock and locations selected by a graph planner. -/
structure ReactiveLock where
  lock : Lockfile
  pin : Ref .lock
  roots : List ReleaseQuery
  packages : List PackageRef
  deriving ToJson, FromJson

/-- Verify a lock using explicit locations and the host’s manifest lookup. -/
def ReactiveLock.admit (selection : ReactiveLock) (keyring : System.FilePath)
    (locate : Ref .manifest → IO Location) : IO AdmittedLock :=
  selection.lock.admit selection.pin selection.roots keyring fun pin => do
    if let some p := selection.packages.find? (·.pin == pin) then
      IO.ofExcept (p.packageLocation.mapError IO.userError)
    else locate pin

/-- An operator-selected graph and its immutable worker bindings. -/
structure ReactivePlan where
  graph : Json
  placements : List Placement
  closure : Option ReactiveLock := none
  deriving ToJson, FromJson

/-- One JSON subject emission. Values retain Lean's exact number representation. -/
structure Event where
  subject : String
  time : Nat
  value : Json
  deriving ToJson, FromJson

private def traceEvent (entry : Time × Notification Json) : Json :=
  let fields := match entry.2 with
    | .next value => [("next", value)]
    | .error error => [("error", toJson error)]
    | .complete => [("complete", toJson true)]
  Json.mkObj (("time", toJson entry.1) :: fields)

private def withBindings (packages : List (Lean.Name × Verified)) (registry : Registry IO Json)
    (use : Registry IO Json → IO α) : IO α :=
  match packages with
  | [] => use registry
  | (label, worker) :: rest => worker.withJsonCall fun call =>
    withBindings rest (registry.insert label fun args => do
      pure ((← call args).map some)) use

/-- Run one set of occurrences against the selected prebuilt graph. All placements
    are verified before workers can execute. A new call can load a new plan without
    compiling or changing the pins of an in-progress run. -/
def ReactivePlan.runWith (plan : ReactivePlan) (events : List Event) (keyring : System.FilePath)
    (locate : Ref .manifest → IO Location) : IO Json := do
  let get {α} (result : Except String α) := IO.ofExcept (result.mapError IO.userError)
  unless plan.placements.length ≤ 16 && events.length ≤ 1024 do
    throw (IO.userError "cell graph supports at most 16 placements and 1024 occurrences")
  let names ← plan.placements.mapM (fun placement => get (parseLabel placement.label))
  unless names.length == names.eraseDups.length do throw (IO.userError "duplicate cell placement")
  let topology ← get (Data.Json.Value.ofLeanJson plan.graph)
  let closure ← plan.closure.mapM (·.admit keyring locate)
  let packages ← (names.zip plan.placements).mapM fun (label, placement) => do
    let worker ← match placement.package, placement.release, closure with
      | some p, none, _ => p.openLocal keyring
      | none, some release, some lock => lock.openPackage release
      | _, _, _ => throw (IO.userError "placement needs a package or a release from the admitted lock")
    unless worker.manifest.runtime.target == System.Platform.target do
      throw (IO.userError "graph cell targets a different host")
    return (label, worker)
  withBindings packages {} fun registry => do
    let graph ← get (Graph.fromJSON registry topology)
    unless graph.nodes.size ≤ 64 do throw (IO.userError "cell graph supports at most 64 nodes")
    let occurrences ← events.mapM fun event => do
      let label ← get (parseLabel event.subject)
      let some node := graph.find? label | throw (IO.userError s!"unknown subject {label}")
      unless graph.subjects.contains node do throw (IO.userError s!"{label} is not a subject")
      return (⟨event.time, node, .next event.value⟩ : Occurrence Json)
    let trace ← graph.runM occurrences
    return Json.mkObj [("faults", toJson trace.faults), ("nodes", toJson (trace.toList.map fun (name, stream) =>
      Json.mkObj [("label", toJson name.toString), ("events", toJson (stream.map traceEvent))]))]

/-- Run with the explicit locations carried by the plan. -/
def ReactivePlan.run (plan : ReactivePlan) (events : List Event) (keyring : System.FilePath) : IO Json :=
  plan.runWith events keyring fun _ => throw (IO.userError "missing location for pinned graph cell")

end System.Cell
