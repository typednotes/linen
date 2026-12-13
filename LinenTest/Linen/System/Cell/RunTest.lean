/- Portable package locations and event transport. -/
import Linen.System.Cell.Reactive

open System.Cell

private def location (url : String) : Except String Location := do
  let digest ← Digest.check (String.ofList (List.replicate 64 '0'))
  let profile : Runtime := {
    leanToolchain := "leanprover/lean4:v4.36.0", target := "test", runtimeAbi := "portable-v1",
    auditVersion := "test-v1", codecSha256 := ⟨digest⟩ }
  PackageRef.packageLocation {location := url, pin := ⟨digest⟩, runtime := profile}

#guard (location "https://example.com/cell").isOk
#guard (location "http://example.com/cell").isOk == false
#guard (location "").isOk == false
#guard (location "output/cells/native") matches .ok (.local _)

-- Values pass through the occurrence encoding without a conversion to Float.
#guard ((Lean.fromJson? (α := Event) ((Lean.Json.parse
  "{\"subject\":\"input\",\"time\":0,\"value\":1152921504606846976}").toOption.get!)).toOption.map
  (·.value.getNat?.toOption)) == some (some (2^60))

-- A resumed null state has a different envelope from the initial call.
open Control.Observable in
#guard (Lean.fromJson? (α := Cursor Lean.Json) (Lean.toJson (.resume .null : Cursor Lean.Json)))
  matches .ok (.resume .null)

private def nextAt (time : Nat) : Lean.Json :=
  Lean.toJson (⟨[Lean.Json.str "word"], Lean.Json.null, time⟩ :
    Control.Observable.Step Lean.Json Lean.Json)

#guard (scheduledStep 100 (nextAt 99)).isOk == false
#guard (scheduledStep 100 (nextAt 100)).isOk == false
#guard (scheduledStep 100 (nextAt 101)).toOption.map (·.values) == some [.str "word"]
