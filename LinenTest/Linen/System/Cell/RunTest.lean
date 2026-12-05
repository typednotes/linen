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
