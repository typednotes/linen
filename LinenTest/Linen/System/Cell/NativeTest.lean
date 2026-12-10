import Linen.System.Cell.Native

open System.Cell

private abbrev unary : Signature := ⟨Nat, fun _ => Nat, []⟩

-- S19: The linked ABI checks codec identity and decodes a typed result.
#eval show IO Unit from do
  let text := String.ofList (List.replicate 64 '0')
  let digest ← IO.ofExcept ((Digest.check text).mapError IO.userError)
  let adapter : Codecs unary := Codecs.ofJson ⟨digest⟩ ⟨digest⟩ (.one Nat)
  let interface : Native.Interface := ⟨text, text⟩
  let entry := Native.endpoint fun args => pure do
    let input ← adapter.decodeInput args
    return adapter.encodeOutput input (input + 1)
  let bound ← Native.bind interface entry adapter
  unless (← bound.call 41).toOption == some 42 do
    throw (IO.userError "the native endpoint did not return the typed result")
  let mismatch ← (Native.bind { interface with codec := "" } entry adapter).toBaseIO
  if mismatch.isOk then throw (IO.userError "native binding accepted an incompatible codec")
