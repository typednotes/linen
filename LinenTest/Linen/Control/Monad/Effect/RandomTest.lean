/- Bounded draws and the standalone entropy handler. -/
import Linen.System.Cell.Standalone

open Control.Monad.Effect

-- Three buckets exclude the last word of the 64-bit range.
#guard (Random.indexOfWord 2 0).map Fin.val == some 0
#guard (Random.indexOfWord 2 5).map Fin.val == some 2
#guard (Random.indexOfWord 2 (UInt64.ofNat (UInt64.size - 1))).isNone
#guard (Random.indexOfWord 0 (UInt64.ofNat (UInt64.size - 1))).map Fin.val == some 0
#guard (Random.indexOfWord (UInt32.ofNat (UInt32.size - 1)) (UInt64.ofNat (UInt64.size - 1))).map Fin.val ==
  some (UInt32.size - 1)

#eval do
  let result ← System.Cell.Standalone.interpret (Random.index (effects := [Random]) 2)
  unless result.isOk do throw (IO.userError "a standalone draw must return a bounded index")
