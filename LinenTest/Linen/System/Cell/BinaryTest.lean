/- Binary framing preserves the same Cell wire values as JSON. -/
import Linen.System.Cell.Binary

open Lean (Json)
open System.Cell.Binary

private def roundTrip (value : Json) : Bool :=
  ((encode value >>= decode).toOption == some value)

#guard (encode (.num 41)).toOption.map ByteArray.data == some #[1, 3, 82]
#guard (encode (.num ⟨-1, 0⟩)).toOption.map ByteArray.data == some #[1, 3, 1]
#guard roundTrip (.num ⟨-(2 ^ 100 : Int), 0⟩)
#guard roundTrip (.num ⟨-(2 ^ 100 : Int), 18⟩)
#guard roundTrip (.num ⟨5, 187000⟩)
#guard roundTrip (Json.mkObj [("λ", .arr #[.bool true, .bool false, .null, .str "雪"])])
#guard (decode (ByteArray.mk #[2, 0])).isOk == false
#guard (decode (ByteArray.mk #[1, 0, 0])).isOk == false
#guard (decode (ByteArray.mk #[1, 3, 0x80, 0])).isOk == false
#guard (decode (ByteArray.mk #[1, 5, 1, 255])).isOk == false
#guard (decode (ByteArray.mk #[1, 7, 2, 1, 97, 0, 1, 97, 0])).isOk == false
#guard (decode (ByteArray.mk #[1, 6, 2, 0])).isOk == false
#guard (encode ((List.replicate 66 ()).foldl (fun value _ => .arr #[value]) .null)).isOk == false
