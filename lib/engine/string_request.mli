type set_condition = Always | If_absent | If_present
type set_outcome = Applied | Skipped
type bit_operation = Meepo_storage.String_value.bit_operation = And | Or | Xor | Not

type _ t =
  | Get : string -> string option t
  | Set : { key : string; value : string; condition : set_condition; expiry : Expiry.policy } -> set_outcome t
  | Length : string -> int t
  | Append : { key : string; suffix : string } -> int t
  | Range : { key : string; start : int; stop : int } -> string t
  | Set_range : { key : string; offset : int; value : string } -> int t
  | Get_bit : { key : string; offset : int } -> int t
  | Set_bit : { key : string; offset : int; bit : int } -> int t
  | Bit_count : { key : string; range : (int * int) option } -> int t
  | Bit_pos : { key : string; bit : int; range : (int * int option) option } -> int t
  | Incr_by : { key : string; increment : int64 } -> int64 t
  | Incr_by_float : { key : string; increment : float } -> float t

val accesses : 'a t -> Access_plan.access list
