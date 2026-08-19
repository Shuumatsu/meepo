type t =
  | Wrong_type of { key : string; expected : Value_kind.t; actual : Value_kind.t }
  | Missing_key of string
  | Index_out_of_range of { key : string; index : int }
  | Negative_offset
  | Offset_out_of_range
  | Invalid_bit of int
  | Invalid_bit_operation
  | Not_an_integer
  | Integer_overflow
  | Not_a_float
  | Empty_key_list
