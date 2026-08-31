type t =
  | Simple_string of string
  | Simple_error of string
  | Integer of int64
  | Bulk_string of string
  | Array of t list
  | Null
  | Map of (t * t) list
