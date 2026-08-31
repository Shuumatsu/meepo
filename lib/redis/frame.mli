(** One complete unit of the RESP3 data model: a frame on the wire, or an element nested inside one. *)
type t =
  | Simple_string of string
  | Simple_error of string
  | Integer of int64
  | Bulk_string of string
  | Array of t list
  | Null
  | Map of (t * t) list
