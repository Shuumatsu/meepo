type t =
  | Simple_string of string
  | Simple_error of Error_reply.t
  | Integer of int
  | Bulk_string of string
  | Null
  | Array of t list
  | Map of (t * t) list

val encode : Buffer.t -> t -> unit
