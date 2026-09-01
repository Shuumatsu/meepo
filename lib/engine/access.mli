(** One key an operation touches, and how. *)

type mode = Read | Write
type t = { key : string; mode : mode }
