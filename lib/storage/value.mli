(** Everything a key may hold. *)
type t = String of string | List of List_value.t

val kind : t -> Value_kind.t
