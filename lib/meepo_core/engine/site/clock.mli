type t

val create : here:Cores.Core_id.t -> cores:int -> physical:(unit -> int) -> t
val next : t -> Vll.Sort_key.t
val observe : t -> Vll.Sort_key.t -> unit
val watermark : t -> Vll.Sort_key.t
