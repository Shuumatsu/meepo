type t

val awaiting_every_part : Split.t -> t
val holding : Split.t -> Operation.outcome list option list -> t
val fill : t -> from:Cores.Core_id.t -> Operation.outcome list -> t
val missing : t -> int
val reassemble : t -> Operation.outcome list
