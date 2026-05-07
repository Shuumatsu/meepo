type t
type requests = (Cores.Core_id.t * Message.request) list

val start : Split.t -> Vll.Sort_key.t -> Operation.t list -> t * requests
val ungranted : t -> int
val decide : t -> Clock.t -> from:Cores.Core_id.t -> Message.verdict -> t * requests
val grant : t -> from:Cores.Core_id.t -> Message.grant -> t
val lock : t -> Gathering.t * requests
