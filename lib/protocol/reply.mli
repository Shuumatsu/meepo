val ok : Resp.t
val pong : Resp.t
val null : Resp.t
val hello : Resp.t
val integer : int -> Resp.t
val bulk : string -> Resp.t
val array : Resp.t list -> Resp.t
val bulk_array : string list -> Resp.t
val optional_bulk_array : string option list -> Resp.t
val error : string -> Resp.t
