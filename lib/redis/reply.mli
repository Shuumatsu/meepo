val ok : Frame.t
val pong : Frame.t
val null : Frame.t
val hello : Frame.t
val integer : int -> Frame.t
val bulk : string -> Frame.t
val array : Frame.t list -> Frame.t
val bulk_array : string list -> Frame.t
val optional_bulk_array : string option list -> Frame.t
val error : string -> Frame.t
