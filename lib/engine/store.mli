type t

val create : unit -> t
val present : t -> string -> bool
val execute_key : t -> 'a Key_request.t -> ('a, Error.t) result * string option
val execute_string : t -> 'a String_request.t -> ('a, Error.t) result * string option
val execute_list : t -> 'a List_request.t -> ('a, Error.t) result * string option
