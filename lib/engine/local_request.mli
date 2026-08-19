type _ t =
  | Key : 'a Key_request.t -> 'a t
  | String : 'a String_request.t -> 'a t
  | List : 'a List_request.t -> 'a t
  | Blocking : 'a Blocking_request.t -> 'a t

val accesses : 'a t -> Access_plan.access list
