type _ t =
  | Key : 'a Key_request.t -> 'a t
  | String : 'a String_request.t -> 'a t
  | List : 'a List_request.t -> 'a t
  | Blocking : 'a Blocking_request.t -> 'a t

let accesses : type result. result t -> Access_plan.access list =
 fun request ->
  match request with
  | Key request -> Key_request.accesses request
  | String request -> String_request.accesses request
  | List request -> List_request.accesses request
  | Blocking request -> Blocking_request.accesses request
