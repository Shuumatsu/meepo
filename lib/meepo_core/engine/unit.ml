type 'a t = {
  prepend_keys : string list -> string list;
  prepend_operations : Operation.t list -> Operation.t list;
  take : Operation.outcome list -> 'a * Operation.outcome list;
}

let mismatched () = invalid_arg "Unit: an outcome does not answer its operation"

let single key operation answer =
  {
    prepend_keys = List.cons key;
    prepend_operations = List.cons operation;
    take = (function outcome :: rest -> (answer outcome, rest) | [] -> mismatched ());
  }

let get key = single key (Get key) (function Got value -> value | _ -> mismatched ())
let set key value = single key (Set (key, value)) (function Stored -> () | _ -> mismatched ())
let delete key = single key (Delete key) (function Deleted removed -> removed | _ -> mismatched ())
let push_back key elements = single key (Push_back (key, elements)) (function Pushed length -> length | _ -> mismatched ())
let pop_front key = single key (Pop_front key) (function Popped element -> element | _ -> mismatched ())
let return value = { prepend_keys = Fun.id; prepend_operations = Fun.id; take = (fun outcomes -> (value, outcomes)) }

let map convert unit =
  {
    unit with
    take =
      (fun outcomes ->
        let value, rest = unit.take outcomes in
        (convert value, rest));
  }

let both first second =
  {
    prepend_keys = (fun later -> first.prepend_keys (second.prepend_keys later));
    prepend_operations = (fun later -> first.prepend_operations (second.prepend_operations later));
    take =
      (fun outcomes ->
        let first_value, rest = first.take outcomes in
        let second_value, rest = second.take rest in
        ((first_value, second_value), rest));
  }

let all units =
  List.fold_right (fun unit rest -> map (fun (value, values) -> value :: values) (both unit rest)) units (return [])

let operations unit = unit.prepend_operations []
let decode unit outcomes = match unit.take outcomes with value, [] -> value | _, _ :: _ -> mismatched ()

let keys unit = unit.prepend_keys []
