type t = (string, string) Hashtbl.t

let create () : t = Hashtbl.create 64
let get store key = Hashtbl.find_opt store key
let set store key value = Hashtbl.replace store key value

let delete store key =
  let present = Hashtbl.mem store key in
  Hashtbl.remove store key;
  present
