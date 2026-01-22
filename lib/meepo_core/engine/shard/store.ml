type value = Byte_string of string | List of string Queue.t
type t = (string, value) Hashtbl.t
type pushed = { length : int; created : bool }

let create () : t = Hashtbl.create 64

let get store key =
  match Hashtbl.find_opt store key with
  | None -> Ok None
  | Some (Byte_string value) -> Ok (Some value)
  | Some (List _) -> Error Operation.Wrong_type

let set store key value = Hashtbl.replace store key (Byte_string value)

let delete store key =
  let held = Hashtbl.mem store key in
  Hashtbl.remove store key;
  held

let append list elements ~created =
  List.iter (fun element -> Queue.add element list) elements;
  Ok { length = Queue.length list; created }

let push_back store key elements =
  match Hashtbl.find_opt store key with
  | Some (Byte_string _) -> Error Operation.Wrong_type
  | Some (List list) -> append list elements ~created:false
  | None when elements = [] -> Ok { length = 0; created = false }
  | None ->
      let list = Queue.create () in
      Hashtbl.replace store key (List list);
      append list elements ~created:true

let pop_front store key =
  match Hashtbl.find_opt store key with
  | None -> Ok None
  | Some (Byte_string _) -> Error Operation.Wrong_type
  | Some (List list) ->
      let element = Queue.take_opt list in
      if Queue.is_empty list then Hashtbl.remove store key;
      Ok element
