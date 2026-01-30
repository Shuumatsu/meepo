type 'a node = { value : 'a; mutable previous : 'a node option; mutable next : 'a node option }
type 'a t = { mutable first : 'a node option; mutable last : 'a node option }

let create () = { first = None; last = None }
let is_empty chain = Option.is_none chain.first
let first chain = chain.first
let last chain = chain.last
let next node = node.next
let previous node = node.previous
let value node = node.value

let link chain node successor =
  let previous = match successor with None -> chain.last | Some successor -> successor.previous in
  node.previous <- previous;
  node.next <- successor;
  (match previous with None -> chain.first <- Some node | Some previous -> previous.next <- Some node);
  match successor with None -> chain.last <- Some node | Some successor -> successor.previous <- Some node

let insert_before chain successor value =
  let node = { value; previous = None; next = None } in
  link chain node successor;
  node

let add_last chain value = insert_before chain None value

let remove chain node =
  (match node.previous with None -> chain.first <- node.next | Some previous -> previous.next <- node.next);
  (match node.next with None -> chain.last <- node.previous | Some next -> next.previous <- node.previous);
  node.previous <- None;
  node.next <- None

let move_before chain node successor =
  remove chain node;
  link chain node successor

let to_list chain =
  let rec collect collected = function None -> collected | Some node -> collect (node.value :: collected) node.previous in
  collect [] chain.last
