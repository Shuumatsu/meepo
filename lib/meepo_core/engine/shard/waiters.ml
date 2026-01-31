module Id = Slots.Ticket

type 'waiter waiting = { id : Id.t; key : string; waiter : 'waiter }
type 'waiter t = { waiting : 'waiter waiting Chain.node Slots.t; queues : (string, 'waiter waiting Chain.t) Hashtbl.t }
type 'waiter handoff = { waiter : 'waiter; element : string }

let create () = { waiting = Slots.create (); queues = Hashtbl.create 16 }

let queue_for waiters key =
  match Hashtbl.find_opt waiters.queues key with
  | Some queue -> queue
  | None ->
      let queue = Chain.create () in
      Hashtbl.replace waiters.queues key queue;
      queue

let enqueue waiters key waiter =
  let queue = queue_for waiters key in
  Slots.insert_with waiters.waiting (fun id -> Chain.add_last queue { id; key; waiter })

let leave waiters queue node =
  let waiting = Chain.value node in
  Chain.remove queue node;
  ignore (Slots.remove waiters.waiting waiting.id : _ option);
  if Chain.is_empty queue then Hashtbl.remove waiters.queues waiting.key;
  waiting.waiter

let cancel waiters id =
  Option.map (fun node -> leave waiters (queue_for waiters (Chain.value node).key) node) (Slots.find waiters.waiting id)

let hand_off waiters key ~pop =
  let rec supply queue handoffs =
    match Chain.first queue with
    | None -> handoffs
    | Some first -> (
        match pop () with
        | None -> handoffs
        | Some element -> supply queue ({ waiter = leave waiters queue first; element } :: handoffs))
  in
  match Hashtbl.find_opt waiters.queues key with None -> [] | Some queue -> List.rev (supply queue [])

let has_waiters waiters = Hashtbl.length waiters.queues > 0
