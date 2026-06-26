module Engine = Meepo_core.Engine
module Simulated = Meepo_simulated
module Redis = Meepo_core.Redis
module Sequencer = Redis.Sequencer
module Response = Redis.Wire.Response

let ok = Response.Simple_string "OK"
let queued = Response.Simple_string "QUEUED"
let bulk bytes = Response.Bulk_string bytes

let wrong_type =
  Response.Simple_error { code = "WRONGTYPE"; message = "Operation against a key holding the wrong kind of value" }

module Private_model = struct
  type value = Text of string | Items of string list
  type t = (string, value) Hashtbl.t

  let create () : t = Hashtbl.create 8

  let get model key =
    match Hashtbl.find_opt model key with
    | None -> Response.Null
    | Some (Text value) -> bulk value
    | Some (Items _) -> wrong_type

  let get_among_many model key =
    match Hashtbl.find_opt model key with Some (Text value) -> bulk value | Some (Items _) | None -> Response.Null

  let set model key value =
    Hashtbl.replace model key (Text value);
    ok

  let delete model keys =
    let held = List.filter (Hashtbl.mem model) keys in
    List.iter (Hashtbl.remove model) keys;
    Response.Integer (List.length (List.sort_uniq String.compare held))

  let push model key elements =
    match Hashtbl.find_opt model key with
    | Some (Text _) -> wrong_type
    | Some (Items items) ->
        Hashtbl.replace model key (Items (items @ elements));
        Response.Integer (List.length items + List.length elements)
    | None ->
        Hashtbl.replace model key (Items elements);
        Response.Integer (List.length elements)

  let pop model key =
    match Hashtbl.find_opt model key with
    | None -> Response.Null
    | Some (Text _) -> wrong_type
    | Some (Items []) -> Response.Null
    | Some (Items (first :: rest)) ->
        if rest = [] then Hashtbl.remove model key else Hashtbl.replace model key (Items rest);
        bulk first

  let pop_with_key model key =
    match pop model key with Bulk_string element -> Response.Array [ bulk key; bulk element ] | reply -> reply
end

type expectation = Exactly of Response.t | Satisfying of string * (Response.t -> bool)
type access = { key : string; writes : bool }
type request = { words : string list; expectation : expectation; touches : access list }
type state = Ready_for_input | Holding_input | Awaiting_unit | Closed
type lock = { shard : Meepo_core.Cores.Core_id.t; holder : Engine.Unit_tag.t; held : access list }

type connection = {
  sequencer : Sequencer.t;
  expected : request Queue.t;
  unhandled : request Queue.t;
  mutable batches : request list list;
  mutable state : state;
  mutable woken : bool;
}

type shared = {
  pairs : (string * string) array;
  versions_written : int array;
  paired_queues : (string * string) array;
  queues : string array;
  mutable offered : string list;
  mutable acknowledged : string list;
  mutable consumed : string list;
  mutable pops_abandoned : int;
}

type stall = { from : int; to_ : int; steps_left : int }

type simulation = {
  random : Random.State.t;
  cores : Simulated.t;
  recorder : Engine.Recorder.t;
  shared : shared;
  mutable connections : connection list;
  mutable stall : stall option;
  mutable units : (Engine.Unit_tag.t * request) list;
  mutable locks : lock list;
}

let fail format = Printf.ksprintf failwith format
let describe words = String.concat " " words
let chance simulation percent = Random.State.int simulation.random 100 < percent
let pick simulation choices = choices.(Random.State.int simulation.random (Array.length choices))

let rec show (response : Response.t) =
  match response with
  | Simple_string text -> "+" ^ text
  | Simple_error { code; message } -> "-" ^ code ^ " " ^ message
  | Integer value -> ":" ^ string_of_int value
  | Bulk_string bytes -> Printf.sprintf "%S" bytes
  | Null -> "_"
  | Array elements -> "[" ^ String.concat " " (List.map show elements) ^ "]"
  | Map pairs -> "{" ^ String.concat " " (List.map (fun (key, value) -> show key ^ "=" ^ show value) pairs) ^ "}"

let reading key = { key; writes = false }
let writing key = { key; writes = true }

let touched = function
  | [ "GET"; key ] -> [ reading key ]
  | "MGET" :: keys -> List.map reading keys
  | [ "SET"; key; _ ] | "RPUSH" :: key :: _ | [ "LPOP"; key ] | [ "BLPOP"; key; _ ] -> [ writing key ]
  | "DEL" :: keys -> List.map writing keys
  | "MSET" :: pairs -> List.filteri (fun position _ -> position mod 2 = 0) pairs |> List.map writing
  | _ -> []

let request words expectation = { words; expectation; touches = touched words }

let collide left right =
  List.exists (fun mine -> List.exists (fun theirs -> mine.key = theirs.key && (mine.writes || theirs.writes)) right) left

let observe simulation ~handling =
  let core_count = Simulated.count simulation.cores in
  let on shard touches =
    List.filter (fun access -> Meepo_core.Cores.Core_id.equal (Engine.shard_of access.key ~cores:core_count) shard) touches
  in
  let request_of unit =
    match (unit, handling) with
    | Some unit, _ -> (
        match List.find_opt (fun (known, _) -> Engine.Unit_tag.equal known unit) simulation.units with
        | Some (_, request) -> request
        | None -> fail "an event names a unit no request stands behind")
    | None, Some request -> request
    | None, None -> fail "a unit runs at once outside the handling of a request"
  in
  let held_by_others shard unit =
    List.filter
      (fun lock ->
        Meepo_core.Cores.Core_id.equal lock.shard shard
        && not (Option.fold ~none:false ~some:(Engine.Unit_tag.equal lock.holder) unit))
      simulation.locks
  in
  let respects_locks (event : Engine.Event.t) what =
    let request = request_of event.unit in
    if List.exists (fun lock -> collide lock.held (on event.shard request.touches)) (held_by_others event.shard event.unit) then
      fail "%s %s while another unit holds a lock it conflicts with" (describe request.words) what
  in
  List.iter
    (fun (event : Engine.Event.t) ->
      match (event.kind, event.unit, handling) with
      | Pending, Some unit, Some request -> simulation.units <- (unit, request) :: simulation.units
      | Pending, _, _ -> fail "a pending unit appears outside the handling of a request"
      | Executed, _, _ -> respects_locks event "executes"
      | (Popped | Enqueued), _, _ -> respects_locks event "pops"
      | Granted, Some unit, _ ->
          respects_locks event "is granted";
          simulation.locks <-
            { shard = event.shard; holder = unit; held = on event.shard (request_of event.unit).touches } :: simulation.locks
      | Departed, Some unit, _ ->
          simulation.locks <-
            List.filter
              (fun lock ->
                not (Meepo_core.Cores.Core_id.equal lock.shard event.shard && Engine.Unit_tag.equal lock.holder unit))
              simulation.locks
      | (Granted | Departed), None, _ -> fail "a lock belongs to a pending unit"
      | (Handed_off | Cancelled | Cancel_missed), _, _ -> ())
    (Engine.Recorder.take simulation.recorder)

let answer connection response =
  match Queue.take_opt connection.expected with
  | None -> fail "a reply %s answers no request" (show response)
  | Some { words; expectation = Exactly expected; _ } ->
      if response <> expected then fail "%s: expected %s, received %s" (describe words) (show expected) (show response)
  | Some { words; expectation = Satisfying (property, holds); _ } ->
      if not (holds response) then fail "%s: %s does not hold of %s" (describe words) property (show response)

let connect simulation ~core batches =
  let expected = Queue.create () in
  let rec connection =
    lazy
      {
        sequencer =
          Sequencer.create ~engine:(Simulated.engine simulation.cores core)
            ~wake:(fun () -> (Lazy.force connection).woken <- true)
            ~client_id:(List.length simulation.connections) ~transaction_queue:Redis.Transaction_queue_limits.default
            ~unprocessed_input_limit:(1024 * 1024);
        expected;
        unhandled = Queue.create ();
        batches;
        state = Ready_for_input;
        woken = false;
      }
  in
  let connection = Lazy.force connection in
  simulation.connections <- connection :: simulation.connections;
  connection

let encode requests =
  let wire = Buffer.create 256 in
  List.iter (fun request -> Redis.Wire.Request.encode wire request.words) requests;
  Buffer.contents wire

let poll connection =
  match Sequencer.poll_reply connection.sequencer with
  | None -> ()
  | Some (Completed response) ->
      answer connection response;
      connection.state <- Holding_input
  | Some Dropped ->
      ignore (Queue.take connection.expected : request);
      connection.state <- Holding_input

let feed simulation connection input =
  let handling = Queue.peek_opt connection.unhandled in
  let stepped = Result.bind (Sequencer.stash connection.sequencer input) (fun () -> Sequencer.step connection.sequencer) in
  observe simulation ~handling;
  match stepped with
  | Error error -> fail "a well-formed request is rejected: %s" (Redis.Wire.Assembly_error.message error)
  | Ok Exhausted -> connection.state <- Ready_for_input
  | Ok (Replied response) ->
      answer connection response;
      ignore (Queue.take connection.unhandled : request);
      connection.state <- Holding_input
  | Ok Awaiting ->
      ignore (Queue.take connection.unhandled : request);
      connection.state <- Awaiting_unit;
      connection.woken <- false;
      poll connection

let expect connection requests =
  List.iter
    (fun request ->
      Queue.add request connection.expected;
      Queue.add request connection.unhandled)
    requests

let take_batch connection =
  match connection.batches with
  | [] -> None
  | batch :: rest ->
      connection.batches <- rest;
      expect connection batch;
      Some (encode batch)

let abandon simulation connection =
  (match Queue.peek_opt connection.expected with
  | Some { words = ("LPOP" | "BLPOP") :: _; _ } -> simulation.shared.pops_abandoned <- simulation.shared.pops_abandoned + 1
  | Some _ | None -> ());
  Sequencer.abandon connection.sequencer;
  observe simulation ~handling:None;
  Queue.clear connection.expected;
  Queue.clear connection.unhandled;
  connection.batches <- [];
  connection.state <- Closed

let act simulation connection =
  match connection.state with
  | Closed -> ()
  | Holding_input -> feed simulation connection ""
  | Ready_for_input -> (
      match take_batch connection with None -> connection.state <- Closed | Some input -> feed simulation connection input)
  | Awaiting_unit ->
      if chance simulation 3 then abandon simulation connection
      else if chance simulation 15 then
        Option.iter
          (fun input ->
            match Sequencer.stash connection.sequencer input with
            | Ok () -> ()
            | Error error -> fail "stashed input is rejected: %s" (Redis.Wire.Assembly_error.message error))
          (take_batch connection)
      else begin
        if chance simulation 10 && Option.is_some (Sequencer.wait_timeout connection.sequencer) then begin
          ignore (Sequencer.expire connection.sequencer : Sequencer.cancellation);
          observe simulation ~handling:None
        end;
        if connection.woken || chance simulation 30 then begin
          connection.woken <- false;
          poll connection
        end
      end

let stalled_channel simulation =
  let core () = Random.State.int simulation.random (Simulated.count simulation.cores) in
  let stall =
    match simulation.stall with
    | Some stall when stall.steps_left > 0 -> { stall with steps_left = stall.steps_left - 1 }
    | Some _ | None -> { from = core (); to_ = core (); steps_left = 20 + Random.State.int simulation.random 200 }
  in
  simulation.stall <- Some stall;
  (stall.from, stall.to_)

let deliver_one simulation =
  let stalled = stalled_channel simulation in
  let flowing = List.filter (fun channel -> channel <> stalled) (Simulated.busy_channels simulation.cores) in
  if flowing <> [] then begin
    let from, to_ = pick simulation (Array.of_list flowing) in
    ignore (Simulated.deliver simulation.cores ~from ~to_ : Engine.Message.Kind.t option);
    observe simulation ~handling:None
  end

let step simulation =
  let core = Random.State.int simulation.random (Simulated.count simulation.cores) in
  match Random.State.int simulation.random 100 with
  | roll when roll < 45 -> deliver_one simulation
  | roll when roll < 85 -> act simulation (pick simulation (Array.of_list simulation.connections))
  | roll when roll < 93 ->
      let engine = Simulated.engine simulation.cores core in
      if Engine.needs_sweep engine then begin
        Engine.sweep engine;
        Engine.check_invariants engine;
        observe simulation ~handling:None
      end
  | _ -> Simulated.advance_clock simulation.cores core ~micros:(Random.State.int simulation.random 50)

let unfinished connection = connection.state <> Closed

let rec run_to_completion simulation =
  Simulated.settle simulation.cores;
  observe simulation ~handling:None;
  let progressed =
    List.fold_left
      (fun progressed connection ->
        let before = (connection.state, Queue.length connection.expected, List.length connection.batches) in
        (match connection.state with
        | Awaiting_unit -> poll connection
        | Ready_for_input | Holding_input -> act simulation connection
        | Closed -> ());
        progressed || before <> (connection.state, Queue.length connection.expected, List.length connection.batches))
      false simulation.connections
  in
  if progressed || Simulated.busy_channels simulation.cores <> [] then run_to_completion simulation
  else
    match List.filter unfinished simulation.connections with
    | [] -> ()
    | blocked ->
        List.iter
          (fun connection ->
            if not (Sequencer.waits_for_other_connections connection.sequencer) then
              fail "a unit that waits for no other connection never completes";
            ignore (Sequencer.expire connection.sequencer : Sequencer.cancellation);
            observe simulation ~handling:None)
          blocked;
        run_to_completion simulation

let call simulation ~core words =
  let reply = ref None in
  let request =
    request words
      (Satisfying
         ( "captured",
           fun response ->
             reply := Some response;
             true ))
  in
  let connection = connect simulation ~core [ [ request ] ] in
  run_to_completion simulation;
  assert (connection.state = Closed);
  Option.get !reply

let unique_tag =
  let issued = ref 0 in
  fun () ->
    incr issued;
    Printf.sprintf "tag-%d" !issued

let private_request simulation model keys =
  let key () = pick simulation keys in
  match Random.State.int simulation.random 8 with
  | 0 ->
      let key = key () in
      [ request [ "GET"; key ] (Exactly (Private_model.get model key)) ]
  | 1 ->
      let key = key () and value = unique_tag () in
      [ request [ "SET"; key; value ] (Exactly (Private_model.set model key value)) ]
  | 2 ->
      let keys = [ key (); key () ] in
      [ request ("DEL" :: keys) (Exactly (Private_model.delete model keys)) ]
  | 3 ->
      let key = key () and elements = [ unique_tag (); unique_tag () ] in
      [ request ("RPUSH" :: key :: elements) (Exactly (Private_model.push model key elements)) ]
  | 4 ->
      let key = key () in
      [ request [ "LPOP"; key ] (Exactly (Private_model.pop model key)) ]
  | 5 ->
      let keys = [ key (); key (); key () ] in
      [ request ("MGET" :: keys) (Exactly (Array (List.map (Private_model.get_among_many model) keys))) ]
  | 6 ->
      let pairs = [ (key (), unique_tag ()); (key (), unique_tag ()); (key (), unique_tag ()) ] in
      List.iter (fun (key, value) -> ignore (Private_model.set model key value : Response.t)) pairs;
      [ request ("MSET" :: List.concat_map (fun (key, value) -> [ key; value ]) pairs) (Exactly ok) ]
  | _ ->
      let key = key () in
      [ request [ "BLPOP"; key; "5" ] (Exactly (Private_model.pop_with_key model key)) ]

let transaction commands expectation =
  let queue words = { words; expectation = Exactly queued; touches = [] } in
  [ request [ "MULTI" ] (Exactly ok) ]
  @ List.map queue commands
  @ [ { words = [ "EXEC" ]; expectation; touches = List.concat_map touched commands } ]

let private_transaction simulation model keys =
  let commands =
    List.concat (List.init (1 + Random.State.int simulation.random 4) (fun _ -> private_request simulation model keys))
  in
  let replies =
    List.map (fun request -> match request.expectation with Exactly reply -> reply | Satisfying _ -> Response.Null) commands
  in
  transaction (List.map (fun request -> request.words) commands) (Exactly (Array replies))

let both_halves_agree : Response.t -> bool = function Array [ left; right ] -> left = right | _ -> false

let version : Response.t -> int option = function
  | Null -> Some 0
  | Bulk_string version -> int_of_string_opt version
  | _ -> None

let shared_request simulation ~connection_number ~versions_seen =
  let shared = simulation.shared in
  let pair = Random.State.int simulation.random (Array.length shared.pairs) in
  let left, right = shared.pairs.(pair) in
  let not_older reply =
    match version reply with
    | Some version when version >= versions_seen.(pair) ->
        versions_seen.(pair) <- version;
        true
    | Some _ | None -> false
  in
  let one_version_not_older : Response.t -> bool = function
    | Array [ left; right ] -> left = right && not_older left
    | _ -> false
  in
  let next_version () =
    shared.versions_written.(pair) <- shared.versions_written.(pair) + 1;
    string_of_int shared.versions_written.(pair)
  in
  let writes_this_pair = connection_number = pair + 2 in
  let consume element =
    shared.consumed <- element :: shared.consumed;
    true
  in
  let offered () =
    let element = unique_tag () in
    shared.offered <- element :: shared.offered;
    element
  in
  match Random.State.int simulation.random 10 with
  | 0 when writes_this_pair ->
      let version = next_version () in
      [ request [ "MSET"; left; version; right; version ] (Exactly ok) ]
  | 3 when writes_this_pair ->
      let version = next_version () in
      transaction [ [ "SET"; right; version ]; [ "SET"; left; version ] ] (Exactly (Array [ ok; ok ]))
  | 0 | 1 | 3 ->
      [
        request [ "MGET"; left; right ] (Satisfying ("both halves hold one version, no older than seen", one_version_not_older));
      ]
  | 2 | 9 ->
      let first, second = if Random.State.bool simulation.random then (left, right) else (right, left) in
      List.map
        (fun half -> request [ "GET"; half ] (Satisfying ("holds a version no older than seen", not_older)))
        [ first; second ]
  | 4 ->
      let first, second = pick simulation shared.paired_queues and element = unique_tag () in
      transaction
        [ [ "RPUSH"; first; element ]; [ "RPUSH"; second; element ] ]
        (Satisfying ("both queues grow alike", both_halves_agree))
  | 5 ->
      let first, second = pick simulation shared.paired_queues in
      transaction [ [ "LPOP"; second ]; [ "LPOP"; first ] ] (Satisfying ("both queues pop the same element", both_halves_agree))
  | 6 ->
      let queue = pick simulation shared.queues and elements = [ offered (); offered () ] in
      let acknowledged : Response.t -> bool = function
        | Integer _ ->
            shared.acknowledged <- elements @ shared.acknowledged;
            true
        | _ -> false
      in
      [ request ("RPUSH" :: queue :: elements) (Satisfying ("the queue grows", acknowledged)) ]
  | 7 ->
      let queue = pick simulation shared.queues in
      let popped : Response.t -> bool = function Bulk_string element -> consume element | Null -> true | _ -> false in
      [ request [ "LPOP"; queue ] (Satisfying ("pops an element or nothing", popped)) ]
  | _ ->
      let queue = pick simulation shared.queues in
      let popped : Response.t -> bool = function
        | Array [ Bulk_string key; Bulk_string element ] -> key = queue && consume element
        | Null -> true
        | _ -> false
      in
      [ request [ "BLPOP"; queue; "5" ] (Satisfying ("is handed an element or times out", popped)) ]

let script simulation ~connection_number =
  let model = Private_model.create () in
  let versions_seen = Array.make (Array.length simulation.shared.pairs) 0 in
  let keys = Array.init 4 (Printf.sprintf "own:%d:%d" connection_number) in
  let requests =
    List.concat
      (List.init
         (5 + Random.State.int simulation.random 25)
         (fun _ ->
           match Random.State.int simulation.random 10 with
           | roll when roll < 4 -> private_request simulation model keys
           | roll when roll < 6 -> private_transaction simulation model keys
           | _ -> shared_request simulation ~connection_number ~versions_seen))
  in
  let rec batches = function
    | [] -> []
    | requests ->
        let size = 1 + Random.State.int simulation.random 4 in
        List.filteri (fun position _ -> position < size) requests
        :: batches (List.filteri (fun position _ -> position >= size) requests)
  in
  batches requests

let drained simulation queue =
  let rec drain elements =
    match call simulation ~core:0 [ "LPOP"; queue ] with
    | Bulk_string element -> drain (element :: elements)
    | Null -> elements
    | reply -> fail "draining %s: unexpected %s" queue (show reply)
  in
  drain []

let simulate seed =
  let random = Random.State.make [| seed |] in
  let core_count = 2 + Random.State.int random 3 in
  let bucket_bits = if Random.State.bool random then Random.State.int random 3 else Simulated.default_bucket_bits in
  let on_shard shard name = Simulated.key_on ~cores:core_count ~shard:(shard mod core_count) name in
  let across_shards name index =
    (on_shard index (Printf.sprintf "%s:%d:a" name index), on_shard (index + 1) (Printf.sprintf "%s:%d:b" name index))
  in
  let shared =
    {
      pairs = Array.init 3 (across_shards "pair");
      versions_written = Array.make 3 0;
      paired_queues = Array.init 2 (across_shards "paired-queue");
      queues = Array.init 3 (fun index -> on_shard index (Printf.sprintf "queue:%d" index));
      offered = [];
      acknowledged = [];
      consumed = [];
      pops_abandoned = 0;
    }
  in
  let recorder = Engine.Recorder.create () in
  let simulation =
    {
      random;
      cores = Simulated.create ~bucket_bits ~recorder core_count;
      recorder;
      shared;
      connections = [];
      stall = None;
      units = [];
      locks = [];
    }
  in
  for connection_number = 0 to 3 + Random.State.int random 6 do
    Simulated.advance_clock simulation.cores (connection_number mod core_count) ~micros:(Random.State.int random 1000);
    ignore (connect simulation ~core:(connection_number mod core_count) (script simulation ~connection_number) : connection)
  done;
  for _ = 1 to 400 + Random.State.int random 1200 do
    step simulation
  done;
  run_to_completion simulation;
  List.iter
    (fun connection ->
      if not (Queue.is_empty connection.expected) then fail "%d requests were never answered" (Queue.length connection.expected))
    simulation.connections;
  Array.iter
    (fun (left, right) ->
      if not (both_halves_agree (call simulation ~core:0 [ "MGET"; left; right ])) then
        fail "the pair %s / %s ends torn" left right)
    shared.pairs;
  Array.iter
    (fun (first, second) ->
      if drained simulation first <> drained simulation second then
        fail "the queues %s and %s end with different elements" first second)
    shared.paired_queues;
  let left_behind = List.concat_map (drained simulation) (Array.to_list shared.queues) in
  let taken = List.sort String.compare (shared.consumed @ left_behind) in
  let lost = List.filter (fun element -> not (List.mem element taken)) shared.acknowledged in
  if List.sort_uniq String.compare taken <> taken then fail "an element is handed out twice";
  if not (List.for_all (fun element -> List.mem element shared.offered) taken) then fail "an element appears that nobody pushed";
  if List.length lost > shared.pops_abandoned then
    fail "%d pushed elements are lost with only %d abandoned pops" (List.length lost) shared.pops_abandoned;
  Simulated.check_invariants simulation.cores;
  if simulation.locks <> [] then fail "%d locks are still held at rest" (List.length simulation.locks);
  if not (Simulated.are_quiescent simulation.cores) then fail "the cores do not come to rest";
  true

let () =
  let property =
    QCheck2.Test.make ~count:300 ~name:"interleaved connections on several cores stay serializable" QCheck2.Gen.int simulate
  in
  Alcotest.run "simulation" [ ("deterministic", [ QCheck_alcotest.to_alcotest property ]) ]
