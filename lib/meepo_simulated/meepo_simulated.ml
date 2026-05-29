module Core_id = Meepo_core.Cores.Core_id
module Engine = Meepo_core.Engine

module Network = struct
  type 'message t = { cores : int; channels : 'message Queue.t array }

  let create ~cores = { cores; channels = Array.init (cores * cores) (fun _ -> Queue.create ()) }
  let channel network ~from ~to_ = network.channels.((from * network.cores) + to_)

  let mailbox network core =
    {
      Meepo_core.Cores.core = Core_id.of_int core;
      cores = network.cores;
      send = (fun to_ message -> Queue.add message (channel network ~from:core ~to_:(Core_id.to_int to_)));
    }

  let busy_channels network =
    List.filter
      (fun (from, to_) -> not (Queue.is_empty (channel network ~from ~to_)))
      (List.init (Array.length network.channels) (fun index -> (index / network.cores, index mod network.cores)))

  let take network ~from ~to_ = Queue.take_opt (channel network ~from ~to_)
  let is_empty network = Array.for_all Queue.is_empty network.channels
end

type t = { network : Engine.Message.t Network.t; clocks : int ref array; engines : Engine.t array }

let default_bucket_bits = 16

let create ?(bucket_bits = default_bucket_bits) ?recorder count =
  let network = Network.create ~cores:count in
  let clocks = Array.init count (fun _ -> ref 0) in
  let engine core =
    Engine.on_core ~mailbox:(Network.mailbox network core)
      ~physical_clock:(fun () -> !(clocks.(core)))
      ~bucket_bits ?recorder ()
  in
  { network; clocks; engines = Array.init count engine }

let count cores = Array.length cores.engines
let engine cores core = cores.engines.(core)
let advance_clock cores core ~micros = cores.clocks.(core) := !(cores.clocks.(core)) + micros
let busy_channels cores = Network.busy_channels cores.network

let deliver cores ~from ~to_ =
  Option.map
    (fun message ->
      let kind = Engine.Message.kind message in
      Engine.receive cores.engines.(to_) ~from:(Core_id.of_int from) message;
      Engine.check_invariants cores.engines.(to_);
      kind)
    (Network.take cores.network ~from ~to_)

let rec deliver_all cores =
  match busy_channels cores with
  | [] -> ()
  | (from, to_) :: _ ->
      ignore (deliver cores ~from ~to_ : Engine.Message.Kind.t option);
      deliver_all cores

let rec settle cores =
  deliver_all cores;
  let sweeping = List.filter Engine.needs_sweep (Array.to_list cores.engines) in
  if sweeping <> [] then begin
    List.iter
      (fun engine ->
        Engine.sweep engine;
        Engine.check_invariants engine)
      sweeping;
    settle cores
  end

let are_quiescent cores = Network.is_empty cores.network && Array.for_all Engine.is_quiescent cores.engines
let check_invariants cores = Array.iter Engine.check_invariants cores.engines

let key_on ~cores ~shard name =
  if shard >= cores then invalid_arg "Meepo_simulated.key_on: no such shard";
  let rec search index =
    let key = Printf.sprintf "%s:%d" name index in
    if Core_id.to_int (Engine.shard_of key ~cores) = shard then key else search (index + 1)
  in
  search 0
