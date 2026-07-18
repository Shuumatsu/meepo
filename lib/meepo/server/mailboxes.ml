module Core_id = Meepo_core.Cores.Core_id

type 'message t = (Core_id.t * 'message) Eio.Stream.t array

let create ~cores = Array.init cores (fun _ -> Eio.Stream.create max_int)
let inbox mailboxes core = mailboxes.(Core_id.to_int core)

let outgoing mailboxes core =
  {
    Meepo_core.Cores.core;
    cores = Array.length mailboxes;
    send = (fun to_ message -> Eio.Stream.add (inbox mailboxes to_) (core, message));
  }

let next_incoming mailboxes core = Eio.Stream.take (inbox mailboxes core)
