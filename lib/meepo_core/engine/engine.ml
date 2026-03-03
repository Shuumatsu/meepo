type wrong_type = Operation.wrong_type = Wrong_type

module Unit = Unit

type t = (string -> unit) Shard.t

module Handle = struct
  type 'a state = Waiting | Ready of 'a | Consumed
  type 'a t = { state : 'a state ref; cancel : unit -> unit; abandon : unit -> unit }

  let poll handle =
    match !(handle.state) with
    | Waiting -> None
    | Ready result ->
        handle.state := Consumed;
        Some result
    | Consumed -> invalid_arg "Engine.Handle.poll: the handle has already completed"

  let is_waiter handle = match !(handle.state) with Waiting -> true | Ready _ | Consumed -> false
  let cancel_wait handle = handle.cancel ()
  let abandon handle = handle.abandon ()
end

type 'a submitted = Ready of 'a | Pending of 'a Handle.t

let single_core = Shard.create

let submit shard ~wake:_ unit =
  let outcomes, handoffs = Shard.run shard (Unit.operations unit) in
  List.iter (fun ({ waiter; element } : _ Shard.handoff) -> waiter element) handoffs;
  Ready (Unit.decode unit outcomes)

let pop_front_or_wait shard ~wake key =
  match Shard.pop_front shard key with
  | Error wrong_type -> Ready (Error wrong_type)
  | Ok (Some _ as value) -> Ready (Ok value)
  | Ok None ->
      let state = ref Handle.Waiting in
      let finish value =
        state := Handle.Ready (Ok value);
        wake ()
      in
      let waiter = Shard.wait shard key (fun element -> finish (Some element)) in
      let cancel () = if Option.is_some (Shard.cancel shard waiter) then finish None in
      let abandon () =
        ignore (Shard.cancel shard waiter : (string -> unit) option);
        state := Handle.Consumed
      in
      Pending { state; cancel; abandon }

let is_quiescent shard = not (Shard.has_waiters shard)
