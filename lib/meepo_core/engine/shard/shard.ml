module Waiter_id = Waiters.Id

type 'waiter t = { store : Store.t; waiters : 'waiter Waiters.t }
type 'waiter handoff = 'waiter Waiters.handoff = { waiter : 'waiter; element : string }

let create () = { store = Store.create (); waiters = Waiters.create () }
let pop_front shard key = Store.pop_front shard.store key

let execute shard (operation : Operation.t) : Operation.outcome * string option =
  match operation with
  | Get key -> (Got (Store.get shard.store key), None)
  | Set (key, value) ->
      Store.set shard.store key value;
      (Stored, None)
  | Delete key -> (Deleted (Store.delete shard.store key), None)
  | Push_back (key, elements) -> (
      match Store.push_back shard.store key elements with
      | Ok { length; created } -> (Pushed (Ok length), if created then Some key else None)
      | Error wrong_type -> (Pushed (Error wrong_type), None))
  | Pop_front key -> (Popped (pop_front shard key), None)

let run shard operations =
  let outcomes, created = List.split (List.map (execute shard) operations) in
  let supply key () = Result.value ~default:None (pop_front shard key) in
  let hand_off key = Waiters.hand_off shard.waiters key ~pop:(supply key) in
  (outcomes, List.concat_map hand_off (List.filter_map Fun.id created))

let wait shard key waiter = Waiters.enqueue shard.waiters key waiter
let cancel shard id = Waiters.cancel shard.waiters id
let has_waiters shard = Waiters.has_waiters shard.waiters
