type cancel_cause = Expired | Peer_closed

type t =
  | Blocking_pop of {
      handle : (string option, Engine.wrong_type) result Engine.Handle.t;
      key : string;
      timeout : Command.Blocking_timeout.t;
      cancelled : cancel_cause option;
    }
  | Response of Wire.Response.t Engine.Handle.t

type cancellation = Issued | Ignored
type completion = Completed of Wire.Response.t | Dropped

let blocking_pop handle ~key ~timeout = Blocking_pop { handle; key; timeout; cancelled = None }
let response handle = Response handle
let waits_for_other_connections = function Blocking_pop { handle; _ } -> Engine.Handle.is_waiter handle | Response _ -> false

let wait_timeout = function
  | Blocking_pop { timeout; cancelled = None; _ } -> Some timeout
  | Blocking_pop { cancelled = Some _; _ } | Response _ -> None

let cancel_for cause pending =
  match pending with
  | Blocking_pop ({ cancelled = None; _ } as wait) ->
      Engine.Handle.cancel_wait wait.handle;
      (Blocking_pop { wait with cancelled = Some cause }, Issued)
  | Blocking_pop { cancelled = Some _; _ } | Response _ -> (pending, Ignored)

let expire = cancel_for Expired
let cancel_for_peer_close = cancel_for Peer_closed

let poll_reply = function
  | Response handle -> Option.map (fun response -> Completed response) (Engine.Handle.poll handle)
  | Blocking_pop { handle; key; cancelled; _ } ->
      Option.map
        (fun popped ->
          match (popped, cancelled) with
          | Ok None, Some Peer_closed -> Dropped
          | (Ok _ | Error _), (Some _ | None) -> Completed (Reply.blocking_pop key popped))
        (Engine.Handle.poll handle)

let abandon = function
  | Blocking_pop { handle; _ } -> Engine.Handle.abandon handle
  | Response handle -> Engine.Handle.abandon handle
