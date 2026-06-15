module Translate = struct
  module Unit = Engine.Unit
  
  let command ~client_id (command : Command.t) =
    match command with
    | Get { key } -> Unit.map Reply.value (Unit.get key)
    | Set { key; value } -> Unit.map (fun () -> Reply.ok) (Unit.set key value)
    | Get_many { keys } ->
        Unit.map (fun values -> Wire.Response.Array (List.map Reply.value_or_null values)) (Unit.all (List.map Unit.get keys))
    | Set_many { pairs } ->
        Unit.map (fun (_ : unit list) -> Reply.ok) (Unit.all (List.map (fun (key, value) -> Unit.set key value) pairs))
    | Delete { keys } -> Unit.map Reply.count (Unit.all (List.map Unit.delete keys))
    | Push_back { key; elements } -> Unit.map Reply.length (Unit.push_back key elements)
    | Pop_front { key } -> Unit.map Reply.value (Unit.pop_front key)
    | Pop_front_blocking { key; timeout = _ } -> Unit.map (Reply.blocking_pop key) (Unit.pop_front key)
    | Ping { message } -> Unit.return (Reply.pong message)
    | Hello -> Unit.return (Reply.hello ~client_id)
  
  let transaction ~client_id commands =
    Unit.map (fun replies -> Wire.Response.Array replies) (Unit.all (List.map (command ~client_id) commands))
end

type handled = Replied of Wire.Response.t | Awaiting of Pending.t

let reply_or_pend : Wire.Response.t Engine.submitted -> handled = function
  | Ready response -> Replied response
  | Pending handle -> Awaiting (Pending.response handle)

let run (command : Command.t) ~client_id ~engine ~wake =
  match command with
  | Pop_front_blocking { key; timeout } -> (
      match Engine.pop_front_or_wait engine ~wake key with
      | Ready popped -> Replied (Reply.blocking_pop key popped)
      | Pending handle -> Awaiting (Pending.blocking_pop handle ~key ~timeout))
  | Get _ | Set _ | Get_many _ | Set_many _ | Delete _ | Push_back _ | Pop_front _ | Ping _ | Hello ->
      reply_or_pend (Engine.submit engine ~wake (Translate.command ~client_id command))

let refused error = Replied (Reply.error (Session.Error.reply error))
let reject session error = (Session.command_rejected session, Replied (Reply.error error))

let control_transaction (control : Command.Request.transaction_control) session ~engine ~wake =
  match control with
  | Begin -> (
      match Session.multi session with Ok opened -> (opened, Replied Reply.ok) | Error error -> (session, refused error))
  | Discard -> (
      match Session.discard session with
      | closed, Ok () -> (closed, Replied Reply.ok)
      | closed, Error error -> (closed, refused error))
  | Commit -> (
      match Session.exec session with
      | closed, Error error -> (closed, refused error)
      | closed, Ok queued ->
          let transaction = Translate.transaction ~client_id:(Session.client_id closed) queued in
          (closed, reply_or_pend (Engine.submit engine ~wake transaction)))

let handle_request (frame : Wire.Request.t) session ~engine ~wake =
  match Command.Request.parse ~name:frame.name ~arguments:frame.arguments with
  | Error error -> reject session (Command.Error.reply error)
  | Ok (Transaction control) -> control_transaction control session ~engine ~wake
  | Ok (Command command) -> (
      match Session.enqueue session command with
      | No_transaction -> (session, run command ~client_id:(Session.client_id session) ~engine ~wake)
      | Queued queued -> (queued, Replied Reply.queued)
      | Rejected error -> reject session (Session.Error.reply error))
