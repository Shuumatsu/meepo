module Limits = struct
  type t = { commands : int; bytes : int }

  let default = { commands = 16 * 1024; bytes = 16 * 1024 * 1024 }
end

module Error = struct
  type t = Not_in_transaction of { command : string } | Nested | Aborted | Queue_full

  let message = function
    | Not_in_transaction { command } -> command ^ " without MULTI"
    | Nested -> "MULTI calls can not be nested"
    | Aborted -> "Transaction discarded because of previous errors."
    | Queue_full -> "transaction queue limit reached"

  let code = function Aborted -> "EXECABORT" | Not_in_transaction _ | Nested | Queue_full -> "ERR"
  let reply error = { Wire.Error_reply.code = code error; message = message error }
end

type transaction = { latest_first : Command.t list; count : int; bytes : int; aborted : bool }
type t = { client_id : int; limits : Limits.t; transaction : transaction option }
type enqueued = No_transaction | Queued of t | Rejected of Error.t

let create ~client_id limits = { client_id; limits; transaction = None }
let client_id session = session.client_id

let multi session =
  match session.transaction with
  | Some _ -> Error Error.Nested
  | None -> Ok { session with transaction = Some { latest_first = []; count = 0; bytes = 0; aborted = false } }

let close session ~command =
  ({ session with transaction = None }, Option.to_result ~none:(Error.Not_in_transaction { command }) session.transaction)

let exec session =
  let closed, transaction = close session ~command:"EXEC" in
  ( closed,
    Result.bind transaction (fun transaction ->
        if transaction.aborted then Error Error.Aborted else Ok (List.rev transaction.latest_first)) )

let discard session =
  let closed, transaction = close session ~command:"DISCARD" in
  (closed, Result.map ignore transaction)

let enqueue session command =
  match session.transaction with
  | None -> No_transaction
  | Some transaction ->
      let bytes = transaction.bytes + Command.payload_length command in
      if transaction.count >= session.limits.commands || bytes > session.limits.bytes then Rejected Error.Queue_full
      else
        let queued =
          { transaction with latest_first = command :: transaction.latest_first; count = transaction.count + 1; bytes }
        in
        Queued { session with transaction = Some queued }

let command_rejected session =
  { session with transaction = Option.map (fun transaction -> { transaction with aborted = true }) session.transaction }
