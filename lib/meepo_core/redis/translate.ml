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
