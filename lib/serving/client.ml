type t = { id : Client_id.t; peer : Eio.Net.Sockaddr.stream; sink : Sink.t; close : unit -> unit }

let id client = client.id
let peer client = client.peer
let sink client = client.sink
let close client = client.close ()

module Internal = struct
  let create ~id ~peer ~sink ~close = { id; peer; sink; close }
end
