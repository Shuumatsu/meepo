type action = Data of string | Eof | Block

type t = { mutable actions : action list; mutable batches : string list }

let create actions = { actions; batches = [] }
let batches flow = List.rev flow.batches
let written flow = String.concat "" (batches flow)

module Impl = struct
  type nonrec t = t

  let read_methods = []

  let rec single_read flow buffer =
    match flow.actions with
    | [] | Eof :: _ -> raise End_of_file
    | Block :: _ -> Eio.Fiber.await_cancel ()
    | Data "" :: rest ->
        flow.actions <- rest;
        single_read flow buffer
    | Data chunk :: rest ->
        let length = min (Cstruct.length buffer) (String.length chunk) in
        Cstruct.blit_from_string chunk 0 buffer 0 length;
        flow.actions <- Data (String.sub chunk length (String.length chunk - length)) :: rest;
        length

  let single_write flow buffers =
    let batch = String.concat "" (List.map Cstruct.to_string buffers) in
    flow.batches <- batch :: flow.batches;
    String.length batch

  let copy flow ~src = Eio.Flow.Pi.simple_copy ~single_write flow ~src
  let shutdown _ _ = ()
end

let flow state = Eio.Resource.T (state, Eio.Flow.Pi.two_way (module Impl))
