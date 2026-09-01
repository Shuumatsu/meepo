type invocation = unit -> unit
type sender = invocation Eio.Stream.t
type receiver = invocation Eio.Stream.t
type create_error = Invalid_capacity of int
type execution_error = Callback_raised of exn
type 'a pending = ('a, execution_error) result Eio.Promise.t

let create ~capacity =
  if capacity < 0 then Error (Invalid_capacity capacity)
  else
    let stream = Eio.Stream.create capacity in
    Ok (stream, stream)

let submit sender callback =
  let pending, resolve = Eio.Promise.create () in
  let invocation () =
    let outcome = match callback () with value -> Ok value | exception error -> Error (Callback_raised error) in
    Eio.Promise.resolve resolve outcome
  in
  Eio.Stream.add sender invocation;
  pending

let await = Eio.Promise.await
let call sender callback = await (submit sender callback)
let execute_one receiver = Eio.Stream.take receiver ()

let run receiver =
  while true do
    execute_one receiver
  done
