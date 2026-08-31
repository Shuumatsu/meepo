type state = { mutable pending : string }
type error = Frame_too_long

let limit = 32

let decoder =
  {
    Meepo_serving.Decoder.create = (fun () -> { pending = "" });
    feed = (fun state chunk -> state.pending <- state.pending ^ Cstruct.to_string chunk);
    next =
      (fun state ->
        match String.index_opt state.pending '\n' with
        | None -> if String.length state.pending > limit then Error Frame_too_long else Ok None
        | Some index ->
            let frame = String.sub state.pending 0 index in
            state.pending <- String.sub state.pending (index + 1) (String.length state.pending - index - 1);
            Ok (Some frame));
  }
