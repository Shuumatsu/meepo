type t = { unprocessed : Unprocessed.t; mutable scanner : Scanner.t }

let create ~unprocessed_limit = { unprocessed = Unprocessed.create ~limit:unprocessed_limit; scanner = Scanner.start }

let stash t arrived =
  Result.map_error (fun `Limit_exceeded -> Assembly_error.Input_limit_exceeded) (Unprocessed.append t.unprocessed arrived)

let rec next t =
  match Scanner.scan t.scanner t.unprocessed with
  | Error error -> Error (Assembly_error.Protocol error)
  | Ok (Incomplete scanner) ->
      t.scanner <- scanner;
      Ok None
  | Ok (Complete { frame; length }) -> begin
      t.scanner <- Scanner.start;
      Unprocessed.consume t.unprocessed length;
      match frame with None -> next t | Some _ -> Ok frame
    end
