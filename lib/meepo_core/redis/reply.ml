open Wire.Response

let server_name = "meepo"
let ok = Simple_string "OK"
let queued = Simple_string "QUEUED"
let error reply = Simple_error reply
let wrong_type = Simple_error { code = "WRONGTYPE"; message = "Operation against a key holding the wrong kind of value" }
let value = function Ok (Some value) -> Bulk_string value | Ok None -> Null | Error Engine.Wrong_type -> wrong_type
let value_or_null = function Ok (Some value) -> Bulk_string value | Ok None | Error Engine.Wrong_type -> Null
let length = function Ok length -> Integer length | Error Engine.Wrong_type -> wrong_type
let count held = Integer (List.length (List.filter Fun.id held))

let blocking_pop key = function
  | Ok (Some element) -> Array [ Bulk_string key; Bulk_string element ]
  | Ok None -> Null
  | Error Engine.Wrong_type -> wrong_type

let pong = function None -> Simple_string "PONG" | Some message -> Bulk_string message

let hello ~client_id =
  Map
    [
      (Bulk_string "server", Bulk_string server_name);
      (Bulk_string "version", Bulk_string Version.current);
      (Bulk_string "proto", Integer Wire.protocol_version);
      (Bulk_string "id", Integer client_id);
      (Bulk_string "mode", Bulk_string "standalone");
      (Bulk_string "role", Bulk_string "master");
      (Bulk_string "modules", Array []);
    ]
