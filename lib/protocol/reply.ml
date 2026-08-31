let server_name = "meepo"
let server_version = "0.1.0"
let protocol_version = 3L
let ok = Resp.Simple_string "OK"
let pong = Resp.Simple_string "PONG"
let null = Resp.Null

let hello =
  Resp.Map
    [
      (Resp.Bulk_string "server", Resp.Bulk_string server_name);
      (Resp.Bulk_string "version", Resp.Bulk_string server_version);
      (Resp.Bulk_string "proto", Resp.Integer protocol_version);
      (Resp.Bulk_string "mode", Resp.Bulk_string "standalone");
      (Resp.Bulk_string "role", Resp.Bulk_string "master");
      (Resp.Bulk_string "modules", Resp.Array []);
    ]

let integer number = Resp.Integer (Int64.of_int number)
let bulk content = Resp.Bulk_string content
let array items = Resp.Array items
let bulk_array items = Resp.Array (List.map (fun item -> Resp.Bulk_string item) items)
let optional_bulk_array items = Resp.Array (List.map (function None -> Resp.Null | Some item -> Resp.Bulk_string item) items)
let error message = Resp.Simple_error message
