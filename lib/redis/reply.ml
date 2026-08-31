let server_name = "meepo"
let server_version = "0.1.0"
let protocol_version = 3L
let ok = Frame.Simple_string "OK"
let pong = Frame.Simple_string "PONG"
let null = Frame.Null

let hello =
  Frame.Map
    [
      (Frame.Bulk_string "server", Frame.Bulk_string server_name);
      (Frame.Bulk_string "version", Frame.Bulk_string server_version);
      (Frame.Bulk_string "proto", Frame.Integer protocol_version);
      (Frame.Bulk_string "mode", Frame.Bulk_string "standalone");
      (Frame.Bulk_string "role", Frame.Bulk_string "master");
      (Frame.Bulk_string "modules", Frame.Array []);
    ]

let integer number = Frame.Integer (Int64.of_int number)
let bulk content = Frame.Bulk_string content
let array items = Frame.Array items
let bulk_array items = Frame.Array (List.map (fun item -> Frame.Bulk_string item) items)

let optional_bulk_array items =
  Frame.Array (List.map (function None -> Frame.Null | Some item -> Frame.Bulk_string item) items)

let error message = Frame.Simple_error message
