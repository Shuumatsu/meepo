type t = { code : string; message : string }

let add_escaped buffer byte =
  match byte with
  | '\t' -> Buffer.add_string buffer "\\t"
  | '\r' -> Buffer.add_string buffer "\\r"
  | '\n' -> Buffer.add_string buffer "\\n"
  | '\\' -> Buffer.add_string buffer "\\\\"
  | '\'' -> Buffer.add_string buffer "\\'"
  | '"' -> Buffer.add_string buffer "\\\""
  | ' ' .. '~' -> Buffer.add_char buffer byte
  | _ -> Printf.bprintf buffer "\\x%02x" (Char.code byte)

let escape bytes =
  let buffer = Buffer.create (String.length bytes) in
  String.iter (add_escaped buffer) bytes;
  Buffer.contents buffer
