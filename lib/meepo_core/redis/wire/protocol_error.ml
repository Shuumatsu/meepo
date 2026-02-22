type t =
  | Expected_array_header of { found : char }
  | Expected_bulk_header of { found : char }
  | Invalid_multibulk_length
  | Invalid_bulk_length
  | Expected_line_feed of { found : char }
  | Multibulk_count_too_long
  | Bulk_count_too_long
  | Empty_header_line
  | Missing_crlf_after_bulk

let printable byte = Error_reply.escape (String.make 1 byte)

let message = function
  | Expected_array_header { found } -> Printf.sprintf "Protocol error: expected '*', got '%s'" (printable found)
  | Expected_bulk_header { found } -> Printf.sprintf "Protocol error: expected '$', got '%s'" (printable found)
  | Invalid_multibulk_length -> "Protocol error: invalid multibulk length"
  | Invalid_bulk_length -> "Protocol error: invalid bulk length"
  | Expected_line_feed { found } -> Printf.sprintf "Protocol error: expected '\\n' after '\\r', got '%s'" (printable found)
  | Multibulk_count_too_long -> "Protocol error: too big mbulk count string"
  | Bulk_count_too_long -> "Protocol error: too big bulk count string"
  | Empty_header_line -> "Protocol error: empty header line"
  | Missing_crlf_after_bulk -> "Protocol error: missing CRLF after bulk payload"
