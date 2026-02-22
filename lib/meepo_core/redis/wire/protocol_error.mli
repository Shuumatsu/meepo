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

val message : t -> string
