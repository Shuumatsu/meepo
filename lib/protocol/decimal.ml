let accepted character = match character with '0' .. '9' | '.' | 'e' | 'E' | '+' | '-' -> true | _ -> false
let of_string text = if String.length text = 0 || not (String.for_all accepted text) then None else float_of_string_opt text
