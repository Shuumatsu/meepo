type t = String of string | List of List_value.t

let kind value = match value with String _ -> Value_kind.String | List _ -> Value_kind.List
