type t = String of Meepo_storage.String_value.t | List of Meepo_storage.List_value.t

let kind = function String _ -> Value_kind.String | List _ -> Value_kind.List
