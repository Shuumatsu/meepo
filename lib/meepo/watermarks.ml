type t = { high : int; low : int }
type inverted = { high : int; low : int }

let create ~high ~low : (t, inverted) result = if low < high then Ok { high; low } else Error { high; low }
let split (watermarks : t) ~shares = create ~high:(watermarks.high / shares) ~low:(watermarks.low / shares)
let admits (watermarks : t) ~was_open ~used = if was_open then used < watermarks.high else used <= watermarks.low
