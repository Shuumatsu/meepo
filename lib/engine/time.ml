type error = Negative | Overflow

module Span = struct
  type t = int64

  let of_ms value = if value < 0L then Error Negative else Ok value
  let to_ms value = value
end

module Instant = struct
  type t = int64

  let of_monotonic_ms value = if value < 0L then Error Negative else Ok value
  let to_monotonic_ms value = value
  let compare = Int64.compare

  let add instant span =
    let span = Span.to_ms span in
    if instant > Int64.sub Int64.max_int span then Error Overflow else Ok (Int64.add instant span)

  let remaining ~now ~deadline = if compare deadline now <= 0 then None else Some (Int64.sub deadline now)
end
