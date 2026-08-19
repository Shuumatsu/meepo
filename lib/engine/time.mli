type error = Negative | Overflow

module Span : sig
  type t = private int64

  val of_ms : int64 -> (t, error) result
  val to_ms : t -> int64
end

module Instant : sig
  type t = private int64

  val of_monotonic_ms : int64 -> (t, error) result
  val to_monotonic_ms : t -> int64
  val compare : t -> t -> int
  val add : t -> Span.t -> (t, error) result
  val remaining : now:t -> deadline:t -> Span.t option
end
