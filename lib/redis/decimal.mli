val of_string : string -> float option
(** Accepts only digits, [.], [e], [E], and signs. Overflowing magnitudes yield an infinity that callers range-check. *)
