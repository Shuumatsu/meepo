(** The one monotonic source every allocator reads.

    It is read-only after initialisation, so allocators on different domains never contend over it. On aarch64 it is
    [CNTVCT_EL0], elsewhere [CLOCK_MONOTONIC]. *)

val now : unit -> int
(** Raw source ticks elapsed since process start. What a tick is worth is the source's business; an allocator only relies on the
    value never decreasing. *)
