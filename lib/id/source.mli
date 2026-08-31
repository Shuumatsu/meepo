(** The one monotonic source every allocator reads.

    It is read-only after initialisation, so allocators on different domains never contend over it. *)

val now : unit -> int
(** Nanoseconds elapsed since source initialisation. The underlying clock resolution may be coarser than one nanosecond. *)
