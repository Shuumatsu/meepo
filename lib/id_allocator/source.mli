(** The one monotonic source every allocator reads, shared read-only so that allocators never contend over it. *)

val now : unit -> int
(** Nanoseconds since initialisation. Calls closer together than the clock's resolution return the same value. *)
