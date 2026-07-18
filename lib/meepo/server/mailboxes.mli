type 'message t

val create : cores:int -> 'message t
val outgoing : 'message t -> Meepo_core.Cores.Core_id.t -> 'message Meepo_core.Cores.mailbox
val next_incoming : 'message t -> Meepo_core.Cores.Core_id.t -> Meepo_core.Cores.Core_id.t * 'message
