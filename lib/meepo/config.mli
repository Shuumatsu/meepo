type connection_limits = {
  output : Watermarks.t;
  receive_chunk_size : int;
  unprocessed_input_limit : int;
  transaction_queue : Meepo_core.Redis.Transaction_queue_limits.t;
  max_frames_before_yield : int;
}

type t = {
  listen_address : Eio.Net.Sockaddr.stream;
  backlog : int;
  cores : int;
  max_connections : int;
  global_output : Watermarks.t;
  limits : connection_limits;
  vll_bucket_bits : int;
}

type error =
  | Zero of { name : string }
  | Too_many_cores of { cores : int }
  | Fewer_connections_than_cores of { max_connections : int; cores : int }
  | Global_output_too_small of { cores : int; inverted : Watermarks.inverted }
  | Vll_bucket_bits_out_of_range of { vll_bucket_bits : int }
  | Input_limit_below_receive_chunk of { unprocessed_input_limit : int; receive_chunk_size : int }

type validated = private { settings : t; core_output : Watermarks.t }

val default : t
val validate : t -> (validated, error) result
val connection_permits : validated -> core:int -> int
val pp_error : Format.formatter -> error -> unit
