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

type validated = { settings : t; core_output : Watermarks.t }

let max_cores = 4096
let kibibyte = 1024
let mebibyte = 1024 * kibibyte
let frame_overhead_allowance = mebibyte

let watermarks ~high ~low =
  match Watermarks.create ~high ~low with
  | Ok watermarks -> watermarks
  | Error _ -> invalid_arg "Config: a default low watermark lies below its high watermark"

let default =
  {
    listen_address = `Tcp (Eio.Net.Ipaddr.V4.any, 6380);
    backlog = 1024;
    cores = Domain.recommended_domain_count ();
    max_connections = 64 * kibibyte;
    global_output = watermarks ~high:(256 * mebibyte) ~low:(224 * mebibyte);
    limits =
      {
        output = watermarks ~high:(256 * kibibyte) ~low:(64 * kibibyte);
        receive_chunk_size = 16 * kibibyte;
        unprocessed_input_limit = Meepo_core.Redis.Wire.Request.max_bulk_length + frame_overhead_allowance;
        transaction_queue = Meepo_core.Redis.Transaction_queue_limits.default;
        max_frames_before_yield = 64;
      };
    vll_bucket_bits = 16;
  }

let ( let* ) = Result.bind
let at_least_one name value = if value < 1 then Error (Zero { name }) else Ok ()

let validate config =
  let { receive_chunk_size; unprocessed_input_limit; max_frames_before_yield; _ } = config.limits in
  let* () = at_least_one "max_connections" config.max_connections in
  let* () = at_least_one "cores" config.cores in
  let* () = at_least_one "backlog" config.backlog in
  let* () = at_least_one "receive_chunk_size" receive_chunk_size in
  let* () = at_least_one "max_frames_before_yield" max_frames_before_yield in
  let* () = if config.cores > max_cores then Error (Too_many_cores { cores = config.cores }) else Ok () in
  let* () =
    if config.max_connections < config.cores then
      Error (Fewer_connections_than_cores { max_connections = config.max_connections; cores = config.cores })
    else Ok ()
  in
  let* () =
    if config.vll_bucket_bits < 0 || config.vll_bucket_bits > Meepo_core.Vll.max_bucket_bits then
      Error (Vll_bucket_bits_out_of_range { vll_bucket_bits = config.vll_bucket_bits })
    else Ok ()
  in
  let* () =
    if unprocessed_input_limit < receive_chunk_size then
      Error (Input_limit_below_receive_chunk { unprocessed_input_limit; receive_chunk_size })
    else Ok ()
  in
  Watermarks.split config.global_output ~shares:config.cores
  |> Result.map (fun core_output -> { settings = config; core_output })
  |> Result.map_error (fun inverted -> Global_output_too_small { cores = config.cores; inverted })

let connection_permits { settings; _ } ~core =
  (settings.max_connections / settings.cores) + if core < settings.max_connections mod settings.cores then 1 else 0

let pp_error formatter = function
  | Zero { name } -> Format.fprintf formatter "%s must be at least 1" name
  | Too_many_cores { cores } -> Format.fprintf formatter "%d cores exceed the limit of %d" cores max_cores
  | Fewer_connections_than_cores { max_connections; cores } ->
      Format.fprintf formatter "max_connections (%d) must give each of the %d cores a connection" max_connections cores
  | Global_output_too_small { cores; inverted = { high; low } } ->
      Format.fprintf formatter "the global output watermarks split over %d cores invert: low %d is not below high %d" cores low
        high
  | Vll_bucket_bits_out_of_range { vll_bucket_bits } ->
      Format.fprintf formatter "vll_bucket_bits (%d) must lie between 0 and %d" vll_bucket_bits Meepo_core.Vll.max_bucket_bits
  | Input_limit_below_receive_chunk { unprocessed_input_limit; receive_chunk_size } ->
      Format.fprintf formatter "unprocessed_input_limit (%d) must hold one received chunk (%d)" unprocessed_input_limit
        receive_chunk_size
