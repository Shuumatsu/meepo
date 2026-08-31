type t = {
  backlog : int;
  reuse_addr : bool;
  max_connections : int;
  read_chunk_bytes : int;
  output_initial_bytes : int;
  output_limit_bytes : int;
}

let default =
  {
    backlog = 4096;
    reuse_addr = true;
    max_connections = 10_000;
    read_chunk_bytes = 16 * 1024;
    output_initial_bytes = 16 * 1024;
    output_limit_bytes = 64 * 1024 * 1024;
  }
