type t = {
  backlog : int;
  reuse_addr : bool;
  max_connections : int;
  read_chunk_bytes : int;
  initial_output_buffer_bytes : int;
  max_pending_output_bytes : int;
}

let default =
  {
    backlog = 4096;
    reuse_addr = true;
    max_connections = 10_000;
    read_chunk_bytes = 16 * 1024;
    initial_output_buffer_bytes = 16 * 1024;
    max_pending_output_bytes = 64 * 1024 * 1024;
  }
