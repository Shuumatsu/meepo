type t = {
  backlog : int;
  reuse_addr : bool;
  max_connections : int;
  read_chunk_bytes : int;  (** Size of the buffer handed to each socket read. *)
  output_initial_bytes : int;  (** Initial size of a connection's output buffer. *)
  output_limit_bytes : int;
      (** Checked after each frame is appended. A connection whose unwritten
          output exceeds this is closed with {!Disconnect.Output_limit_exceeded}. *)
}

val default : t
