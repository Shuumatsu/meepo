type ('state, 'frame, 'error) t = {
  create : unit -> 'state;
  feed : 'state -> Cstruct.t -> unit;
  next : 'state -> ('frame option, 'error) result;
}
