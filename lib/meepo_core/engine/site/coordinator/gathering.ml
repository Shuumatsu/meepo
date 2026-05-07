type t = { split : Split.t; outcomes : Operation.outcome list option array }

let holding split outcomes = { split; outcomes = Array.of_list outcomes }
let awaiting_every_part split = { split; outcomes = Array.make (Split.part_count split) None }

let fill gathering ~from outcomes =
  let part = Split.part_on gathering.split from in
  if Option.is_some gathering.outcomes.(part) then invalid_arg "Gathering.fill: a part reports its outcomes once";
  { gathering with outcomes = Array.mapi (fun other held -> if other = part then Some outcomes else held) gathering.outcomes }

let missing gathering =
  Array.fold_left (fun missing outcomes -> if Option.is_none outcomes then missing + 1 else missing) 0 gathering.outcomes

let reassemble gathering = Split.reassemble gathering.split (List.map Option.get (Array.to_list gathering.outcomes))
