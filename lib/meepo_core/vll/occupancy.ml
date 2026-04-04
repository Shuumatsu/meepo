type t = { counts : int array; mutable total : int }

let create ~index_count = { counts = Array.make index_count 0; total = 0 }

let contention occupancy index =
  List.fold_left (fun sum contender -> sum + occupancy.counts.(contender)) 0 (Access.contenders index)

let conflicts occupancy access = Access.exists (fun index -> contention occupancy index > 0) access

let occupy occupancy access =
  Access.iter (fun index -> occupancy.counts.(index) <- occupancy.counts.(index) + 1) access;
  occupancy.total <- occupancy.total + Access.length access

let release occupancy access =
  Access.iter
    (fun index ->
      if occupancy.counts.(index) = 0 then invalid_arg "Vll: an access is released more often than it is occupied";
      occupancy.counts.(index) <- occupancy.counts.(index) - 1)
    access;
  occupancy.total <- occupancy.total - Access.length access

let is_vacant occupancy = occupancy.total = 0

let counts_exactly occupancy accesses =
  let expected = Hashtbl.create 16 in
  let count index = Hashtbl.replace expected index (1 + Option.value ~default:0 (Hashtbl.find_opt expected index)) in
  List.iter (Access.iter count) accesses;
  Hashtbl.fold (fun index count matches -> matches && occupancy.counts.(index) = count) expected true
  && occupancy.total = Hashtbl.fold (fun _ count sum -> sum + count) expected 0
