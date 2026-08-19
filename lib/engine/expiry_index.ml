type entry = { deadline : Time.Instant.t; key : string; revision : int64 }
type t = { mutable entries : entry option array; mutable length : int }

let create () = { entries = Array.make 16 None; length = 0 }

let compare left right =
  let by_deadline = Time.Instant.compare left.deadline right.deadline in
  if by_deadline <> 0 then by_deadline
  else
    let by_key = String.compare left.key right.key in
    if by_key <> 0 then by_key else Int64.compare left.revision right.revision

let get index position = Option.get index.entries.(position)

let ensure_capacity index =
  if index.length = Array.length index.entries then (
    let grown = Array.make (index.length * 2) None in
    Array.blit index.entries 0 grown 0 index.length;
    index.entries <- grown)

let swap index left right =
  let value = index.entries.(left) in
  index.entries.(left) <- index.entries.(right);
  index.entries.(right) <- value

let push index entry =
  ensure_capacity index;
  let position = ref index.length in
  index.entries.(!position) <- Some entry;
  index.length <- index.length + 1;
  while !position > 0 do
    let parent = (!position - 1) / 2 in
    if compare (get index parent) (get index !position) <= 0 then position := 0
    else (
      swap index parent !position;
      position := parent)
  done

let peek index = if index.length = 0 then None else index.entries.(0)

let pop index =
  match peek index with
  | None -> None
  | Some root ->
      index.length <- index.length - 1;
      index.entries.(0) <- index.entries.(index.length);
      index.entries.(index.length) <- None;
      let position = ref 0 in
      let continue = ref true in
      while !continue do
        let left = (!position * 2) + 1 in
        if left >= index.length then continue := false
        else
          let right = left + 1 in
          let child = if right < index.length && compare (get index right) (get index left) < 0 then right else left in
          if compare (get index !position) (get index child) <= 0 then continue := false
          else (
            swap index !position child;
            position := child)
      done;
      Some root
