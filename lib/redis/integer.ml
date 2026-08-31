let minimum_scalable = Int64.div Int64.min_int 10L

let of_string text =
  let length = String.length text in
  if length = 0 then None
  else if String.equal text "0" then Some 0L
  else
    let negative = text.[0] = '-' in
    let start = if negative then 1 else 0 in
    if start >= length || text.[start] < '1' || text.[start] > '9' then None
    else
      let rec accumulate index accumulated =
        if index >= length then
          if negative then Some accumulated
          else if Int64.equal accumulated Int64.min_int then None
          else Some (Int64.neg accumulated)
        else
          match text.[index] with
          | '0' .. '9' as character ->
              if Int64.compare accumulated minimum_scalable < 0 then None
              else
                let scaled = Int64.mul accumulated 10L in
                let next = Int64.sub scaled (Int64.of_int (Char.code character - Char.code '0')) in
                if Int64.compare next scaled > 0 then None else accumulate (index + 1) next
          | _ -> None
      in
      accumulate start 0L

let to_int number =
  if Int64.compare number (Int64.of_int min_int) >= 0 && Int64.compare number (Int64.of_int max_int) <= 0 then
    Some (Int64.to_int number)
  else None
