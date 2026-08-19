let normalize ~start ~stop ~length =
  let start = if start < 0 then start + length else start in
  let stop = if stop < 0 then stop + length else stop in
  let start = max start 0 in
  let stop = min stop (length - 1) in
  if start > stop || start >= length then None else Some (start, stop)

let index value ~length =
  let value = if value < 0 then value + length else value in
  if value < 0 || value >= length then None else Some value
