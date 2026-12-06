let sum from to_ fn =
  let rec go i acc = if i > to_ then acc else go (i + 1) (acc + fn i) in
  go from 0
