include Stdlib.Array

let get_opt i arr = if i >= 0 && i < length arr then Some (get arr i) else None
