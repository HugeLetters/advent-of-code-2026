include Stdlib.Fun

let map_input fn apply = fun a b -> apply (fn a) (fn b)
