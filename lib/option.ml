include Stdlib.Option

let map_both ~some ~none = function Some x -> some x | None -> none ()
let get_or fallback = map_both ~some:Fun.id ~none:fallback
let or_else fallback = map_both ~some ~none:fallback
