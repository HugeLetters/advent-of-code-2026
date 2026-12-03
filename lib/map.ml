(* Layer 2: may use the layer 1 modules (Infix, Option, Seq) and Stdlib. *)

open Infix
include Stdlib.Map

let fold_by (module M : S) get_key fold acc seq =
  Seq.fold_left
    (fun group_map element ->
      M.update (get_key element)
        (Option.value ~default:acc >> fold element >> Option.some)
        group_map)
    M.empty seq

let count_by (module M : S) fold = fold_by (module M) fold (fun _ x -> x + 1) 0
let count (module M : S) = count_by (module M) Fun.id
