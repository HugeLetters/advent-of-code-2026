include Stdlib.Array
open Infix

(** Character grid: [grid.(row).(col)]. with each call converted by [f] *)
let grid_map f = Seq.lines >> Seq.map (String.to_seq >> Seq.map f >> of_seq) >> of_seq

(** Character grid: [grid.(row).(col)]. *)
let grid = grid_map Fun.id
