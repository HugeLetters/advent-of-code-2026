include Stdlib.Array
open Infix

(** Character grid: [grid.(row).(col)]. *)
let grid = Seq.lines >> Seq.map (String.to_seq >> of_seq) >> of_seq
