include Stdlib.Seq

(** Non-empty lines, trimmed. *)
let lines s =
  String.split_on_char '\n' s |> List.to_seq |> map String.trim |> filter (( <> ) "")

let sum = fold_left ( + ) 0
let product = fold_left ( * ) 1
