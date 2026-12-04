include Stdlib.Seq

(** Non-empty lines, trimmed. *)
let lines s =
  String.split_on_char '\n' s |> List.to_seq |> map String.trim |> filter (( <> ) "")

let sum = fold_left ( + ) 0
let product = fold_left ( * ) 1

let reduce reducer =
  fold_left
    (fun acc value ->
      (match acc with Some acc -> reducer value acc | None -> value) |> Option.some)
    None

let max_by by = reduce (fun a b -> if Stdlib.compare (by a) (by b) > 0 then a else b)
let max x = max_by Fun.id x
