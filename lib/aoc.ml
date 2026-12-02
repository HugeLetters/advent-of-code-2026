(** Small helpers shared by all days. Open it with [open Aoc]. *)

(** Signature every [days/dayNN.ml] satisfies. *)
module type Solution = sig
  val part1 : string -> string
  val part2 : string -> string
end

module Option = Option

(** Non-empty lines of the input, trimmed. *)
let lines s =
  String.split_on_char '\n' s |> List.map String.trim |> List.filter (( <> ) "")

(** Blocks separated by blank lines. *)
let paragraphs s =
  let rec go acc cur = function
    | [] -> List.rev (if cur = [] then acc else List.rev cur :: acc)
    | l :: rest when String.trim l = "" ->
        go (if cur = [] then acc else List.rev cur :: acc) [] rest
    | l :: rest -> go acc (String.trim l :: cur) rest
  in
  go [] [] (String.split_on_char '\n' s)

(** Every integer (with optional leading minus) appearing in [s]. *)
let ints s =
  let n = String.length s in
  let rec go i acc =
    if i >= n then List.rev acc
    else
      let neg = s.[i] = '-' && i + 1 < n && s.[i + 1] >= '0' && s.[i + 1] <= '9' in
      let start = if neg then i + 1 else i in
      if start < n && s.[start] >= '0' && s.[start] <= '9' then (
        let j = ref start in
        while !j < n && s.[!j] >= '0' && s.[!j] <= '9' do
          incr j
        done;
        let v = int_of_string (String.sub s start (!j - start)) in
        go !j ((if neg then -v else v) :: acc))
      else go (i + 1) acc
  in
  go 0 []

(** Character grid: [grid.(row).(col)]. *)
let grid s =
  lines s
  |> List.map (fun l -> Array.init (String.length l) (String.get l))
  |> Array.of_list

let sum = List.fold_left ( + ) 0
let product = List.fold_left ( * ) 1
let todo = "TODO"
