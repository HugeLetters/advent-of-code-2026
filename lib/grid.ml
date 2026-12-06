open Infix

type 'a t = 'a array array
(** A grid indexed [grid.(row).(col)]. *)

(** Like [of_string_map], but [f] also gets each cell's [(row, col)] and threads an
    accumulator through the cells. Returns the final accumulator and the grid. *)
let of_string_fold_map f acc =
  let aux acc (row, line) =
    String.to_seqi line
    |> Array.of_seq
    |> Array.fold_left_map (fun acc (col, char) -> f acc (row, col) char) acc
  in
  Seq.lines
  >> Seq.mapi (fun row line -> (row, line))
  >> Array.of_seq
  >> Array.fold_left_map aux acc

(** Grid of a multi-line string, with each character and its position converted by [f]. *)
let of_string_mapi f = of_string_fold_map (fun acc pos c -> (acc, f pos c)) () >> snd

(** Grid of a multi-line string, with each character converted by [f]. *)
let of_string_map f = of_string_mapi (fun _ c -> f c)

(** Grid of a multi-line string's characters. *)
let of_string = of_string_map Fun.id
