(* Layer 1: depends on Stdlib only. *)

include Stdlib.Seq

(* Inside this file, Seq would mean this module itself; point it at the stdlib one
   without exporting the alias. *)
open struct
  module Seq = Stdlib.Seq
end

(** Non-empty lines, trimmed. *)
let lines s =
  String.split_on_char '\n' s
  |> List.to_seq
  |> Seq.map String.trim
  |> Seq.filter (( <> ) "")

let sum = Seq.fold_left ( + ) 0
let product = Seq.fold_left ( * ) 1
