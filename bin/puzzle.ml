(* Where a day's files and solution live. Paths are relative to the repo root. *)

let year = 2026
let page day = Printf.sprintf "https://adventofcode.com/%d/day/%d" year day
let input_path day = Printf.sprintf "inputs/%02d.txt" day
let example_path day = Printf.sprintf "inputs/%02d.example.txt" day
let day_file day = Printf.sprintf "days/day%02d.ml" day
let template = "days/template.ml"

(* AoC unlocks puzzles at midnight US Eastern, which is UTC-5 all December. *)
let today () = (Unix.gmtime (Unix.time () -. (5. *. 3600.))).tm_mday

let solution day =
  List.assoc_opt day Days.Registry.days
  |> Aoc.Option.get_or (fun () ->
      Err.fail "No solution for day %d (try ./aoc new %d)" day day)

(** The input to run on: [input] if given, else the example or the real input. *)
let load_input day ~example ~input =
  let path =
    match input with
    | Some p -> p
    | None -> if example then example_path day else input_path day
  in
  if not (Sys.file_exists path) then Err.fail "Input file %s not found" path;
  (path, Fs.read path)
