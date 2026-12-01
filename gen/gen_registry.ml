(* Emits days/registry.ml from the list of dayNN.ml files. *)
let () =
  let files =
    Array.to_list Sys.argv |> List.tl |> List.map Filename.basename |> List.sort compare
  in
  print_endline "let days : (int * (module Aoc.Solution)) list = [";
  List.iter
    (fun f ->
      let m = String.capitalize_ascii (Filename.remove_extension f) in
      let n = int_of_string (String.sub m 3 (String.length m - 3)) in
      Printf.printf "  (%d, (module %s : Aoc.Solution));\n" n m)
    files;
  print_endline "]"
