let usage = "main DAY [-p 1|2] [-e | -i FILE]"

let () =
  let day = ref 0 and part = ref 0 and example = ref false and input = ref "" in
  Arg.parse
    [
      ("-p", Arg.Set_int part, "PART  run only part 1 or 2");
      ("-e", Arg.Set example, " use inputs/DD.example.txt");
      ("-i", Arg.Set_string input, "FILE  use a custom input file");
    ]
    (fun d -> day := int_of_string d)
    usage;
  let (module D : Aoc.Solution) =
    match List.assoc_opt !day Days.Registry.days with
    | Some m -> m
    | None ->
        Printf.eprintf "No solution for day %d (try ./aoc new %d)\n" !day !day;
        exit 1
  in
  let path =
    if !input <> "" then !input
    else Printf.sprintf "inputs/%02d%s.txt" !day (if !example then ".example" else "")
  in
  if not (Sys.file_exists path) then (
    Printf.eprintf "Input file %s not found\n" path;
    exit 1);
  let data = In_channel.with_open_bin path In_channel.input_all in
  Printf.printf "Day %d (%s)\n%!" !day path;
  let run n f =
    if !part = 0 || !part = n then
      let t = Unix.gettimeofday () in
      let answer = f data in
      let ms = (Unix.gettimeofday () -. t) *. 1000. in
      Printf.printf "  part %d: %s  (%.2f ms)\n%!" n answer ms
  in
  run 1 D.part1;
  run 2 D.part2
