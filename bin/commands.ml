(* One function per ./aoc subcommand. main.ml maps command-line arguments onto them. *)

let fetch day =
  let out = Puzzle.input_path day in
  if Sys.file_exists out && (Unix.stat out).st_size > 0 then (
    Printf.printf "%s already exists\n" out;
    Ok ())
  else
    match Http.request [] (Puzzle.page day ^ "/input") with
    | 200, body ->
        Fs.write out body;
        let lines = List.length (String.split_on_char '\n' (String.trim body)) in
        Printf.printf "Saved %s (%d lines)\n" out lines;
        Ok ()
    | status, body ->
        let snippet = String.sub body 0 (min 200 (String.length body)) in
        Error (Printf.sprintf "Fetch failed (HTTP %d): %s" status (String.trim snippet))

let new_day day =
  let file = Puzzle.day_file day in
  if Sys.file_exists file then Printf.printf "%s already exists\n" file
  else (
    Fs.write file (Fs.read Puzzle.template);
    Printf.printf "Created %s\n" file);
  let example = Puzzle.example_path day in
  if not (Sys.file_exists example) then Fs.write example "";
  match fetch day with Ok () -> () | Error e -> prerr_endline e

(* Send the solution's own prints (e.g. debug output) to /dev/null while [f] runs, so
   they neither flood the terminal nor end up in the timings. *)
let silenced f =
  flush stdout;
  let saved = Unix.dup Unix.stdout in
  let null = Unix.openfile "/dev/null" [ Unix.O_WRONLY ] 0 in
  Unix.dup2 null Unix.stdout;
  Unix.close null;
  Fun.protect f ~finally:(fun () ->
      flush stdout;
      Unix.dup2 saved Unix.stdout;
      Unix.close saved)

(* Times [f data] over repeated runs: at least [min_runs] times and until [budget]
   seconds have passed. Returns the sorted timings in ms. *)
let time_runs f data =
  let min_runs = 5 and budget = 2.0 in
  silenced (fun () ->
      let start = Unix.gettimeofday () in
      let rec loop times runs =
        if runs >= min_runs && Unix.gettimeofday () -. start > budget then times
        else
          let t = Unix.gettimeofday () in
          ignore (Sys.opaque_identity (f data));
          loop (((Unix.gettimeofday () -. t) *. 1000.) :: times) (runs + 1)
      in
      let times = Array.of_list (loop [] 0) in
      Array.sort Float.compare times;
      times)

(* Calls [f data]. If it raises, prints the exception and its stack trace with repeated
   frames collapsed into one line, then exits. *)
let guarded n f data =
  try f data
  with e ->
    let bt = Printexc.get_raw_backtrace () in
    let frames =
      Printexc.raw_backtrace_to_string bt
      |> String.split_on_char '\n'
      |> List.filter (( <> ) "")
    in
    let rec collapse = function
      | [] -> []
      | x :: rest ->
          let k = List.length (List.take_while (( = ) x) rest) in
          (if k = 0 then x else Printf.sprintf "%s  (x%d)" x (k + 1))
          :: collapse (List.drop k rest)
    in
    Printf.eprintf "  part %d raised %s\n" n (Printexc.to_string e);
    List.iter (Printf.eprintf "    %s\n") (collapse frames);
    exit 2

(* With [bench], also times each part over repeated runs. The first run, which prints the
   answer, doubles as the warm-up. *)
let run day part example input bench =
  let (module D : Aoc.Solution) = Puzzle.solution day in
  let path, data = Puzzle.load_input day ~example ~input in
  Printf.printf "Day %d (%s)\n%!" day path;
  let run_part n f =
    if part = None || part = Some n then
      let t = Unix.gettimeofday () in
      let answer = guarded n f data in
      let ms = (Unix.gettimeofday () -. t) *. 1000. in
      if bench then
        let times = time_runs f data in
        Printf.printf "  part %d: %s  (min %.3f ms  median %.3f ms  %d runs)\n%!" n answer
          times.(0)
          times.(Array.length times / 2)
          (Array.length times)
      else Printf.printf "  part %d: %s  (%.2f ms)\n%!" n answer ms
  in
  run_part 1 D.part1;
  run_part 2 D.part2

(* Hand over to dune's watch mode. It builds the watch-run alias from the root dune
   file, which reruns "run" with these arguments after each change, and keeps
   watching when the build or the solution fails. *)
let watch day part example input bench =
  let flags =
    (match part with Some p -> [ "-p"; string_of_int p ] | None -> [])
    @ (if example then [ "-e" ] else [])
    @ (if bench then [ "-b" ] else [])
    @ match input with Some f -> [ "-i"; f ] | None -> []
  in
  let args = string_of_int day :: flags |> List.map Filename.quote |> String.concat " " in
  Unix.putenv "AOC_WATCH_ARGS" args;
  Unix.putenv "AOC_WATCH_START" (string_of_int (Unix.getpid ()));
  let argv =
    [ "dune"; "build"; "@watch-run"; "@ocaml-index"; "--watch"; "--display=quiet" ]
  in
  Unix.execvp "dune" (Array.of_list argv)

let submit day part answer =
  let answer =
    match answer with
    | Some a -> a
    | None ->
        let (module D : Aoc.Solution) = Puzzle.solution day in
        if not (Sys.file_exists (Puzzle.input_path day)) then
          Result.iter_error (Err.fail "%s") (fetch day);
        let _, data = Puzzle.load_input day ~example:false ~input:None in
        (if part = 1 then D.part1 else D.part2) data
  in
  Printf.printf "Submit %S for day %d part %d? [y/N] %!" answer day part;
  if In_channel.input_line stdin = Some "y" then
    let args =
      [ "--data-urlencode"; Printf.sprintf "level=%d" part ]
      @ [ "--data-urlencode"; "answer=" ^ answer ]
    in
    let _, page = Http.request args (Puzzle.page day ^ "/answer") in
    match Html.article page with
    | Some text -> print_endline text
    | None -> print_endline "Unexpected response from AoC (is the session cookie valid?)"

let open_puzzle day =
  let opener =
    if Sys.command "command -v xdg-open >/dev/null" = 0 then "xdg-open" else "open"
  in
  ignore (Sys.command (Filename.quote_command opener [ Puzzle.page day ]))
