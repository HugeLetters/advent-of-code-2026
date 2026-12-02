(* The ./aoc CLI: scaffold days, fetch inputs, run solutions, submit answers. *)
open Cmdliner

let year = 2026
let user_agent = "aoc-ocaml-runner (personal use)"

let fail fmt =
  Printf.ksprintf
    (fun s ->
      prerr_endline s;
      exit 1)
    fmt

let read_file path = In_channel.with_open_bin path In_channel.input_all
let write_file path s = Out_channel.with_open_bin path (fun oc -> output_string oc s)
let input_path day = Printf.sprintf "inputs/%02d.txt" day
let example_path day = Printf.sprintf "inputs/%02d.example.txt" day
let day_file day = Printf.sprintf "days/day%02d.ml" day

let rec find_root dir =
  if Sys.file_exists (Filename.concat dir "dune-project") then dir
  else
    let parent = Filename.dirname dir in
    if parent = dir then fail "Run this from inside the advent-of-code repo"
    else find_root parent

(* AoC unlocks puzzles at midnight US Eastern, which is UTC-5 all December. *)
let today () = (Unix.gmtime (Unix.time () -. (5. *. 3600.))).tm_mday

(* --- HTTP (via curl, to keep a TLS stack out of the build) --- *)

let session () =
  match Sys.getenv_opt "AOC_SESSION" with
  | Some s when String.trim s <> "" -> String.trim s
  | _ -> (
      let home_file = Filename.concat (Sys.getenv "HOME") ".config/aoc/session" in
      match List.find_opt Sys.file_exists [ ".session"; home_file ] with
      | Some f -> String.trim (read_file f)
      | None ->
          fail
            "No AoC session cookie. Copy the 'session' cookie from adventofcode.com into \
             ./.session")

(** Returns the HTTP status and response body. *)
let curl args url =
  let body_file = Filename.temp_file "aoc" ".body" in
  let argv =
    [ "curl"; "-sS"; "-A"; user_agent; "-b"; "session=" ^ session (); "-o"; body_file ]
    @ [ "-w"; "%{http_code}" ] @ args @ [ url ]
  in
  let ic = Unix.open_process_args_in "curl" (Array.of_list argv) in
  let status = In_channel.input_all ic in
  (match Unix.close_process_in ic with
  | Unix.WEXITED 0 -> ()
  | _ -> fail "curl failed for %s" url);
  let body = read_file body_file in
  Sys.remove body_file;
  (int_of_string (String.trim status), body)

let find_sub s sub from =
  let n = String.length s and m = String.length sub in
  let rec go i =
    if i + m > n then None else if String.sub s i m = sub then Some i else go (i + 1)
  in
  go from

let strip_tags s =
  let b = Buffer.create (String.length s) in
  let in_tag = ref false in
  String.iter
    (function
      | '<' -> in_tag := true
      | '>' -> in_tag := false
      | c -> if not !in_tag then Buffer.add_char b c)
    s;
  Buffer.contents b

(* --- Commands --- *)

let fetch day =
  let out = input_path day in
  if Sys.file_exists out && (Unix.stat out).st_size > 0 then (
    Printf.printf "%s already exists\n" out;
    Ok ())
  else
    let url = Printf.sprintf "https://adventofcode.com/%d/day/%d/input" year day in
    match curl [] url with
    | 200, body ->
        write_file out body;
        let lines = List.length (String.split_on_char '\n' (String.trim body)) in
        Printf.printf "Saved %s (%d lines)\n" out lines;
        Ok ()
    | status, body ->
        let snippet = String.sub body 0 (min 200 (String.length body)) in
        Error (Printf.sprintf "Fetch failed (HTTP %d): %s" status (String.trim snippet))

let new_day day =
  let file = day_file day in
  if Sys.file_exists file then Printf.printf "%s already exists\n" file
  else (
    write_file file (read_file "template.ml");
    Printf.printf "Created %s\n" file);
  if not (Sys.file_exists (example_path day)) then write_file (example_path day) "";
  match fetch day with Ok () -> () | Error e -> prerr_endline e

let solution day =
  match List.assoc_opt day Days.Registry.days with
  | Some m -> m
  | None -> fail "No solution for day %d (try ./aoc new %d)" day day

let load_input day ~example ~input =
  let path =
    match input with
    | Some p -> p
    | None -> if example then example_path day else input_path day
  in
  if not (Sys.file_exists path) then fail "Input file %s not found" path;
  (path, read_file path)

let run day part example input =
  let (module D : Aoc.Solution) = solution day in
  let path, data = load_input day ~example ~input in
  Printf.printf "Day %d (%s)\n%!" day path;
  let run_part n f =
    if part = None || part = Some n then
      let t = Unix.gettimeofday () in
      let answer = f data in
      let ms = (Unix.gettimeofday () -. t) *. 1000. in
      Printf.printf "  part %d: %s  (%.2f ms)\n%!" n answer ms
  in
  run_part 1 D.part1;
  run_part 2 D.part2

(* Hand over to dune's watch mode, which rebuilds and reruns "run" on each save. *)
let watch day part example input =
  let flags =
    (match part with Some p -> [ "-p"; string_of_int p ] | None -> [])
    @ (if example then [ "-e" ] else [])
    @ match input with Some f -> [ "-i"; f ] | None -> []
  in
  let argv =
    [ "dune"; "exec"; "--watch"; "--display=quiet"; "./bin/main.exe"; "--"; "run" ]
    @ (string_of_int day :: flags)
  in
  Unix.execvp "dune" (Array.of_list argv)

let submit day part answer =
  let answer =
    match answer with
    | Some a -> a
    | None ->
        let (module D : Aoc.Solution) = solution day in
        let _, data = load_input day ~example:false ~input:None in
        (if part = 1 then D.part1 else D.part2) data
  in
  Printf.printf "Submit %S for day %d part %d? [y/N] %!" answer day part;
  if In_channel.input_line stdin = Some "y" then
    let url = Printf.sprintf "https://adventofcode.com/%d/day/%d/answer" year day in
    let args =
      [ "--data-urlencode"; Printf.sprintf "level=%d" part ]
      @ [ "--data-urlencode"; "answer=" ^ answer ]
    in
    let _, body = curl args url in
    match find_sub body "<article>" 0 with
    | Some i ->
        let j =
          Option.value (find_sub body "</article>" i) ~default:(String.length body)
        in
        print_endline (String.trim (strip_tags (String.sub body i (j - i))))
    | None -> print_endline "Unexpected response from AoC (is the session cookie valid?)"

let open_puzzle day =
  let url = Printf.sprintf "https://adventofcode.com/%d/day/%d" year day in
  let opener =
    if Sys.command "command -v xdg-open >/dev/null" = 0 then "xdg-open" else "open"
  in
  ignore (Sys.command (Filename.quote_command opener [ url ]))

(* --- Command line --- *)

let day_opt =
  let doc = "Puzzle day (1-25). Defaults to today's date in US Eastern time." in
  Arg.(value & pos 0 (some int) None & info [] ~docv:"DAY" ~doc)

let day_req =
  Arg.(required & pos 0 (some int) None & info [] ~docv:"DAY" ~doc:"Puzzle day.")

let resolve = function Some d -> d | None -> today ()
let part_conv = Arg.enum [ ("1", 1); ("2", 2) ]

let part_flag =
  Arg.(
    value
    & opt (some part_conv) None
    & info [ "p"; "part" ] ~docv:"PART" ~doc:"Run only part 1 or 2.")

let example_flag =
  Arg.(value & flag & info [ "e"; "example" ] ~doc:"Read inputs/NN.example.txt.")

let input_flag =
  Arg.(
    value
    & opt (some string) None
    & info [ "i"; "input" ] ~docv:"FILE" ~doc:"Read FILE instead.")

let cmd name doc term = Cmd.v (Cmd.info name ~doc) term

let run_term f =
  Term.(const (fun d -> f (resolve d)) $ day_opt $ part_flag $ example_flag $ input_flag)

let commands =
  [
    cmd "new"
      "Create days/dayNN.ml from template.ml, an empty example file, and fetch the input."
      Term.(const (fun d -> new_day (resolve d)) $ day_opt);
    cmd "fetch" "Download your puzzle input to inputs/NN.txt."
      Term.(
        const (fun d ->
            match fetch (resolve d) with Ok () -> () | Error e -> fail "%s" e)
        $ day_opt);
    cmd "run" "Build and run a day once." (run_term run);
    cmd "watch" "Rebuild and rerun a day on every save." (run_term watch);
    cmd "submit" "Submit an answer. Computes it from your solution if ANSWER is omitted."
      Term.(
        const submit $ day_req
        $ Arg.(required & pos 1 (some part_conv) None & info [] ~docv:"PART")
        $ Arg.(value & pos 2 (some string) None & info [] ~docv:"ANSWER"));
    cmd "open" "Open the puzzle page in the browser."
      Term.(const (fun d -> open_puzzle (resolve d)) $ day_opt);
  ]

let () =
  Sys.chdir (find_root (Sys.getcwd ()));
  let info = Cmd.info "aoc" ~doc:(Printf.sprintf "Advent of Code %d helper" year) in
  exit (Cmd.eval (Cmd.group info commands))
