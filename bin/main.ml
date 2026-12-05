(* The ./aoc command line: parses arguments with cmdliner and calls into Commands. *)

let day_opt =
  let doc = "Puzzle day (1-25). Defaults to today's date in US Eastern time." in
  Cmdliner.Arg.(value & pos 0 (some int) None & info [] ~docv:"DAY" ~doc)

let day_req =
  Cmdliner.Arg.(required & pos 0 (some int) None & info [] ~docv:"DAY" ~doc:"Puzzle day.")

let resolve = Aoc.Option.get_or Puzzle.today
let part_conv = Cmdliner.Arg.enum [ ("1", 1); ("2", 2) ]

let part_flag =
  Cmdliner.Arg.(
    value
    & opt (some part_conv) None
    & info [ "p"; "part" ] ~docv:"PART" ~doc:"Run only part 1 or 2.")

let example_flag =
  Cmdliner.Arg.(value & flag & info [ "e"; "example" ] ~doc:"Read inputs/NN.example.txt.")

let input_flag =
  Cmdliner.Arg.(
    value
    & opt (some string) None
    & info [ "i"; "input" ] ~docv:"FILE" ~doc:"Read FILE instead.")

let bench_flag =
  Cmdliner.Arg.(
    value
    & flag
    & info [ "b"; "bench" ]
        ~doc:"Also time each part over repeated runs and print the min and median.")

let cmd name doc term = Cmdliner.Cmd.v (Cmdliner.Cmd.info name ~doc) term

let run_term f =
  Cmdliner.Term.(
    const (fun d -> f (resolve d))
    $ day_opt
    $ part_flag
    $ example_flag
    $ input_flag
    $ bench_flag)

let commands =
  [
    cmd "new"
      "Create days/dayNN.ml from days/template.ml, an empty example file, and fetch the \
       input."
      Cmdliner.Term.(const (fun d -> Commands.new_day (resolve d)) $ day_opt);
    cmd "fetch" "Download your puzzle input to inputs/NN.txt."
      Cmdliner.Term.(
        const (fun d ->
            match Commands.fetch (resolve d) with
            | Ok () -> ()
            | Error e -> Err.fail "%s" e)
        $ day_opt);
    cmd "run" "Build and run a day once." (run_term Commands.run);
    cmd "watch" "Rebuild and rerun a day on every save." (run_term Commands.watch);
    cmd "submit" "Submit an answer. Computes it from your solution if ANSWER is omitted."
      Cmdliner.Term.(
        const Commands.submit
        $ day_req
        $ Cmdliner.Arg.(required & pos 1 (some part_conv) None & info [] ~docv:"PART")
        $ Cmdliner.Arg.(value & pos 2 (some string) None & info [] ~docv:"ANSWER"));
    cmd "open" "Open the puzzle page in the browser."
      Cmdliner.Term.(const (fun d -> Commands.open_puzzle (resolve d)) $ day_opt);
  ]

let () =
  (* Print a stack trace when a solution raises: record it, and let the exception
     reach the runtime instead of cmdliner, which would only print its name. *)
  Printexc.record_backtrace true;
  Sys.chdir (Fs.find_root (Sys.getcwd ()));
  let info =
    Cmdliner.Cmd.info "aoc" ~doc:(Printf.sprintf "Advent of Code %d helper" Puzzle.year)
  in
  exit (Cmdliner.Cmd.eval ~catch:false (Cmdliner.Cmd.group info commands))
