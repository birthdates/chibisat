open Chibisat

let version = "0.1.0"

let usage () =
  Printf.printf
    "Chibisat %s — Modern OCaml 5 CDCL SAT Solver & Interactive Studio\n\n\
     Usage:\n\
       chibisat solve [options] <file.cnf>   Solve a DIMACS CNF file\n\
       chibisat demo [id]                    List or run built-in demo formulas\n\
       chibisat bench                        Run reproducible benchmark suite\n\
       chibisat serve [--port PORT]          Launch interactive HTTP Studio UI\n\
       chibisat --version                    Print version\n\
       chibisat --help                       Show this help\n\n\
     Options for solve:\n\
       --heuristic <vsids|seq>               Variable ordering (default: vsids)\n\
       --no-phase-saving                     Disable phase saving\n\
       --no-restarts                         Disable Luby restarts\n\
       --stats                               Print solver statistics\n\
       --verify                              Verify SAT model against original clauses\n"
    version

let print_stats (s : Solver.stats) =
  Printf.eprintf
    "c stats: vars=%d clauses=%d decisions=%d props=%d conflicts=%d learned=%d restarts=%d time=%.3fms\n"
    s.nvars s.nclauses s.decisions s.propagations s.conflicts
    s.learned_clauses s.restarts s.elapsed_ms

let cmd_solve args =
  let heuristic = ref Solver.Vsids in
  let phase_saving = ref true in
  let restarts = ref true in
  let show_stats = ref false in
  let do_verify = ref false in
  let file = ref None in
  let rec parse = function
    | [] -> ()
    | "--heuristic" :: "seq" :: rest -> heuristic := Solver.Sequential; parse rest
    | "--heuristic" :: "vsids" :: rest -> heuristic := Solver.Vsids; parse rest
    | "--heuristic" :: other :: _ ->
      Printf.eprintf "Error: unknown heuristic '%s' (expected 'vsids' or 'seq')\n" other;
      exit 1
    | "--no-phase-saving" :: rest -> phase_saving := false; parse rest
    | "--no-restarts" :: rest -> restarts := false; parse rest
    | "--stats" :: rest -> show_stats := true; parse rest
    | "--verify" :: rest -> do_verify := true; parse rest
    | f :: rest when String.length f > 0 && f.[0] <> '-' ->
      file := Some f; parse rest
    | flag :: _ ->
      Printf.eprintf "Error: unknown option '%s'\n" flag;
      exit 1
  in
  parse args;
  match !file with
  | None ->
    Printf.eprintf "Error: missing DIMACS CNF file path. Run 'chibisat --help'.\n";
    exit 1
  | Some path ->
    (match Dimacs.parse_file path with
     | Error msg ->
       Printf.eprintf "Parse error: %s\n" msg;
       exit 1
     | Ok prob ->
       let cfg = {
         Solver.default_config with
         heuristic = !heuristic;
         phase_saving = !phase_saving;
         restarts = !restarts;
         max_trace = 0;
       } in
       let res = Solver.solve_with_result ~config:cfg prob in
       if !show_stats then print_stats res.stats;
       match res.status with
       | Solver.Sat model ->
         if !do_verify then begin
           match Dimacs.verify_model prob model with
           | Ok () -> Printf.eprintf "c model verification: OK\n"
           | Error msg ->
             Printf.eprintf "c model verification: FAILED (%s)\n" msg;
             exit 2
         end;
         Printf.printf "s SATISFIABLE\nv %s 0\n" (Dimacs.format_model model);
         exit 10
       | Solver.Unsat ->
         Printf.printf "s UNSATISFIABLE\n";
         exit 20
       | Solver.Unknown reason ->
         Printf.printf "s UNKNOWN (%s)\n" reason;
         exit 30)

let cmd_demo args =
  match args with
  | [] ->
    Printf.printf "Available Chibisat Demos:\n";
    List.iter (fun d ->
      Printf.printf "  %-10s [%-5s] %s — %s\n"
        d.Demos.id d.expected d.name d.description
    ) (Demos.all ());
    Printf.printf "\nRun one with: chibisat demo <id>\n"
  | id :: _ ->
    (match Demos.find id with
     | None ->
       Printf.eprintf "Error: unknown demo '%s'. Run 'chibisat demo' to list all.\n" id;
       exit 1
     | Some d ->
       match Dimacs.parse_string d.dimacs with
       | Error msg -> Printf.eprintf "Error: %s\n" msg; exit 1
       | Ok prob ->
         let res = Solver.solve_with_result prob in
         Printf.printf "Demo: %s (%s)\n" d.name d.description;
         (match res.status with
          | Solver.Sat m ->
            Printf.printf "s SATISFIABLE\nv %s 0\n" (Dimacs.format_model m)
          | Solver.Unsat -> Printf.printf "s UNSATISFIABLE\n"
          | Solver.Unknown r -> Printf.printf "s UNKNOWN (%s)\n" r);
         print_stats res.stats)

let cmd_serve args =
  let port = ref 8080 in
  let host = ref "127.0.0.1" in
  let rec parse = function
    | [] -> ()
    | "--port" :: p :: rest ->
      (match int_of_string_opt p with
       | Some n when n > 0 && n < 65536 -> port := n; parse rest
       | _ -> Printf.eprintf "Error: invalid port '%s'\n" p; exit 1)
    | "--host" :: h :: rest -> host := h; parse rest
    | other :: _ -> Printf.eprintf "Error: unknown option '%s'\n" other; exit 1
  in
  parse args;
  Server.start ~host:!host ~port:!port

let () =
  let args = Array.to_list Sys.argv |> List.tl in
  match args with
  | [] | [ "--help" ] | [ "-h" ] -> usage ()
  | [ "--version" ] | [ "-v" ] -> Printf.printf "chibisat %s\n" version
  | "solve" :: rest -> cmd_solve rest
  | "demo" :: rest -> cmd_demo rest
  | "bench" :: _ ->
    Printf.printf "%s" (Bench.format_table (Bench.run_all ()))
  | "serve" :: rest -> cmd_serve rest
  | path :: _ when Sys.file_exists path ->
    cmd_solve [ path ]
  | cmd :: _ ->
    Printf.eprintf "Error: unknown command '%s'. Run 'chibisat --help'.\n" cmd;
    exit 1
