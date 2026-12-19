type bench_row = {
  name         : string;
  nvars        : int;
  nclauses     : int;
  status       : string;
  heuristic    : string;
  elapsed_ms   : float;
  decisions    : int;
  propagations : int;
  conflicts    : int;
  learned      : int;
  restarts     : int;
}

let bench_case name dimacs heuristic =
  match Dimacs.parse_string dimacs with
  | Error _ -> None
  | Ok prob ->
    let cfg = {
      Solver.default_config with
      heuristic;
      max_trace = 0;
      max_conflicts = 50000;
    } in
    let res = Solver.solve_with_result ~config:cfg prob in
    let status =
      match res.status with
      | Solver.Sat _ -> "SAT"
      | Solver.Unsat -> "UNSAT"
      | Solver.Unknown _ -> "UNKNOWN"
    in
    let hname = match heuristic with Solver.Vsids -> "VSIDS" | Solver.Sequential -> "SEQ" in
    Some {
      name;
      nvars = prob.nvars;
      nclauses = List.length prob.clauses;
      status;
      heuristic = hname;
      elapsed_ms = res.stats.elapsed_ms;
      decisions = res.stats.decisions;
      propagations = res.stats.propagations;
      conflicts = res.stats.conflicts;
      learned = res.stats.learned_clauses;
      restarts = res.stats.restarts;
    }

let run_all () =
  let cases = [
    ("PHP(3,2)", Demos.php 3 2);
    ("PHP(4,3)", Demos.php 4 3);
    ("PHP(5,4)", Demos.php 5 4);
    ("4-Queens", Demos.n_queens 4);
    ("5-Queens", Demos.n_queens 5);
    ("6-Queens", Demos.n_queens 6);
    ("K4 3-Col", Demos.graph_color 4 [(0,1);(0,2);(0,3);(1,2);(1,3);(2,3)] 3);
    ("C5 3-Col", Demos.graph_color 5 [(0,1);(1,2);(2,3);(3,4);(4,0)] 3);
  ] in
  List.filter_map (fun (name, dimacs) ->
    bench_case name dimacs Solver.Vsids
  ) cases

let format_table rows =
  let buf = Buffer.create 512 in
  Buffer.add_string buf
    (Printf.sprintf "| %-10s | %5s | %7s | %-6s | %9s | %9s | %9s | %9s | %8s |\n"
       "Benchmark" "Vars" "Clauses" "Result" "Time (ms)" "Decisions" "Props" "Conflicts" "Learned");
  Buffer.add_string buf
    "|------------|-------|---------|--------|-----------|-----------|-----------|-----------|----------|\n";
  List.iter (fun r ->
    Buffer.add_string buf
      (Printf.sprintf "| %-10s | %5d | %7d | %-6s | %9.3f | %9d | %9d | %9d | %8d |\n"
         r.name r.nvars r.nclauses r.status r.elapsed_ms
         r.decisions r.propagations r.conflicts r.learned)
  ) rows;
  Buffer.contents buf
