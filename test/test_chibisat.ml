open Chibisat

let passed = ref 0
let failed = ref 0

let assert_true name cond =
  if cond then incr passed
  else begin
    incr failed;
    Printf.eprintf "FAIL: %s\n" name
  end

let assert_eq_int name expected actual =
  if expected = actual then incr passed
  else begin
    incr failed;
    Printf.eprintf "FAIL: %s (expected %d, got %d)\n" name expected actual
  end

let test_lit () =
  let l1 = Lit.make_t 0 in
  let l2 = Lit.neg l1 in
  assert_true "lit neg sign" (Lit.sign l2 = Lit.Sign.F);
  assert_true "lit double neg" (Lit.sign (Lit.neg l2) = Lit.Sign.T);
  assert_eq_int "lit id preserved" 0 (Lit.id l2)

let test_dimacs_parser () =
  let good = "c comment\np cnf 3 2\n1 -2 0\n2 3 0\n" in
  (match Dimacs.parse_string good with
   | Ok p ->
     assert_eq_int "dimacs nvars" 3 p.nvars;
     assert_eq_int "dimacs clauses" 2 (List.length p.clauses)
   | Error e -> assert_true ("dimacs good parse: " ^ e) false);
  let bad = "p cnf 2 1\n1 99 0\n" in
  (match Dimacs.parse_string bad with
   | Ok _ -> assert_true "dimacs out-of-range rejected" false
   | Error _ -> incr passed);
  let missing_hdr = "1 2 0\n" in
  (match Dimacs.parse_string missing_hdr with
   | Ok _ -> assert_true "dimacs missing header rejected" false
   | Error _ -> incr passed)

let test_edge_cases () =
  (* Empty formula *)
  (match Dimacs.parse_string "p cnf 0 0\n" with
   | Error e -> assert_true e false
   | Ok p ->
     let r = Solver.solve_with_result p in
     (match r.status with
      | Solver.Sat _ -> incr passed
      | _ -> assert_true "empty formula is SAT" false));
  (* Empty clause *)
  (match Dimacs.parse_string "p cnf 1 1\n0\n" with
   | Error e -> assert_true e false
   | Ok p ->
     let r = Solver.solve_with_result p in
     (match r.status with
      | Solver.Unsat -> incr passed
      | _ -> assert_true "empty clause is UNSAT" false));
  (* Duplicate literal regression test (legacy constr_simplify bug) *)
  (match Dimacs.parse_string "p cnf 2 2\n1 1 2 0\n-1 -2 -2 0\n" with
   | Error e -> assert_true e false
   | Ok p ->
     let r = Solver.solve_with_result p in
     (match r.status with
      | Solver.Sat m ->
        assert_true "dup literal model verified" (Dimacs.verify_model p m = Ok ())
      | _ -> assert_true "dup literal formula is SAT" false));
  (* Tautology clause *)
  (match Dimacs.parse_string "p cnf 2 2\n1 -1 0\n2 0\n" with
   | Error e -> assert_true e false
   | Ok p ->
     let r = Solver.solve_with_result p in
     (match r.status with
      | Solver.Sat m ->
        assert_true "tautology model verified" (Dimacs.verify_model p m = Ok ())
      | _ -> assert_true "tautology formula is SAT" false))

let test_all_demos () =
  List.iter (fun d ->
    match Dimacs.parse_string d.Demos.dimacs with
    | Error e -> assert_true (d.id ^ " parse: " ^ e) false
    | Ok prob ->
      let res = Solver.solve_with_result prob in
      match d.expected, res.status with
      | "SAT", Solver.Sat m ->
        assert_true (d.id ^ " model verified") (Dimacs.verify_model prob m = Ok ())
      | "UNSAT", Solver.Unsat ->
        incr passed
      | _ ->
        assert_true (d.id ^ " expected " ^ d.expected) false
  ) (Demos.all ())

let test_heuristics_agree () =
  let cnf = Demos.php 3 2 in
  match Dimacs.parse_string cnf with
  | Error e -> assert_true e false
  | Ok prob ->
    let r1 = Solver.solve_with_result ~config:{ Solver.default_config with heuristic = Solver.Vsids } prob in
    let r2 = Solver.solve_with_result ~config:{ Solver.default_config with heuristic = Solver.Sequential } prob in
    assert_true "VSIDS & SEQ agree on PHP(3,2)"
      (r1.status = Solver.Unsat && r2.status = Solver.Unsat)

let () =
  test_lit ();
  test_dimacs_parser ();
  test_edge_cases ();
  test_all_demos ();
  test_heuristics_agree ();
  Printf.printf "Tests finished: %d passed, %d failed\n" !passed !failed;
  if !failed > 0 then exit 1
