type demo = {
  id          : string;
  name        : string;
  category    : string;
  expected    : string;
  description : string;
  dimacs      : string;
}

(* Pigeonhole Principle: n pigeons into m holes *)
let php n m =
  let var p h = (p * m) + h + 1 in
  let clauses = ref [] in
  (* Each pigeon in at least one hole *)
  for p = 0 to n - 1 do
    let lits = ref [] in
    for h = 0 to m - 1 do
      lits := string_of_int (var p h) :: !lits
    done;
    clauses := (String.concat " " (List.rev !lits) ^ " 0") :: !clauses
  done;
  (* No two pigeons in the same hole *)
  for h = 0 to m - 1 do
    for p1 = 0 to n - 1 do
      for p2 = p1 + 1 to n - 1 do
        clauses := (Printf.sprintf "-%d -%d 0" (var p1 h) (var p2 h)) :: !clauses
      done
    done
  done;
  let cl = List.rev !clauses in
  Printf.sprintf "c Pigeonhole Principle PHP(%d, %d)\nc %d pigeons into %d holes\np cnf %d %d\n%s\n"
    n m n m (n * m) (List.length cl) (String.concat "\n" cl)

(* N-Queens problem *)
let n_queens n =
  let var r c = (r * n) + c + 1 in
  let clauses = ref [] in
  let at_most_one vs =
    let arr = Array.of_list vs in
    let len = Array.length arr in
    for i = 0 to len - 1 do
      for j = i + 1 to len - 1 do
        clauses := (Printf.sprintf "-%d -%d 0" arr.(i) arr.(j)) :: !clauses
      done
    done
  in
  (* Rows *)
  for r = 0 to n - 1 do
    let vs = List.init n (fun c -> var r c) in
    clauses := (String.concat " " (List.map string_of_int vs) ^ " 0") :: !clauses;
    at_most_one vs
  done;
  (* Columns *)
  for c = 0 to n - 1 do
    let vs = List.init n (fun r -> var r c) in
    at_most_one vs
  done;
  (* Diagonals *)
  for d = -(n - 1) to n - 1 do
    let vs = ref [] in
    for r = 0 to n - 1 do
      let c = r - d in
      if c >= 0 && c < n then vs := var r c :: !vs
    done;
    at_most_one !vs
  done;
  for d = 0 to 2 * (n - 1) do
    let vs = ref [] in
    for r = 0 to n - 1 do
      let c = d - r in
      if c >= 0 && c < n then vs := var r c :: !vs
    done;
    at_most_one !vs
  done;
  let cl = List.rev !clauses in
  Printf.sprintf "c %d-Queens Problem\nc Place %d queens on a %dx%d board with no attacks\np cnf %d %d\n%s\n"
    n n n n (n * n) (List.length cl) (String.concat "\n" cl)

(* Graph k-coloring *)
let graph_color nv edges k =
  let var v c = (v * k) + c + 1 in
  let clauses = ref [] in
  for v = 0 to nv - 1 do
    let vs = List.init k (fun c -> var v c) in
    clauses := (String.concat " " (List.map string_of_int vs) ^ " 0") :: !clauses;
    for c1 = 0 to k - 1 do
      for c2 = c1 + 1 to k - 1 do
        clauses := (Printf.sprintf "-%d -%d 0" (var v c1) (var v c2)) :: !clauses
      done
    done
  done;
  List.iter (fun (u, v) ->
    for c = 0 to k - 1 do
      clauses := (Printf.sprintf "-%d -%d 0" (var u c) (var v c)) :: !clauses
    done
  ) edges;
  let cl = List.rev !clauses in
  Printf.sprintf "c Graph %d-Coloring (%d vertices, %d edges)\np cnf %d %d\n%s\n"
    k nv (List.length edges) (nv * k) (List.length cl) (String.concat "\n" cl)

let k4_edges = [(0,1); (0,2); (0,3); (1,2); (1,3); (2,3)]
let c5_edges = [(0,1); (1,2); (2,3); (3,4); (4,0)]

let sat3_demo = {|c Random-style 3-SAT (Satisfiable)
c 8 variables, 20 clauses
p cnf 8 20
1 2 -3 0
-1 3 4 0
2 -4 5 0
-2 -5 6 0
3 5 -7 0
-3 6 7 0
4 -6 8 0
-4 -7 -8 0
1 4 7 0
-1 -2 8 0
2 3 6 0
-2 -3 -5 0
1 -5 8 0
-1 4 -6 0
3 -4 7 0
-3 -6 8 0
2 5 7 0
-2 4 -8 0
1 6 -7 0
-4 5 6 0
|}

let implication_demo = {|c Horn Implication Chain
c Forces x1 -> x2 -> x3 -> x4 -> x5 -> x6
p cnf 6 6
1 0
-1 2 0
-2 3 0
-3 4 0
-4 5 0
-5 6 0
|}

let all () = [
  {
    id = "4queens";
    name = "4-Queens Puzzle";
    category = "Combinatorics";
    expected = "SAT";
    description = "Place 4 non-attacking queens on a 4x4 chessboard.";
    dimacs = n_queens 4;
  };
  {
    id = "php32";
    name = "Pigeonhole PHP(3,2)";
    category = "Classic UNSAT";
    expected = "UNSAT";
    description = "Can 3 pigeons fit into 2 holes without sharing? Classic resolution benchmark.";
    dimacs = php 3 2;
  };
  {
    id = "php43";
    name = "Pigeonhole PHP(4,3)";
    category = "Classic UNSAT";
    expected = "UNSAT";
    description = "4 pigeons in 3 holes — showcases CDCL conflict analysis and clause learning.";
    dimacs = php 4 3;
  };
  {
    id = "k4_3col";
    name = "K4 Graph 3-Coloring";
    category = "Graph Theory";
    expected = "UNSAT";
    description = "Complete graph K4 cannot be properly 3-colored.";
    dimacs = graph_color 4 k4_edges 3;
  };
  {
    id = "c5_3col";
    name = "Cycle C5 3-Coloring";
    category = "Graph Theory";
    expected = "SAT";
    description = "5-cycle graph is 3-colorable (chromatic number = 3).";
    dimacs = graph_color 5 c5_edges 3;
  };
  {
    id = "sat3";
    name = "3-SAT Instance";
    category = "Random 3-SAT";
    expected = "SAT";
    description = "Satisfiable 8-variable, 20-clause 3-SAT formula.";
    dimacs = sat3_demo;
  };
  {
    id = "horn";
    name = "Implication Chain (Horn)";
    category = "Unit Propagation";
    expected = "SAT";
    description = "Pure unit propagation cascade demonstrating zero-branch BCP.";
    dimacs = implication_demo;
  };
  {
    id = "5queens";
    name = "5-Queens Puzzle";
    category = "Combinatorics";
    expected = "SAT";
    description = "25-variable N-Queens instance solved with VSIDS + phase saving.";
    dimacs = n_queens 5;
  };
]

let find id =
  List.find_opt (fun d -> d.id = id) (all ())
