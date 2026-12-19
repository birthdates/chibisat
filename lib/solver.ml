(*
 * Chibisat
 * Copyright (c) 2013 Takahisa Watanabe <linerlock@outlook.com> All rights reserved.
 * Modernized and extended with VSIDS, phase saving, Luby restarts,
 * statistics, tracing, and bug fixes.
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy
 * of this software and associated documentation files (the "Software"), to deal
 * in the Software without restriction, including without limitation the rights
 * to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
 * copies of the Software, and to permit persons to whom the Software is
 * furnished to do so, subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in
 * all copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
 * AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 * OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
 * THE SOFTWARE.
 *)

exception SAT of bool list
exception UnSAT
exception Timeout
exception Conflict of Constr.t

type heuristic =
  | Vsids
  | Sequential

type config = {
  heuristic    : heuristic;
  phase_saving : bool;
  restarts     : bool;
  luby_base    : int;
  var_decay    : float;
  max_conflicts: int;
  max_trace    : int;
}

let default_config = {
  heuristic     = Vsids;
  phase_saving  = true;
  restarts      = true;
  luby_base     = 100;
  var_decay     = 0.95;
  max_conflicts = 50000;
  max_trace     = 250;
}

type stats = {
  mutable decisions          : int;
  mutable propagations       : int;
  mutable conflicts          : int;
  mutable learned_clauses    : int;
  mutable restarts           : int;
  mutable max_decision_level : int;
  mutable elapsed_ms         : float;
  mutable nvars              : int;
  mutable nclauses           : int;
}

type trace_event = {
  step    : int;
  kind    : string;
  level   : int;
  lit     : string;
  detail  : string;
}

type solve_status =
  | Sat of bool list
  | Unsat
  | Unknown of string

type solve_result = {
  status : solve_status;
  stats  : stats;
  trace  : trace_event list;
}

module V = Vector
module Q = Queue
module M = HashMap

type t = {
  config             : config;
  stats              : stats;
  watches            : Constr.t Vector.t Vector.t;
  constrs            : Constr.t Vector.t;
  learnts            : Clause.t Vector.t;
  reason             : (VarId.t, Constr.t) HashMap.t;
  vars               : Var.t Vector.t;
  assigns            : Tribool.t Vector.t;
  props              : Lit.t Queue.t;
  trail              : Lit.t Vector.t;
  trail_lim          : int Vector.t;
  level              : int Vector.t;
  mutable root_level : int;
  mutable var_inc    : float;
  mutable trace_rev  : trace_event list;
  mutable trace_len  : int;
  mutable step_cnt   : int;
}

let make_stats () = {
  decisions          = 0;
  propagations       = 0;
  conflicts          = 0;
  learned_clauses    = 0;
  restarts           = 0;
  max_decision_level = 0;
  elapsed_ms         = 0.0;
  nvars              = 0;
  nclauses           = 0;
}

let make ?(config = default_config) () = {
  config;
  stats      = make_stats ();
  watches    = V.empty ();
  constrs    = V.empty ();
  learnts    = V.empty ();
  reason     = M.empty ();
  vars       = V.empty ();
  assigns    = V.empty ();
  props      = Q.create ();
  trail      = V.empty ();
  trail_lim  = V.empty ();
  level      = V.empty ();
  root_level = 0;
  var_inc    = 1.0;
  trace_rev  = [];
  trace_len  = 0;
  step_cnt   = 0;
}

let reset solver =
  V.clear solver.watches;
  V.clear solver.constrs;
  V.clear solver.learnts;
  M.clear solver.reason;
  V.clear solver.vars;
  V.clear solver.assigns;
  Q.clear solver.props;
  V.clear solver.trail;
  V.clear solver.trail_lim;
  V.clear solver.level;
  solver.root_level <- 0;
  solver.var_inc <- 1.0;
  solver.trace_rev <- [];
  solver.trace_len <- 0;
  solver.step_cnt <- 0;
  let s = solver.stats in
  s.decisions <- 0;
  s.propagations <- 0;
  s.conflicts <- 0;
  s.learned_clauses <- 0;
  s.restarts <- 0;
  s.max_decision_level <- 0;
  s.elapsed_ms <- 0.0;
  s.nvars <- 0;
  s.nclauses <- 0

let stats solver = solver.stats
let trace solver = List.rev solver.trace_rev

let decision_level solver =
  V.size solver.trail_lim

let record_trace solver kind lit detail =
  if solver.config.max_trace > 0 && solver.trace_len < solver.config.max_trace then begin
    solver.step_cnt <- solver.step_cnt + 1;
    let ev = {
      step = solver.step_cnt;
      kind;
      level = decision_level solver;
      lit;
      detail;
    } in
    solver.trace_rev <- ev :: solver.trace_rev;
    solver.trace_len <- solver.trace_len + 1
  end

let lit_index lit =
  let open Lit in
  match lit.sign with
  | Sign.T -> (lit.id lsl 1) + 1
  | Sign.F -> lit.id lsl 1

let lit_to_dimacs lit =
  let v = Lit.id lit + 1 in
  match Lit.sign lit with
  | Lit.Sign.T -> Printf.sprintf "+%d" v
  | Lit.Sign.F -> Printf.sprintf "-%d" v

let clause_to_dimacs lits =
  lits |> List.map lit_to_dimacs |> String.concat " "

let lit_level lit solver =
  V.nth (Lit.id lit) solver.level

let lit_value lit solver =
  let open Lit in
  match (lit.sign, V.nth lit.id solver.assigns) with
  | Sign.T, Tribool.T -> Tribool.T
  | Sign.F, Tribool.F -> Tribool.T
  | Sign.T, Tribool.F -> Tribool.F
  | Sign.F, Tribool.T -> Tribool.F
  | _, Tribool.Undef  -> Tribool.Undef

let nvars solver = V.size solver.vars
let nclauses solver = V.size solver.constrs
let nassigns solver = V.size solver.trail
let model_found solver = nassigns solver = nvars solver

let model solver =
  V.fold_right (fun v xs -> (Tribool.to_bool v) :: xs) solver.assigns []

let watch_list lit solver =
  V.nth (lit_index lit) solver.watches

(* VSIDS activity helpers *)
let var_bump_activity id solver =
  let v = V.nth id solver.vars in
  let new_act = Var.activity v +. solver.var_inc in
  Var.set_activity new_act v;
  if new_act > 1e100 then begin
    for i = 0 to nvars solver - 1 do
      let vi = V.nth i solver.vars in
      Var.set_activity (Var.activity vi *. 1e-100) vi
    done;
    solver.var_inc <- solver.var_inc *. 1e-100
  end

let var_decay_activity solver =
  solver.var_inc <- solver.var_inc /. solver.config.var_decay

let prop_enqueue lit solver =
  match lit_value lit solver with
  | Tribool.T -> ()
  | Tribool.F -> raise UnSAT
  | Tribool.Undef ->
    let index = Lit.id lit in
    let value = Lit.Sign.to_tribool (Lit.sign lit) in
    let dl = decision_level solver in
    V.update index value solver.assigns;
    V.update index dl solver.level;
    if solver.config.phase_saving then
      Var.set_phase (Lit.Sign.to_bool (Lit.sign lit)) (V.nth index solver.vars);
    Q.push lit solver.props;
    V.push lit solver.trail

let prop_enqueue_with lit reason solver =
  match lit_value lit solver with
  | Tribool.T -> ()
  | Tribool.F -> raise (Conflict reason)
  | Tribool.Undef ->
    let index = Lit.id lit in
    let value = Lit.Sign.to_tribool (Lit.sign lit) in
    let dl = decision_level solver in
    V.update index value solver.assigns;
    V.update index dl solver.level;
    if solver.config.phase_saving then
      Var.set_phase (Lit.Sign.to_bool (Lit.sign lit)) (V.nth index solver.vars);
    Q.push lit solver.props;
    V.push lit solver.trail;
    M.add index reason solver.reason;
    solver.stats.propagations <- solver.stats.propagations + 1;
    record_trace solver "propagate" (lit_to_dimacs lit) "unit propagation"

let constr_is_tautology lits =
  let tbl = Hashtbl.create (List.length lits) in
  List.exists (fun lit ->
    let id = Lit.id lit in
    let s = Lit.Sign.to_bool (Lit.sign lit) in
    match Hashtbl.find_opt tbl id with
    | Some prev -> prev <> s
    | None -> Hashtbl.add tbl id s; false
  ) lits

(* Bug-fixed deduplication & falsified-literal elimination *)
let simplify_clause_lits lits solver =
  let seen = Hashtbl.create (List.length lits) in
  let satisfied = ref false in
  let out = ref [] in
  List.iter (fun lit ->
    if not !satisfied then begin
      match lit_value lit solver with
      | Tribool.T -> satisfied := true
      | Tribool.F -> ()
      | Tribool.Undef ->
        let id = Lit.id lit in
        let s = Lit.Sign.to_bool (Lit.sign lit) in
        match Hashtbl.find_opt seen id with
        | Some prev -> if prev <> s then satisfied := true
        | None ->
          Hashtbl.add seen id s;
          out := lit :: !out
    end
  ) lits;
  if !satisfied || constr_is_tautology lits then `Satisfied
  else `Lits (List.rev !out)

let constr_propagate prop constr solver =
  let open Constr in
  if head constr = Lit.neg prop then begin
    update 0 (nth 1 constr) constr;
    update 1 (Lit.neg prop) constr
  end;
  if lit_value (head constr) solver = Tribool.T then
    V.push constr (watch_list prop solver)
  else
    let rec loop i n =
      if i >= n then begin
        V.push constr (watch_list prop solver);
        prop_enqueue_with (nth 0 constr) constr solver
      end else if lit_value (nth i constr) solver = Tribool.F then
        loop (i + 1) n
      else begin
        update 1 (nth i constr) constr;
        update i (Lit.neg prop) constr;
        V.push constr (watch_list (Lit.neg (nth 1 constr)) solver)
      end
    in
    loop 2 (size constr)

let find_level_highest constr solver =
  let open Constr in
  let n = size constr in
  if n <= 1 then 0
  else
    let best_i = ref 1 in
    let best_l = ref (lit_level (nth 1 constr) solver) in
    for i = 2 to n - 1 do
      let l = lit_level (nth i constr) solver in
      if l > !best_l then begin
        best_l := l;
        best_i := i
      end
    done;
    !best_i

let reason lit solver =
  M.find (Lit.id lit) solver.reason

let assume lit solver =
  V.push (V.size solver.trail) solver.trail_lim;
  let dl = decision_level solver in
  if dl > solver.stats.max_decision_level then
    solver.stats.max_decision_level <- dl;
  solver.stats.decisions <- solver.stats.decisions + 1;
  record_trace solver "decision" (lit_to_dimacs lit)
    (Printf.sprintf "branch at level %d" dl);
  prop_enqueue lit solver

let undo solver =
  let lit = V.pop solver.trail in
  let index = Lit.id lit in
  V.update index Tribool.Undef solver.assigns;
  V.update index (-1) solver.level;
  if M.exist index solver.reason then
    M.erase index solver.reason

let cancel solver =
  let n = V.size solver.trail - V.pop solver.trail_lim in
  for _ = 0 to n - 1 do
    undo solver
  done

let cancel_until level solver =
  while decision_level solver > level do
    cancel solver
  done;
  Q.clear solver.props

let new_var solver =
  let v = Var.make (nvars solver) in
  V.push (V.empty ()) solver.watches;
  V.push (V.empty ()) solver.watches;
  V.push v solver.vars;
  V.push Tribool.Undef solver.assigns;
  V.push (-1) solver.level;
  solver.stats.nvars <- nvars solver;
  v

(* Bug-fixed new_learnt: asserting literal stays at index 0, highest level at index 1 *)
let new_learnt lits solver =
  let open Constr in
  let constr = of_list lits in
  let clause = Clause.make constr in
  solver.stats.learned_clauses <- solver.stats.learned_clauses + 1;
  match size constr with
  | 0 -> raise UnSAT
  | 1 ->
    record_trace solver "learn" (lit_to_dimacs (nth 0 constr)) "unit learned clause";
    prop_enqueue (nth 0 constr) solver;
    clause
  | _ ->
    let i = find_level_highest constr solver in
    if i <> 1 then begin
      let l1 = nth 1 constr in
      let li = nth i constr in
      update 1 li constr;
      update i l1 constr
    end;
    V.push constr (watch_list (Lit.neg (nth 0 constr)) solver);
    V.push constr (watch_list (Lit.neg (nth 1 constr)) solver);
    V.push constr solver.constrs;
    V.push clause solver.learnts;
    record_trace solver "learn" (lit_to_dimacs (nth 0 constr))
      (Printf.sprintf "learned (%s)" (clause_to_dimacs lits));
    prop_enqueue_with (nth 0 constr) constr solver;
    clause

let new_clause lits solver =
  let open Constr in
  match simplify_clause_lits lits solver with
  | `Satisfied -> Clause.make (of_list [])
  | `Lits simplified ->
    let constr = of_list simplified in
    let clause = Clause.make constr in
    solver.stats.nclauses <- solver.stats.nclauses + 1;
    match size constr with
    | 0 -> raise UnSAT
    | 1 ->
      prop_enqueue (nth 0 constr) solver;
      clause
    | _ ->
      V.push constr (watch_list (Lit.neg (nth 0 constr)) solver);
      V.push constr (watch_list (Lit.neg (nth 1 constr)) solver);
      V.push constr solver.constrs;
      clause

let propagate solver =
  while not (Q.is_empty solver.props) do
    let prop = Q.pop solver.props in
    let watching = watch_list prop solver in
    let tmp = V.copy watching in
    V.clear watching;
    let sz = V.size tmp in
    for i = 0 to sz - 1 do
      try constr_propagate prop (V.nth i tmp) solver
      with e ->
        for j = i + 1 to sz - 1 do
          V.push (V.nth j tmp) watching
        done;
        raise e
    done
  done

let select_lit solver =
  let n = nvars solver in
  let chosen_id =
    match solver.config.heuristic with
    | Sequential ->
      let rec loop i =
        if i >= n then assert false
        else if V.nth i solver.assigns = Tribool.Undef then i
        else loop (i + 1)
      in
      loop 0
    | Vsids ->
      let best_id = ref (-1) in
      let best_act = ref (-1.0) in
      for i = 0 to n - 1 do
        if V.nth i solver.assigns = Tribool.Undef then begin
          let a = Var.activity (V.nth i solver.vars) in
          if a > !best_act then begin
            best_act := a;
            best_id := i
          end
        end
      done;
      if !best_id < 0 then assert false else !best_id
  in
  let sign_bool =
    if solver.config.phase_saving then Var.phase (V.nth chosen_id solver.vars)
    else true
  in
  if sign_bool then Lit.make_t chosen_id else Lit.make_f chosen_id

let analyze_conflict confl solver =
  let open Constr in
  let seen = V.make (nvars solver) false in
  let learnt = ref [] in
  let level = ref 0 in
  let counter = ref 0 in
  let rec loop i r =
    for idx = i to size r - 1 do
      let p = nth idx r in
      let pid = Lit.id p in
      let d = lit_level p solver in
      if not (V.nth pid seen) && d > 0 then begin
        V.update pid true seen;
        var_bump_activity pid solver;
        if d = decision_level solver then
          counter := !counter + 1
        else begin
          learnt := p :: !learnt;
          level := max d !level
        end
      end
    done;
    let p =
      let rec find_last idx =
        let lit = V.nth idx solver.trail in
        if V.nth (Lit.id lit) seen then lit else find_last (idx - 1)
      in
      find_last (V.size solver.trail - 1)
    in
    let r = reason p solver in
    V.update (Lit.id p) false seen;
    counter := !counter - 1;
    if !counter > 0 then
      loop 1 (Option.get r)
    else begin
      let asserting = Lit.neg p in
      (asserting :: !learnt, !level)
    end
  in
  let res = loop 0 confl in
  var_decay_activity solver;
  res

(* Luby sequence for restart intervals *)
let rec luby i =
  let rec find_k k =
    let p = (1 lsl k) - 1 in
    if p = i then (k, true)
    else if p > i then (k - 1, false)
    else find_k (k + 1)
  in
  let (k, exact) = find_k 1 in
  if exact then 1 lsl (k - 1)
  else luby (i - ((1 lsl k) - 1))

let search solver =
  let restart_idx = ref 1 in
  let next_restart = ref (if solver.config.restarts then solver.config.luby_base * luby 1 else max_int) in
  let confl_since_restart = ref 0 in
  while true do
    try
      propagate solver;
      if model_found solver then begin
        let m = model solver in
        record_trace solver "sat" "" (Printf.sprintf "model found (%d vars)" (List.length m));
        raise (SAT m)
      end;
      if solver.config.restarts && !confl_since_restart >= !next_restart then begin
        solver.stats.restarts <- solver.stats.restarts + 1;
        incr restart_idx;
        next_restart := solver.config.luby_base * luby !restart_idx;
        confl_since_restart := 0;
        record_trace solver "restart" "" (Printf.sprintf "Luby restart #%d (next %d)" solver.stats.restarts !next_restart);
        cancel_until solver.root_level solver
      end else begin
        let lit = select_lit solver in
        assume lit solver
      end
    with
      Conflict k ->
        solver.stats.conflicts <- solver.stats.conflicts + 1;
        incr confl_since_restart;
        record_trace solver "conflict" "" (Printf.sprintf "conflict #%d at level %d" solver.stats.conflicts (decision_level solver));
        if solver.stats.conflicts > solver.config.max_conflicts then
          raise Timeout;
        if decision_level solver = solver.root_level then begin
          record_trace solver "unsat" "" "conflict at root level";
          raise UnSAT
        end;
        let (lits, d) = analyze_conflict k solver in
        let back_lvl = max d solver.root_level in
        record_trace solver "backjump" "" (Printf.sprintf "backjump to level %d" back_lvl);
        cancel_until back_lvl solver;
        ignore (new_learnt lits solver)
  done

let solve assumps solver =
  try
    List.iter (fun lit -> assume lit solver; propagate solver) assumps;
    solver.root_level <- decision_level solver;
    search solver
  with
    Conflict _ -> raise UnSAT

let solve_with_result ?(config = default_config) (problem : Dimacs.problem) : solve_result =
  let t0 = Unix.gettimeofday () in
  let solver = make ~config () in
  try
    for _ = 0 to problem.Dimacs.nvars - 1 do
      ignore (new_var solver)
    done;
    List.iter (fun cl -> ignore (new_clause cl solver)) problem.Dimacs.clauses;
    solve [] solver
  with
  | SAT m ->
    let t1 = Unix.gettimeofday () in
    solver.stats.elapsed_ms <- (t1 -. t0) *. 1000.0;
    { status = Sat m; stats = solver.stats; trace = trace solver }
  | UnSAT ->
    let t1 = Unix.gettimeofday () in
    solver.stats.elapsed_ms <- (t1 -. t0) *. 1000.0;
    { status = Unsat; stats = solver.stats; trace = trace solver }
  | Timeout ->
    let t1 = Unix.gettimeofday () in
    solver.stats.elapsed_ms <- (t1 -. t0) *. 1000.0;
    { status = Unknown (Printf.sprintf "Exceeded conflict limit (%d)" config.max_conflicts);
      stats = solver.stats;
      trace = trace solver }
