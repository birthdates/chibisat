exception SAT of bool list
exception UnSAT
exception Timeout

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

val default_config : config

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
  kind    : string; (* "decision" | "propagate" | "conflict" | "learn" | "backjump" | "restart" | "sat" | "unsat" *)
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

type t

val make : ?config:config -> unit -> t
val reset : t -> unit
val new_var : t -> Var.t
val new_clause : Lit.t list -> t -> Clause.t
val nvars : t -> int
val nclauses : t -> int
val solve : Lit.t list -> t -> unit
val solve_with_result : ?config:config -> Dimacs.problem -> solve_result
val stats : t -> stats
val trace : t -> trace_event list
