type demo = {
  id          : string;
  name        : string;
  category    : string;
  expected    : string; (* "SAT" | "UNSAT" *)
  description : string;
  dimacs      : string;
}

val all : unit -> demo list
val find : string -> demo option
val php : int -> int -> string
val n_queens : int -> string
val graph_color : int -> (int * int) list -> int -> string
