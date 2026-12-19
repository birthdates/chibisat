type problem = {
  nvars    : int;
  nclauses : int;
  clauses  : Lit.t list list;
  comments : string list;
}

val parse_string : string -> (problem, string) result
val parse_file : string -> (problem, string) result
val to_string : problem -> string
val verify_model : problem -> bool list -> (unit, string) result
val format_model : bool list -> string
