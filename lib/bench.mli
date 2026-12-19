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

val run_all : unit -> bench_row list
val format_table : bench_row list -> string
