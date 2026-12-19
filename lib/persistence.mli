type entry = {
  timestamp : string;
  label     : string;
  status    : string;
  nvars     : int;
  nclauses  : int;
  elapsed_ms: float;
  conflicts : int;
}

val history_path : unit -> string
val append : entry -> unit
val load_recent : int -> entry list
val json_escape : string -> string
