type entry = {
  timestamp : string;
  label     : string;
  status    : string;
  nvars     : int;
  nclauses  : int;
  elapsed_ms: float;
  conflicts : int;
}

let json_escape s =
  let buf = Buffer.create (String.length s) in
  String.iter (function
    | '"' -> Buffer.add_string buf "\\\""
    | '\\' -> Buffer.add_string buf "\\\\"
    | '\n' -> Buffer.add_string buf "\\n"
    | '\r' -> Buffer.add_string buf "\\r"
    | '\t' -> Buffer.add_string buf "\\t"
    | c when Char.code c < 0x20 ->
      Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
    | c -> Buffer.add_char buf c
  ) s;
  Buffer.contents buf

let history_dir () =
  match Sys.getenv_opt "HOME" with
  | Some h -> Filename.concat h ".chibisat"
  | None -> ".chibisat"

let history_path () =
  Filename.concat (history_dir ()) "history.tsv"

let ensure_dir () =
  let d = history_dir () in
  if not (Sys.file_exists d) then
    try Unix.mkdir d 0o755 with Unix.Unix_error _ -> ()

let sanitize s =
  String.map (fun c -> if c = '\t' || c = '\n' || c = '\r' then ' ' else c) s

let append (e : entry) =
  ensure_dir ();
  try
    let oc = open_out_gen [Open_creat; Open_append; Open_wronly] 0o644 (history_path ()) in
    Printf.fprintf oc "%s\t%s\t%s\t%d\t%d\t%.3f\t%d\n"
      (sanitize e.timestamp)
      (sanitize e.label)
      (sanitize e.status)
      e.nvars
      e.nclauses
      e.elapsed_ms
      e.conflicts;
    close_out oc
  with Sys_error _ -> ()

let load_recent limit =
  let path = history_path () in
  if not (Sys.file_exists path) then []
  else
    try
      let ic = open_in path in
      let lines = ref [] in
      (try
         while true do
           lines := input_line ic :: !lines
         done
       with End_of_file -> ());
      close_in ic;
      let parsed =
        List.filter_map (fun line ->
          match String.split_on_char '\t' line with
          | [ ts; label; status; nv; nc; ms; cf ] ->
            (match int_of_string_opt nv, int_of_string_opt nc,
                   float_of_string_opt ms, int_of_string_opt cf with
             | Some nvars, Some nclauses, Some elapsed_ms, Some conflicts ->
               Some { timestamp = ts; label; status; nvars; nclauses; elapsed_ms; conflicts }
             | _ -> None)
          | _ -> None
        ) !lines
      in
      let rec take n acc = function
        | _ when n <= 0 -> List.rev acc
        | [] -> List.rev acc
        | x :: xs -> take (n - 1) (x :: acc) xs
      in
      take limit [] parsed
    with Sys_error _ -> []
