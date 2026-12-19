type problem = {
  nvars    : int;
  nclauses : int;
  clauses  : Lit.t list list;
  comments : string list;
}

let is_ws = function ' ' | '\t' | '\r' -> true | _ -> false

let parse_string (input : string) : (problem, string) result =
  let lines = String.split_on_char '\n' input in
  let comments = ref [] in
  let header = ref None in
  let clauses_rev = ref [] in
  let current_clause_rev = ref [] in
  let error = ref None in
  let set_err line_no msg =
    if !error = None then
      error := Some (Printf.sprintf "Line %d: %s" line_no msg)
  in
  let process_int line_no tok =
    match !header with
    | None ->
      set_err line_no (Printf.sprintf "literal '%s' encountered before 'p cnf <vars> <clauses>' header" tok)
    | Some (nv, _) ->
      (match int_of_string_opt tok with
       | None ->
         set_err line_no (Printf.sprintf "invalid integer literal '%s'" tok)
       | Some 0 ->
         clauses_rev := List.rev !current_clause_rev :: !clauses_rev;
         current_clause_rev := []
       | Some n ->
         let v = abs n in
         if v > nv then
           set_err line_no
             (Printf.sprintf "literal %d exceeds declared variable count %d" n nv)
         else
           let lit = if n > 0 then Lit.make_t (v - 1) else Lit.make_f (v - 1) in
           current_clause_rev := lit :: !current_clause_rev)
  in
  List.iteri (fun idx raw_line ->
    if !error = None then begin
      let line_no = idx + 1 in
      let line = String.trim raw_line in
      if line = "" then ()
      else if line.[0] = '%' then ()
      else if line.[0] = 'c' then
        let txt =
          if String.length line > 1 then String.trim (String.sub line 1 (String.length line - 1))
          else ""
        in
        comments := txt :: !comments
      else if line.[0] = 'p' then begin
        let parts =
          String.split_on_char ' ' line
          |> List.filter (fun s -> s <> "" && s <> "\t" && s <> "\r")
        in
        match parts with
        | [ "p"; "cnf"; nv_s; nc_s ] ->
          (match int_of_string_opt nv_s, int_of_string_opt nc_s with
           | Some nv, Some nc when nv >= 0 && nc >= 0 ->
             if !header <> None then
               set_err line_no "duplicate 'p cnf' header"
             else
               header := Some (nv, nc)
           | _ ->
             set_err line_no
               (Printf.sprintf "invalid header counts in '%s' (expected non-negative integers)" line))
        | _ ->
          set_err line_no
            (Printf.sprintf "malformed header '%s' (expected 'p cnf <vars> <clauses>')" line)
      end else begin
        let len = String.length raw_line in
        let i = ref 0 in
        while !i < len && !error = None do
          while !i < len && is_ws raw_line.[!i] do incr i done;
          if !i < len then begin
            let start = !i in
            while !i < len && not (is_ws raw_line.[!i]) do incr i done;
            let tok = String.sub raw_line start (!i - start) in
            if tok = "%" then i := len
            else process_int line_no tok
          end
        done
      end
    end
  ) lines;
  match !error with
  | Some msg -> Error msg
  | None ->
    (match !header with
     | None -> Error "Missing DIMACS header: expected 'p cnf <vars> <clauses>'"
     | Some (nvars, declared_clauses) ->
       if !current_clause_rev <> [] then
         clauses_rev := List.rev !current_clause_rev :: !clauses_rev;
       let clauses = List.rev !clauses_rev in
       Ok {
         nvars;
         nclauses = (if declared_clauses > 0 then declared_clauses else List.length clauses);
         clauses;
         comments = List.rev !comments;
       })

let parse_file (path : string) : (problem, string) result =
  if not (Sys.file_exists path) then
    Error (Printf.sprintf "File not found: %s" path)
  else
    try
      let ic = open_in path in
      let len = in_channel_length ic in
      let content = really_input_string ic len in
      close_in ic;
      parse_string content
    with Sys_error msg -> Error (Printf.sprintf "I/O error reading '%s': %s" path msg)

let to_string (p : problem) : string =
  let buf = Buffer.create 256 in
  List.iter (fun c -> Buffer.add_string buf (Printf.sprintf "c %s\n" c)) p.comments;
  Buffer.add_string buf (Printf.sprintf "p cnf %d %d\n" p.nvars (List.length p.clauses));
  List.iter (fun cl ->
    List.iter (fun lit ->
      let v = Lit.id lit + 1 in
      let s = match Lit.sign lit with Lit.Sign.T -> v | Lit.Sign.F -> -v in
      Buffer.add_string buf (Printf.sprintf "%d " s)
    ) cl;
    Buffer.add_string buf "0\n"
  ) p.clauses;
  Buffer.contents buf

let verify_model (p : problem) (model : bool list) : (unit, string) result =
  let arr = Array.of_list model in
  let len = Array.length arr in
  if len < p.nvars then
    Error (Printf.sprintf "Model has %d variables, expected at least %d" len p.nvars)
  else
    let rec check idx = function
      | [] -> Ok ()
      | cl :: rest ->
        let sat =
          List.exists (fun lit ->
            let id = Lit.id lit in
            if id < 0 || id >= len then false
            else
              match Lit.sign lit with
              | Lit.Sign.T -> arr.(id)
              | Lit.Sign.F -> not arr.(id)
          ) cl
        in
        if sat then check (idx + 1) rest
        else
          let cl_str =
            cl
            |> List.map (fun lit ->
                 let v = Lit.id lit + 1 in
                 match Lit.sign lit with
                 | Lit.Sign.T -> string_of_int v
                 | Lit.Sign.F -> string_of_int (-v))
            |> String.concat " "
          in
          Error (Printf.sprintf "Clause #%d (%s 0) is NOT satisfied by the model" (idx + 1) cl_str)
    in
    check 0 p.clauses

let format_model (model : bool list) : string =
  model
  |> List.mapi (fun i b -> string_of_int (if b then i + 1 else -(i + 1)))
  |> String.concat " "
