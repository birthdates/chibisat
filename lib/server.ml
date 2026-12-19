let now_iso () =
  let tm = Unix.localtime (Unix.time ()) in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d:%02d"
    (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
    tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec

let read_file path =
  try
    let ic = open_in_bin path in
    let len = in_channel_length ic in
    let data = really_input_string ic len in
    close_in ic;
    Some data
  with _ -> None

let find_index_html () =
  let candidates = [
    "web/index.html";
    Filename.concat (Filename.dirname Sys.executable_name) "../web/index.html";
    Filename.concat (Filename.dirname Sys.executable_name) "web/index.html";
  ] in
  List.find_map read_file candidates

let json_demos () =
  let esc = Persistence.json_escape in
  let items =
    Demos.all ()
    |> List.map (fun d ->
         Printf.sprintf
           {|{"id":"%s","name":"%s","category":"%s","expected":"%s","description":"%s","dimacs":"%s"}|}
           (esc d.Demos.id) (esc d.name) (esc d.category) (esc d.expected)
           (esc d.description) (esc d.dimacs))
  in
  "[" ^ String.concat "," items ^ "]"

let json_history () =
  let esc = Persistence.json_escape in
  let items =
    Persistence.load_recent 25
    |> List.map (fun e ->
         Printf.sprintf
           {|{"timestamp":"%s","label":"%s","status":"%s","nvars":%d,"nclauses":%d,"elapsed_ms":%.3f,"conflicts":%d}|}
           (esc e.Persistence.timestamp) (esc e.label) (esc e.status)
           e.nvars e.nclauses e.elapsed_ms e.conflicts)
  in
  "[" ^ String.concat "," items ^ "]"

let json_bench () =
  let esc = Persistence.json_escape in
  let rows = Bench.run_all () in
  let items =
    rows
    |> List.map (fun r ->
         Printf.sprintf
           {|{"name":"%s","nvars":%d,"nclauses":%d,"status":"%s","heuristic":"%s","elapsed_ms":%.3f,"decisions":%d,"propagations":%d,"conflicts":%d,"learned":%d,"restarts":%d}|}
           (esc r.Bench.name) r.nvars r.nclauses (esc r.status) (esc r.heuristic)
           r.elapsed_ms r.decisions r.propagations r.conflicts r.learned r.restarts)
  in
  "[" ^ String.concat "," items ^ "]"

let json_solve dimacs heuristic_str phase_saving restarts label =
  let esc = Persistence.json_escape in
  match Dimacs.parse_string dimacs with
  | Error msg ->
    Printf.sprintf {|{"ok":false,"error":"%s"}|} (esc msg)
  | Ok prob ->
    let heuristic =
      if String.lowercase_ascii heuristic_str = "seq" then Solver.Sequential
      else Solver.Vsids
    in
    let cfg = {
      Solver.default_config with
      heuristic;
      phase_saving;
      restarts;
      max_trace = 250;
    } in
    let res = Solver.solve_with_result ~config:cfg prob in
    let (status_s, model_json, verified) =
      match res.status with
      | Solver.Sat m ->
        let ok = match Dimacs.verify_model prob m with Ok () -> true | Error _ -> false in
        let m_str =
          m
          |> List.mapi (fun i b -> string_of_int (if b then i + 1 else -(i + 1)))
          |> String.concat ","
        in
        ("SAT", "[" ^ m_str ^ "]", ok)
      | Solver.Unsat -> ("UNSAT", "[]", true)
      | Solver.Unknown reason -> ("UNKNOWN:" ^ reason, "[]", false)
    in
    let status_short =
      match res.status with
      | Solver.Sat _ -> "SAT"
      | Solver.Unsat -> "UNSAT"
      | Solver.Unknown _ -> "UNKNOWN"
    in
    Persistence.append {
      timestamp = now_iso ();
      label = (if label = "" then "Custom Formula" else label);
      status = status_short;
      nvars = prob.nvars;
      nclauses = List.length prob.clauses;
      elapsed_ms = res.stats.elapsed_ms;
      conflicts = res.stats.conflicts;
    };
    let s = res.stats in
    let trace_json =
      res.trace
      |> List.map (fun ev ->
           Printf.sprintf
             {|{"step":%d,"kind":"%s","level":%d,"lit":"%s","detail":"%s"}|}
             ev.Solver.step (esc ev.kind) ev.level (esc ev.lit) (esc ev.detail))
      |> String.concat ","
    in
    Printf.sprintf
      {|{"ok":true,"status":"%s","verified":%b,"model":%s,"stats":{"nvars":%d,"nclauses":%d,"decisions":%d,"propagations":%d,"conflicts":%d,"learned":%d,"restarts":%d,"max_level":%d,"elapsed_ms":%.3f},"trace":[%s]}|}
      (esc status_s) verified model_json
      prob.nvars (List.length prob.clauses)
      s.decisions s.propagations s.conflicts s.learned_clauses
      s.restarts s.max_decision_level s.elapsed_ms
      trace_json

let send_response oc status content_type body =
  Printf.fprintf oc
    "HTTP/1.1 %s\r\nContent-Type: %s\r\nContent-Length: %d\r\nAccess-Control-Allow-Origin: *\r\nAccess-Control-Allow-Headers: Content-Type, X-Heuristic, X-Phase-Saving, X-Restarts, X-Label\r\nAccess-Control-Allow-Methods: GET, POST, OPTIONS\r\nConnection: close\r\n\r\n%s"
    status content_type (String.length body) body;
  flush oc

let get_header headers name =
  let lname = String.lowercase_ascii name in
  List.find_map (fun (k, v) -> if k = lname then Some v else None) headers

let read_request ic =
  let request_line = input_line ic |> String.trim in
  let headers = ref [] in
  let content_length = ref 0 in
  let rec read_hdrs () =
    let line = input_line ic in
    let trimmed = String.trim line in
    if trimmed <> "" then begin
      (match String.index_opt trimmed ':' with
       | Some idx ->
         let k = String.sub trimmed 0 idx |> String.trim |> String.lowercase_ascii in
         let v = String.sub trimmed (idx + 1) (String.length trimmed - idx - 1) |> String.trim in
         if k = "content-length" then
           (match int_of_string_opt v with Some n -> content_length := n | None -> ());
         headers := (k, v) :: !headers
       | None -> ());
      read_hdrs ()
    end
  in
  read_hdrs ();
  let body =
    if !content_length > 0 && !content_length <= 5_000_000 then
      really_input_string ic !content_length
    else ""
  in
  (request_line, !headers, body)

let handle_client fd =
  let ic = Unix.in_channel_of_descr fd in
  let oc = Unix.out_channel_of_descr fd in
  (try
     let (req_line, headers, body) = read_request ic in
     let parts = String.split_on_char ' ' req_line in
     match parts with
     | "OPTIONS" :: _ ->
       send_response oc "204 No Content" "text/plain" ""
     | "GET" :: path :: _ ->
       let clean_path =
         match String.index_opt path '?' with
         | Some i -> String.sub path 0 i
         | None -> path
       in
       (match clean_path with
        | "/" | "/index.html" ->
          (match find_index_html () with
           | Some html -> send_response oc "200 OK" "text/html; charset=utf-8" html
           | None -> send_response oc "404 Not Found" "text/plain" "web/index.html not found")
        | "/api/demos" ->
          send_response oc "200 OK" "application/json" (json_demos ())
        | "/api/history" ->
          send_response oc "200 OK" "application/json" (json_history ())
        | "/api/bench" ->
          send_response oc "200 OK" "application/json" (json_bench ())
        | _ ->
          send_response oc "404 Not Found" "application/json" {|{"error":"Not found"}|})
     | "POST" :: "/api/solve" :: _ ->
       let h = Stdlib.Option.value ~default:"vsids" (get_header headers "x-heuristic") in
       let ps = (Stdlib.Option.value ~default:"true" (get_header headers "x-phase-saving")) <> "false" in
       let rs = (Stdlib.Option.value ~default:"true" (get_header headers "x-restarts")) <> "false" in
       let label = Stdlib.Option.value ~default:"Custom Formula" (get_header headers "x-label") in
       let resp = json_solve body h ps rs label in
       send_response oc "200 OK" "application/json" resp
     | _ ->
       send_response oc "400 Bad Request" "application/json" {|{"error":"Bad request"}|}
   with _ -> ());
  (try close_out_noerr oc with _ -> ());
  (try Unix.close fd with _ -> ())

let start ~host ~port =
  let addr = Unix.inet_addr_of_string host in
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (addr, port));
  Unix.listen sock 32;
  Printf.printf "Chibisat Studio running at http://%s:%d\n%!" host port;
  while true do
    let (client_fd, _) = Unix.accept sock in
    handle_client client_fd
  done
