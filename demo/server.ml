open Taskt

let ( let* ) = Lwt_result.bind
let string s = `String s
let event edge text = `Assoc ["edge", string edge; "text", string text]
let error message = `Assoc ["error", string message]

let run_turn agent message =
  let previous_length = List.length (Agent.state agent) in
  let* agent = Agent.apply agent (Core.gen_public_payload (Chat.Msg.User message)) in
  let rec drop n = function
    | _ :: rest when n > 0 -> drop (n - 1) rest
    | messages -> messages
  in
  let history = drop previous_length (Agent.state agent) |> List.map Core.Classified.unwrap_public in
  match List.rev history with
  | Some (Chat.Msg.Assistant { content = Some text; _ }) :: _ when String.trim text <> "" ->
      let pending = Queue.create () in
      let tool_calls = List.filter_map (function
        | Some (Chat.Msg.Assistant { tool_calls; _ }) ->
            Queue.clear pending;
            List.iter (fun call -> Queue.add call pending) tool_calls;
            None
        | Some (Chat.Msg.Tool { id; content }) ->
            (match Queue.take_opt pending with
             | Some (call : Chat.Msg.tool_call) when call.id = id ->
                 Some (`Assoc ["name", string call.name; "result", string content])
             | _ -> None)
        | _ -> None) history in
      let events = List.concat_map (function
        | Some (Chat.Msg.User _) -> [event "input" "Chat UI → 에이전트 · Public";
                                     event "model" "에이전트 → 모델"]
        | Some (Chat.Msg.Tool _) -> [event "tool" "Core · 도구 실행 완료"]
        | _ -> []) history in
      Lwt_result.return (agent, ["events", `List (events @ [event "output" "에이전트 → Chat UI"]);
                  "tool_calls", `List tool_calls;
                  "reply", `Assoc ["content", string text; "level", string "Public"]])
  | _ -> Lwt_result.fail "No public text reply from the model"

module Server = Cohttp_lwt_unix.Server
open Lwt.Syntax

let respond status content_type body =
  Server.respond_string ~status ~body
    ~headers:(Cohttp.Header.of_list ["content-type", content_type; "cache-control", "no-store";
                                    "x-content-type-options", "nosniff"]) ()

let json status value = respond status "application/json" (Yojson.Safe.to_string value)
let assets = ["/", ("index.html", "text/html; charset=utf-8");
              "/style.css", ("style.css", "text/css; charset=utf-8");
              "/app.mjs", ("app.mjs", "text/javascript; charset=utf-8");
              "/api.mjs", ("api.mjs", "text/javascript; charset=utf-8");
              "/editor.mjs", ("editor.mjs", "text/javascript; charset=utf-8");
              "/file-tree.mjs", ("file-tree.mjs", "text/javascript; charset=utf-8")]

let valid_session_id id =
  String.length id = 32 && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) id

let session_id payload =
  match Yojson.Safe.Util.member "session_id" payload with
  | `Null -> None
  | `String id when valid_session_id id -> Some id
  | _ -> raise (Invalid_argument "유효하지 않은 세션이에요.")

let read_body ~limit body =
  let stream = Cohttp_lwt.Body.to_stream body in
  let buffer = Buffer.create 256 in
  let rec loop () =
    let* chunk = Lwt_stream.get stream in
    match chunk with
    | None -> Lwt.return_some (Buffer.contents buffer)
    | Some chunk when String.length chunk > limit - Buffer.length buffer -> Lwt.return_none
    | Some chunk -> Buffer.add_string buffer chunk; loop ()
  in
  loop ()

type session = {
  mutable agent: Convo.agent;
  mutable initial_agent: Convo.agent;
  workspace: string;
  mutable turns: int;
  mutable last_used: float;
  lock: Lwt_mutex.t;
}

let new_session_id () =
  let bytes = In_channel.with_open_bin "/dev/urandom" (fun ch ->
      In_channel.really_input_string ch 16 |> Option.get) in
  String.to_seq bytes |> Seq.map (fun c -> Printf.sprintf "%02x" (Char.code c))
  |> List.of_seq |> String.concat ""

let rec remove_tree path =
  match (Unix.lstat path).Unix.st_kind with
  | Unix.S_DIR ->
      Array.iter (fun name -> remove_tree (Filename.concat path name)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Unix.unlink path

let cleanup path = try remove_tree path with Unix.Unix_error _ | Sys_error _ -> ()

let serve ~port ~origin ~host ~frontend_origin =
  let workspace_base = Filename.concat (Filename.get_temp_dir_name ()) ("taskt-demo-" ^ new_session_id ()) in
  Unix.mkdir workspace_base 0o700;
  at_exit (fun () -> cleanup workspace_base);
  let sessions = Hashtbl.create 16 in
  let touch session = session.last_used <- Unix.gettimeofday () in
  let prune () =
    let now = Unix.gettimeofday () in
    Hashtbl.filter_map_inplace (fun _ session ->
        if now -. session.last_used > 1800. && not (Lwt_mutex.is_locked session.lock) then
          (cleanup session.workspace; None) else Some session) sessions
  in
  let rec expire () =
    let* () = Lwt_unix.sleep 60. in
    prune (); expire ()
  in
  Lwt.async expire;
  let expired () = json `Not_found (error "세션이 만료됐어요. 그래프를 다시 적용하세요.") in
  let busy () = json `Conflict (error "이 세션의 이전 요청을 아직 처리 중이에요.") in
  let ready id = json `OK (`Assoc ["session_id", string id]) in
  let handle_apply payload =
    let config = Yojson.Safe.Util.member "config" payload in
    let credentials = Yojson.Safe.Util.member "credentials" payload in
    let prepare workspace = Workflow.prepare ~workspace ~credentials config in
    match session_id payload with
    | Some id -> (match Hashtbl.find_opt sessions id with
        | None -> expired ()
        | Some session when Lwt_mutex.is_locked session.lock -> busy ()
        | Some session ->
            match prepare session.workspace with
            | Error message -> json `Bad_request (error message)
            | Ok agent ->
                session.agent <- agent; session.initial_agent <- agent; touch session; ready id)
    | None when Hashtbl.length sessions >= 32 ->
        json `Service_unavailable (error "데모 세션이 가득 찼어요. 잠시 뒤 다시 시도하세요.")
    | None ->
        let id = new_session_id () in
        let workspace = Filename.concat workspace_base ("session-" ^ new_session_id ()) in
        match prepare workspace with
        | Error message -> json `Bad_request (error message)
        | Ok agent ->
            Unix.mkdir workspace 0o700;
            (try
               Unix.mkdir (Filename.concat workspace "files") 0o700;
               Out_channel.with_open_bin (Filename.concat workspace "welcome.txt") (fun out ->
                   output_string out "This is your private Task<T> demo workspace.\n");
               let scripts = Filename.concat workspace "scripts" in
               Unix.mkdir scripts 0o700;
               Out_channel.with_open_bin (Filename.concat scripts "hello.py") (fun out ->
                   output_string out "print(\"Hello from sandboxed Python\")\n");
               let session = { agent; initial_agent = agent; workspace; turns = 0;
                               last_used = Unix.gettimeofday (); lock = Lwt_mutex.create () } in
               Hashtbl.add sessions id session;
               ready id
             with exn -> cleanup workspace; raise exn)
  in
  let with_session payload action =
    match session_id payload with
    | None -> json `Bad_request (error "먼저 그래프를 적용하세요.")
    | Some id -> (match Hashtbl.find_opt sessions id with
        | None -> expired ()
        | Some session when Lwt_mutex.is_locked session.lock -> busy ()
        | Some session -> Lwt_mutex.with_lock session.lock (fun () -> touch session; action session))
  in
  let handle_turn payload =
    let message = Yojson.Safe.Util.(member "message" payload |> to_string) in
    if String.trim message = "" || String.length message > 2048 then
      json `Bad_request (error "유효한 메시지를 입력하세요.")
    else with_session payload (fun session ->
        if session.turns >= 30 then json `Too_many_requests (error "이 세션의 데모 요청 한도에 도달했어요.")
        else (
          session.turns <- session.turns + 1;
          let* result = Lwt_unix.with_timeout 60. (fun () -> run_turn session.agent message) in
          match result with
          | Error message ->
              let message = Option.value ~default:"모델 응답 또는 도구 실행에 실패했어요."
                  (Public_endpoint.client_message message) in
              json `Bad_gateway (error message)
          | Ok (agent, reply) ->
              session.agent <- agent; touch session; json `OK (`Assoc reply)))
  in
  let handle_reset payload = with_session payload (fun session ->
      session.agent <- session.initial_agent; json `OK (`Assoc [])) in
  let workspace_directories = ["files"; "scripts"] in
  let visible_name name =
    String.is_valid_utf_8 name && not (String.starts_with ~prefix:".taskt-write-" name) in
  let handle_files payload = with_session payload (fun session ->
      let path = Yojson.Safe.Util.(member "path" payload |> to_string) in
      if path <> "." && not (List.mem path workspace_directories) then
        json `Bad_request (error "세션의 작업 공간 경로만 볼 수 있어요.")
      else
        let dir = if path = "." then session.workspace else Filename.concat session.workspace path in
        try
          if (Unix.lstat dir).Unix.st_kind <> Unix.S_DIR then
            json `Internal_server_error (error "작업 공간 디렉터리를 찾을 수 없어요.")
          else
            let names = Sys.readdir dir |> Array.to_list
                        |> List.filter visible_name
                        |> List.sort String.compare in
            let limit = 256 in
            let entries = names |> List.take limit |> List.filter_map (fun name ->
                let kind = (Unix.lstat (Filename.concat dir name)).Unix.st_kind in
                match kind with
                | Unix.S_REG -> Some (`Assoc ["name", string name; "kind", string "file"])
                | Unix.S_DIR when path = "." && List.mem name workspace_directories ->
                    Some (`Assoc ["name", string name; "kind", string "directory"])
                | _ -> None) in
            json `OK (`Assoc ["path", string path; "entries", `List entries;
                             "truncated", `Bool (List.length names > limit)])
        with Unix.Unix_error _ | Sys_error _ ->
          json `Internal_server_error (error "작업 공간 파일 목록을 읽지 못했어요.")) in
  let handle_file payload = with_session payload (fun session ->
      let path = Yojson.Safe.Util.(member "path" payload |> to_string) in
      let leaf name = visible_name name && name <> "" && name <> "." && name <> ".." &&
                      not (String.contains name '\000') in
      let allowed = match String.split_on_char '/' path with
        | [name] -> leaf name
        | [parent; name] -> List.mem parent workspace_directories && leaf name
        | _ -> false in
      if not allowed then json `Bad_request (error "세션의 작업 공간 파일만 볼 수 있어요.")
      else
        let* result = Core.read_workspace_text ~root:session.workspace path in
        match result with
        | Ok text when not (String.contains text '\000') -> json `OK (`Assoc ["text", string text])
        | _ -> json `Unprocessable_entity (error "이 파일은 미리 볼 수 없어요. UTF-8 텍스트 파일(최대 64 KiB)만 지원해요.")) in
  let callback _ request body =
    let headers = Cohttp.Request.headers request in
    let header = Cohttp.Header.get headers in
    let path = Uri.path (Cohttp.Request.uri request) in
    match Cohttp.Request.meth request, path with
    | _ when header "host" <> Some host -> json `Forbidden (error "설정된 데모 주소로 접속하세요.")
    | `POST, ("/apply" | "/turn" | "/reset" | "/files" | "/file") ->
        if Option.fold ~none:false ~some:(fun provided -> provided <> origin && Some provided <> frontend_origin)
            (header "origin") then
          json `Forbidden (error "허용된 데모 주소에서만 요청할 수 있어요.")
        else if header "content-type" <> Some "application/json" then
          json `Unsupported_media_type (error "application/json 요청만 지원해요.")
        else Lwt.catch (fun () ->
          let limit = if path = "/apply" then 32768 else 4096 in
          let* raw = Lwt_unix.with_timeout 5. (fun () -> read_body ~limit body) in
          match raw with
          | None -> json `Request_entity_too_large (error "요청이 너무 길어요.")
          | Some raw ->
              let payload = Yojson.Safe.from_string raw in
              prune ();
              (match path with
               | "/apply" -> handle_apply payload
               | "/turn" -> handle_turn payload
               | "/files" -> handle_files payload
               | "/file" -> handle_file payload
               | _ -> handle_reset payload))
          (function
            | Yojson.Json_error _ | Yojson.Safe.Util.Type_error _ -> json `Bad_request (error "요청 JSON을 확인하세요.")
            | Invalid_argument message -> json `Bad_request (error message)
            | Lwt.Canceled -> Lwt.fail Lwt.Canceled
            | _ -> json `Bad_gateway (error "요청을 처리하지 못했어요."))
    | `GET, path -> (match List.assoc_opt path assets with
        | None -> json `Not_found (error "페이지를 찾을 수 없어요.")
        | Some (file, mime) ->
            let data = In_channel.with_open_bin (Filename.concat "docs" file) In_channel.input_all in
            respond `OK mime data)
    | _ -> json `Not_found (error "페이지를 찾을 수 없어요.")
  in
  let socket = Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.setsockopt socket Unix.SO_REUSEADDR true;
  let* () = Lwt_unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, port)) in
  Lwt_unix.listen socket 16;
  Printf.printf "Open %s/\n%!" origin;
  let stop, stop_server = Lwt.wait () in
  let shutting_down = ref false in
  let on_signal _ =
    if not !shutting_down then (shutting_down := true; Lwt.wakeup_later stop_server ())
  in
  let _ = Lwt_unix.on_signal Sys.sigint on_signal in
  let _ = Lwt_unix.on_signal Sys.sigterm on_signal in
  Server.create ~stop ~mode:(`TCP (`Socket socket)) (Server.make ~callback ())

let origin_uri name value =
  let uri = Uri.of_string value in
  let scheme = Uri.scheme uri in
  if (scheme <> Some "http" && scheme <> Some "https") || Uri.host uri = None ||
     Uri.userinfo uri <> None || Uri.path uri <> "" || Uri.query uri <> [] || Uri.fragment uri <> None then
    invalid_arg (name ^ " must be an HTTP(S) origin without a path");
  uri

let () =
  match Array.to_list Sys.argv with
  | [_] when Sys.file_exists "docs/index.html" ->
      let env key default = Option.value ~default (Sys.getenv_opt key) in
      let port = int_of_string (env "TASKT_DEMO_PORT" "8088") in
      let origin = env "TASKT_DEMO_ORIGIN" (Printf.sprintf "http://127.0.0.1:%d" port) in
      let uri = origin_uri "TASKT_DEMO_ORIGIN" origin in
      let scheme = Uri.scheme uri in
      let frontend_origin = Sys.getenv_opt "TASKT_DEMO_FRONTEND_ORIGIN" |> Option.map (fun value ->
          let uri = origin_uri "TASKT_DEMO_FRONTEND_ORIGIN" value in
          if Uri.scheme uri <> Some "https" then invalid_arg "TASKT_DEMO_FRONTEND_ORIGIN requires HTTPS";
          value) in
      if scheme = Some "http" && not (List.mem (Uri.host uri) [Some "127.0.0.1"; Some "localhost"]) then
        invalid_arg "API keys require HTTPS for remote browsers; use an HTTPS reverse proxy to the loopback server";
      let prefix = String.length (Option.get scheme) + 3 in
      let host = String.sub origin prefix (String.length origin - prefix) in
      Lwt_main.run (serve ~port ~origin ~host ~frontend_origin)
  | _ -> prerr_endline "From the repo root: dune exec demo/server.exe"; exit 2
