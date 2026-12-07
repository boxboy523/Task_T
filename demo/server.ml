open Taskt

let ( let* ) = Lwt_result.bind
let agent_name = "docs"
let string s = `String s
let event edge text = `Assoc ["edge", string edge; "text", string text]
let error message = `Assoc ["error", string message]

let create_core endpoint model =
  let config = `Assoc [
    "models", `List [`Assoc ["id", string "local"; "endpoint", string endpoint;
                              "model", string model; "location", string "local"]];
    "tools", `List [string "adder"; string "read_file"; string "write_file"];
    "agents", `List [`Assoc ["name", string agent_name; "model_id", string "local";
                              "allowed_tools", `List [string "adder"; string "read_file"; string "write_file"];
                              "working_directory", string (Sys.getcwd ());
                              "readable_paths", `Assoc ["PLAN.org", string "public"];
                              "writable_directory", string "demo-output"]];
  ] in
  Core.from_json config

let new_agent core =
  let history = Convo.from_system_prompt
      "You are a helpful assistant. Use adder for integer addition. Use write_file only for files directly inside demo-output/. It replaces the full contents, so include the old text when adding to a file." in
  Convo.gen_agent core agent_name history |> Option.to_result ~none:"Agent not found"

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
      let events = List.concat_map (function
        | Some (Chat.Msg.User _) -> [event "input" "Chat UI → 에이전트 · Public";
                                     event "model" "에이전트 → 모델"]
        | Some (Chat.Msg.Tool _) -> [event "tool" "Core · 도구 실행 완료"]
        | _ -> []) history in
      Lwt_result.return (agent, ["events", `List (events @ [event "output" "에이전트 → Chat UI"]);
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
              "/api.mjs", ("api.mjs", "text/javascript; charset=utf-8")]

let turn_from_json body =
  let valid_message message = String.trim message <> "" && String.length message <= 2048 in
  let valid_id id = String.length id = 32 &&
    String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) id in
  try
    match Yojson.Safe.from_string body with
    | `Assoc ["message", `String message] when valid_message message -> Some (message, None)
    | `Assoc ["message", `String message; "session_id", `String id]
    | `Assoc ["session_id", `String id; "message", `String message]
      when valid_message message && valid_id id -> Some (message, Some id)
    | _ -> None
  with Yojson.Json_error _ -> None

let read_body body =
  let stream = Cohttp_lwt.Body.to_stream body in
  let buffer = Buffer.create 256 in
  let rec loop () =
    let* chunk = Lwt_stream.get stream in
    match chunk with
    | None -> Lwt.return_some (Buffer.contents buffer)
    | Some chunk when String.length chunk > 4096 - Buffer.length buffer -> Lwt.return_none
    | Some chunk -> Buffer.add_string buffer chunk; loop ()
  in
  loop ()

type session = {
  mutable agent: Convo.agent;
  mutable last_used: float;
  lock: Lwt_mutex.t;
}

let new_session_id () =
  let bytes = In_channel.with_open_bin "/dev/urandom" (fun ch ->
      In_channel.really_input_string ch 16 |> Option.get) in
  String.to_seq bytes |> Seq.map (fun c -> Printf.sprintf "%02x" (Char.code c))
  |> List.of_seq |> String.concat ""

let serve core =
  let port = 8088 in
  let host = Printf.sprintf "127.0.0.1:%d" port in
  let origin = "http://" ^ host in
  let sessions = Hashtbl.create 16 in
  let handle_turn message session_id =
    let now = Unix.gettimeofday () in
    Hashtbl.filter_map_inplace (fun _ session ->
        if now -. session.last_used > 1800. && not (Lwt_mutex.is_locked session.lock)
        then None else Some session) sessions;
    let run id session ~fresh =
      if Lwt_mutex.is_locked session.lock then
        json `Conflict (error "이 대화의 이전 요청을 아직 처리 중이에요.")
      else Lwt_mutex.with_lock session.lock (fun () ->
          let* result = Lwt_unix.with_timeout 60. (fun () -> run_turn session.agent message) in
          match result with
          | Error _ -> json `Bad_gateway (error "모델 응답 또는 도구 실행에 실패했어요.")
          | Ok (agent, reply) ->
              session.agent <- agent;
              session.last_used <- Unix.gettimeofday ();
              if fresh then Hashtbl.replace sessions id session;
              json `OK (`Assoc (("session_id", string id) :: reply)))
    in
    match session_id with
    | Some id -> (match Hashtbl.find_opt sessions id with
        | None -> json `Not_found (error "대화가 만료됐어요. 초기화하고 다시 시작하세요.")
        | Some session -> run id session ~fresh:false)
    | None -> (match new_agent core with
        | Error _ -> json `Bad_gateway (error "새 대화를 시작하지 못했어요.")
        | Ok agent ->
            let session = { agent; last_used = now; lock = Lwt_mutex.create () } in
            run (new_session_id ()) session ~fresh:true)
  in
  let callback _ request body =
    let headers = Cohttp.Request.headers request in
    let header = Cohttp.Header.get headers in
    let path = Uri.path (Cohttp.Request.uri request) in
    match Cohttp.Request.meth request, path with
    | _ when header "host" <> Some host -> json `Forbidden (error "로컬 데모 주소로 접속하세요.")
    | `POST, "/turn" ->
        if Option.fold ~none:false ~some:((<>) origin) (header "origin") then
          json `Forbidden (error "같은 주소에서만 요청할 수 있어요.")
        else if header "content-type" <> Some "application/json" then
          json `Unsupported_media_type (error "application/json 요청만 지원해요.")
        else Lwt.catch (fun () ->
          let* raw = Lwt_unix.with_timeout 5. (fun () -> read_body body) in
          match raw with
          | None -> json `Request_entity_too_large (error "요청이 너무 길어요.")
          | Some raw -> (match turn_from_json raw with
            | None -> json `Bad_request (error "유효한 메시지를 입력하세요.")
            | Some (message, session_id) -> handle_turn message session_id))
          (fun _ -> json `Bad_gateway (error "요청을 처리하지 못했어요."))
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
  Server.create ~mode:(`TCP (`Socket socket)) (Server.make ~callback ())

let () =
  match Array.to_list Sys.argv with
  | [_; endpoint; model] when Sys.file_exists "docs/index.html" ->
      Resolver_lwt.set_service ~f:Resolver_lwt_unix.static_service Resolver_lwt_unix.system;
      (match create_core endpoint model with
       | Ok core -> Lwt_main.run (serve core)
       | Error message -> prerr_endline message; exit 1)
  | _ -> prerr_endline "From the repo root: dune exec demo/server.exe -- MODEL_ENDPOINT MODEL_NAME"; exit 2
