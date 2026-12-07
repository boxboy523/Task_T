open Taskt
open Lwt.Syntax

let check label condition = if not condition then failwith label
let expect_ok = function Ok value -> value | Error message -> failwith message
let text value = `String value
let assistant content = `Assoc ["role", text "assistant"; "content", text content]
let tool_call name args = `Assoc [
  "role", text "assistant"; "content", `Null;
  "tool_calls", `List [`Assoc ["id", text "call_1"; "type", text "function";
    "function", `Assoc ["name", text name; "arguments", text args]]]]

let response message = `Assoc [
  "id", text "response_1"; "object", text "chat.completion";
  "created", `Int 0; "model", text "stub";
  "choices", `List [`Assoc ["index", `Int 0; "finish_reason", text "stop";
                            "message", message]]]

let test_chat () =
  let socket = Lwt_unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  let* () = Lwt_unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) in
  Lwt_unix.listen socket 8;
  let port = match Lwt_unix.getsockname socket with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> assert false
  in
  let endpoint = Printf.sprintf "http://127.0.0.1:%d/v1/chat/completions" port in
  let steps = Queue.create () in
  let failures = ref [] in
  let module Server = Cohttp_lwt_unix.Server in
  let callback _ request body =
    Lwt.catch (fun () ->
      check "model endpoint uses POST" (Cohttp.Request.meth request = `POST);
      let* body = Cohttp_lwt.Body.to_string body in
      let step = Queue.take steps in
      let message = step (Yojson.Safe.from_string body) in
      Server.respond_string ~status:`OK ~body:(Yojson.Safe.to_string (response message)) ())
      (fun exn ->
        failures := Printexc.to_string exn :: !failures;
        Server.respond_string ~status:`Internal_server_error ~body:"fixture failed" ())
  in
  let stop, stop_server = Lwt.wait () in
  let server = Server.create ~stop ~mode:(`TCP (`Socket socket)) (Server.make ~callback ()) in
  Lwt.finalize (fun () ->
    let core = Core.from_json (`Assoc [
      "models", `List [`Assoc ["id", text "local"; "endpoint", text endpoint;
                                "model", text "stub"; "location", text "local"]];
      "tools", `List [text "adder"];
      "agents", `List [`Assoc ["name", text "chat"; "model_id", text "local";
                                "allowed_tools", `List [text "adder"]]]]) |> expect_ok in
    let history = Convo.from_system_prompt "Use tools when needed." in
    let agent = Convo.gen_agent core "chat" history |> Option.get in
    let user message = Core.gen_public_payload (Chat.Msg.User message) in
    let open Yojson.Safe.Util in
    Queue.add (fun body ->
      check "adder schema reaches the model"
        (body |> member "tools" |> to_list |> List.exists (fun tool ->
          tool |> member "function" |> member "name" = text "adder"));
      tool_call "adder" "{\"a\":2,\"b\":3}") steps;
    Queue.add (fun body ->
      let messages = body |> member "messages" |> to_list in
      let result = List.hd (List.rev messages) in
      check "tool result reaches model with its call ID"
        (member "role" result = text "tool" &&
         member "tool_call_id" result = text "call_1" &&
         member "content" result = text "5");
      assistant "2 + 3 = 5") steps;
    let* updated = Agent.apply agent (user "2 + 3") in
    let updated = expect_ok updated in
    check "Agent retains system, user, tool request, result, and reply"
      (List.length (Agent.state updated) = 5);
    check "initial Agent state is unchanged" (List.length (Agent.state agent) = 1);
    Queue.add (fun body ->
      let messages = body |> member "messages" |> to_list in
      check "next turn carries complete previous history" (List.length messages = 6);
      check "previous reply is retained"
        (member "content" (List.nth messages 4) = text "2 + 3 = 5");
      assistant "The previous answer was 5") steps;
    let* next = Agent.apply updated (user "What was the answer?") in
    check "next turn extends history" (List.length (Agent.state (expect_ok next)) = 7);
    Queue.add (fun _ -> tool_call "not_allowed" "{}") steps;
    let* denied = Agent.apply agent (user "Use a forbidden tool") in
    check "forbidden tool produces Error without another model request"
      (denied = Error "Tool not allowed for agent: not_allowed");
    Queue.add (fun _ -> tool_call "adder" "not JSON") steps;
    let* invalid = Agent.apply agent (user "Use invalid arguments") in
    check "invalid tool arguments propagate Error" (Result.is_error invalid);
    check "all expected requests completed" (Queue.is_empty steps);
    check "fixture assertions passed" (!failures = []);
    Lwt.return_unit)
    (fun () -> Lwt.wakeup_later stop_server (); server)

let () =
  Resolver_lwt.set_service ~f:Resolver_lwt_unix.static_service Resolver_lwt_unix.system;
  Lwt_main.run (Lwt_unix.with_timeout 10. test_chat);
  print_endline "Async chat/tool/history tests passed."
