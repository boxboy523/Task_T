open Taskt

let check label condition =
  if not condition then failwith label

(* 작업을 만들거나 map해도 실행되지 않고, run할 때마다 다시 실행된다. *)
let test_task () =
  let executions = ref 0 in
  let task =
    Task.create (fun () ->
      incr executions;
      21)
  in
  let doubled = Task.map (fun value -> value * 2) task in
  check "create/map must not execute the task" (!executions = 0);
  check "map must transform the result" (Task.run doubled = 42);
  check "the original task must execute once" (!executions = 1);
  check "a task can execute again" (Task.run doubled = 42);
  check "results are not cached" (!executions = 2)

let expect_ok = function
  | Ok value -> value
  | Error message -> failwith message

(* 첫 Agent의 갱신된 상태를 두 번째 Agent의 입력으로 전달한다. *)
let test_agent_workflow () =
  let events = ref [] in
  let normalize =
    Agent.create Agent.Bulitin (fun _state input ->
      Task.create (fun () ->
        events := !events @ [ "normalize" ];
        Ok (String.trim input))) ""
  in
  let measure =
    Agent.create Agent.Bulitin (fun _state input ->
      Task.create (fun () ->
        events := !events @ [ "measure" ];
        Ok (String.length input))) 0
  in
  let workflow =
    Agent.apply normalize "  hello  "
    |> Task.bind (fun result ->
      match result with
      | Error message -> Task.create (fun () -> Error message)
      | Ok updated -> Agent.apply measure (Agent.state updated))
  in
  check "building the workflow must not execute its tasks" (!events = []);
  let updated = Task.run workflow |> expect_ok in
  let result = Agent.state updated in
  check "the second agent must receive the first agent's state" (result = 5);
  check "agents must execute in order"
    (!events = [ "normalize"; "measure" ]);
  Printf.printf "Agent workflow: trim -> length = %d\n" result

let test_agent_run () =
  let executions = ref 0 in
  let accumulator =
    Agent.create Agent.Bulitin (fun state input ->
      Task.create (fun () ->
        incr executions;
        Ok (state + input))) 0
  in
  let first = Agent.run accumulator 21 |> expect_ok in
  check "Agent.run must execute the task once" (!executions = 1);
  let second = Agent.run first 21 |> expect_ok in
  check "the next run must use the updated state" (Agent.state second = 42);
  check "the first update must remain unchanged" (Agent.state first = 21);
  check "the initial agent must remain unchanged" (Agent.state accumulator = 0)

let test_adder () =
  let initial = Adder.gen_agent () in
  let first = Agent.run initial (2, 3) |> expect_ok in
  let second = Agent.run first (4, -4) |> expect_ok in
  check "adder must preserve its empty initial state"
    (Agent.state initial = None);
  check "adder must sum both inputs" (Agent.state first = Some 5);
  check "adder must ignore the previous sum and represent zero as a result"
    (Agent.state second = Some 0)

let test_adder_tool_desc () =
  match Tool.desc Adder.tool with
  | `Assoc fields ->
      check "tool description must declare a function"
        (List.assoc_opt "type" fields = Some (`String "function"));
      (match List.assoc_opt "function" fields with
       | Some (`Assoc fields) ->
           check "tool description must include the tool name"
             (List.assoc_opt "name" fields = Some (`String "adder"));
           check "tool description must include the schema under parameters"
             (List.assoc_opt "parameters" fields = Some Adder.tool.parameters)
       | _ -> failwith "tool description must include a function object")
  | _ -> failwith "tool description must be a JSON object"

let test_adder_tool_run () =
  let run fields = Tool.run Adder.tool (`Assoc fields) in
  check "adder tool must return the sum as a JSON integer"
    (run [ "a", `Int 2; "b", `Int 3 ] = Ok (`Int 5));
  check "adder tool must accept either field order and preserve zero"
    (run [ "b", `Int (-4); "a", `Int 4 ] = Ok (`Int 0));
  List.iter (fun (label, fields) ->
    check label (match run fields with Error _ -> true | Ok _ -> false))
    [ "adder tool must reject missing arguments", [ "a", `Int 2 ];
      "adder tool must reject non-integer arguments", [ "a", `String "2"; "b", `Int 3 ];
      "adder tool must reject extra arguments", [ "a", `Int 2; "b", `Int 3; "c", `Int 4 ] ]

let test_tool_permissions () =
  (* Test internals directly so the model response and execution count are
     controlled without exposing a new API or starting an HTTP server. *)
  let module Registry = Taskt__Core__Registry in
  let module Tool_call = Taskt__Core__Tool_call in
  let module Classified = Taskt__Core__Classified in
  let core = Registry.from_json (Yojson.Safe.from_string {|
    { "models": [{ "id": "local", "endpoint": "http://localhost",
                   "model": "stub", "location": "local" }],
      "tools": ["adder"],
      "agents": [{ "name": "chat", "model_id": "local", "allowed_tools": [] },
                 { "name": "math", "model_id": "local", "allowed_tools": ["adder"] }] }
  |}) |> expect_ok in
  let executions = ref 0 in
  let adder = Hashtbl.find core.tools "adder" in
  Hashtbl.replace core.tools "adder" { adder with apply = (fun agent args ->
    let task = adder.apply agent args |> expect_ok in
    Ok (Task.create (fun () -> incr executions; Task.run task))) };
  let response = Chat.Response.parse {|
    { "id": "response_1", "object": "chat.completion", "created": 0, "model": "stub",
      "choices": [{ "index": 0, "finish_reason": "tool_calls",
        "message": { "role": "assistant", "content": null, "tool_calls": [
          { "id": "call_1", "type": "function",
            "function": { "name": "adder", "arguments": "{\"a\":127,\"b\":53}" } }
        ] } }] }
  |} |> expect_ok in
  let message = match response.choices with
    | [choice] -> Classified.gen_payload Classified.Public choice.message
    | _ -> failwith "expected one model response choice"
  in
  let denied = Error "Tool not allowed for agent: adder" in
  check "tool requests from agents without permission must be rejected"
    (Tool_call.extract_tool_calls core "chat" message = denied);
  check "a rejected tool request must not execute the tool" (!executions = 0);
  let pending = match Tool_call.extract_tool_calls core "math" message |> expect_ok with
    | [call] -> call
    | _ -> failwith "expected one allowed tool call"
  in
  let task = Tool_call.run_tool_call core pending |> expect_ok in
  check "building the allowed tool task must not execute it" (!executions = 0);
  let result = Task.run task |> expect_ok in
  check "an allowed tool must execute once and preserve the call ID"
    (!executions = 1 && Classified.unwrap_public result =
      Some (Chat.Msg.Tool { id = "call_1"; content = "180" }));
  let math = Hashtbl.find core.agents "math" in
  Hashtbl.replace core.agents "math" { math with allowed_tools = [] };
  executions := 0;
  (match Tool_call.run_tool_call core pending with
   | Error message -> check "execution must recheck permissions" (Error message = denied)
   | Ok task -> ignore (Task.run task); failwith "revoked tool permission was accepted");
  check "a revoked tool call must not execute the tool" (!executions = 0)

let test_read_file () =
  let module Registry = Taskt__Core__Registry in
  let module Tool_call = Taskt__Core__Tool_call in
  let module Classified = Taskt__Core__Classified in
  let outside = Filename.temp_file "taskt-outside-" ".txt" in
  let root = outside ^ ".workspace" in
  Unix.mkdir root 0o700;
  let inside = Filename.concat root "note.txt" in
  let public = Filename.concat root "public.txt" in
  let unlisted = Filename.concat root "unlisted.txt" in
  let link = Filename.concat root "link.txt" in
  Fun.protect ~finally:(fun () ->
    List.iter (fun file -> if Sys.file_exists file then Sys.remove file)
      [link; inside; public; unlisted; outside];
    Unix.rmdir root) (fun () ->
    Out_channel.with_open_bin inside (fun ch -> output_string ch "workspace note");
    Out_channel.with_open_bin public (fun ch -> output_string ch "public note");
    Out_channel.with_open_bin unlisted (fun ch -> output_string ch "unlisted note");
    Out_channel.with_open_bin outside (fun ch -> output_string ch "not in workspace");
    Unix.symlink outside link;
    let config = Yojson.Safe.from_string (Printf.sprintf {|
      { "models": [
          { "id": "local", "endpoint": "http://localhost", "model": "stub", "location": "local" },
          { "id": "cloud", "endpoint": "http://localhost", "model": "stub", "location": "cloud" }
        ], "tools": ["read_file"], "agents": [
          { "name": "reader", "model_id": "local", "allowed_tools": ["read_file"], "working_directory": %s,
            "readable_paths": { "note.txt": "private", "public.txt": "public", "link.txt": "public" } },
          { "name": "remote", "model_id": "cloud", "allowed_tools": ["read_file"], "working_directory": %s,
            "readable_paths": { "note.txt": "private", "public.txt": "public" } },
          { "name": "empty", "model_id": "local", "allowed_tools": ["read_file"], "working_directory": %s }
        ] }
    |} (Yojson.Safe.to_string (`String root)) (Yojson.Safe.to_string (`String root))
       (Yojson.Safe.to_string (`String root))) in
    let core = Registry.from_json config |> expect_ok in
    let prepare agent path =
      let args = Yojson.Safe.to_string (`Assoc ["path", `String path]) in
      let message = Chat.Msg.Assistant { content = None;
        tool_calls = [{ id = "read_1"; name = "read_file"; args }] } in
      let input = Classified.gen_payload Classified.Public message in
      match Tool_call.extract_tool_calls core agent input |> expect_ok with
      | [call] -> Tool_call.run_tool_call core call
      | _ -> failwith "expected one read_file call"
    in
    let read path = Result.bind (prepare "reader" path) Task.run in
    let output = read "note.txt" |> expect_ok in
    let model = Hashtbl.find core.models "local" in
    check "read_file must return scoped contents as a private tool result"
      (Classified.get_level output = Classified.Private &&
       Classified.get_payload model output =
         Ok (Chat.Msg.Tool { id = "read_1"; content = "\"workspace note\"" }));
    let public_result = Result.bind (prepare "remote" "public.txt") Task.run |> expect_ok in
    check "an explicitly public file produces a public result"
      (Classified.unwrap_public public_result =
         Some (Chat.Msg.Tool { id = "read_1"; content = "\"public note\"" }));
    List.iter (fun path ->
      check ("read_file must deny path: " ^ path) (Result.is_error (prepare "reader" path)))
      ["../" ^ Filename.basename outside; outside; "unlisted.txt"];
    check "a listed symlink is still blocked by the filesystem guard"
      (Result.is_error (Task.run (prepare "reader" "link.txt" |> expect_ok)));
    check "a missing readable_paths list denies reads by default"
      (Result.is_error (prepare "empty" "public.txt"));
    check "a private file must not create an execution task for a cloud model"
      (Result.is_error (prepare "remote" "note.txt")))

let () =
  test_task ();
  test_agent_workflow ();
  test_agent_run ();
  test_adder ();
  test_adder_tool_desc ();
  test_adder_tool_run ();
  test_tool_permissions ();
  test_read_file ();
  print_endline "All Task/Agent/Tool tests passed."
