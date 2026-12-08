open Taskt

let ( let* ) = Lwt_result.bind

let print_message message =
  match Core.Classified.unwrap_public message with
  | Some (Chat.Msg.System text) -> Printf.printf "[system] %s\n%!" text
  | Some (Chat.Msg.User text) -> Printf.printf "[user] %s\n%!" text
  | Some (Chat.Msg.Assistant { content; tool_calls; _ }) ->
      Option.iter (Printf.printf "[assistant] %s\n%!") content;
      List.iter (fun (call : Chat.Msg.tool_call) ->
        Printf.printf "[tool call %s] %s(%s)\n%!" call.id call.name call.args
      ) tool_calls
  | Some (Chat.Msg.Tool { id; content }) ->
      Printf.printf "[tool result %s] %s\n%!" id content
  | None -> print_endline "[non-public message hidden]"

let run endpoint model working_directory =
  let model_id = "local-reasoner" in
  let config : Yojson.Safe.t =
    `Assoc [ "models", `List [
      `Assoc [
        "id", `String model_id;
        "endpoint", `String endpoint;
        "model", `String model;
        "location", `String "local";
      ];
    ];
    "tools", `List [`String "read_file"];
    "agents", `List [
      `Assoc [
        "name", `String "chat";
        "model_id", `String model_id;
        "allowed_tools", `List [`String "read_file"];
        "working_directory", `String working_directory;
        "readable_paths", `Assoc ["PLAN.org", `String "public"];
      ];
    ] ]
  in
  let result =
    let* core = Lwt_result.lift (Core.from_json config) in
    let history = Convo.from_system_prompt "You are a helpful assistant." in
    let* agent = Lwt_result.lift (Convo.gen_agent core "chat" history
                 |> Option.to_result ~none:"Agent not found") in
    let user_message = Core.gen_public_payload (Chat.Msg.User
      "Read PLAN.org. According to the implementation section, what language and build tool does the project use?") in
    let* updated_agent = Agent.apply agent user_message in
    let history = Agent.state updated_agent in
    List.iter print_message history;
    Lwt_result.lift (
    match List.rev history with
    | reply :: result :: request :: _ ->
        (match Core.Classified.unwrap_public reply,
               Core.Classified.unwrap_public result,
               Core.Classified.unwrap_public request with
         | Some (Chat.Msg.Assistant { content = Some text; _ }),
           Some (Chat.Msg.Tool { id; _ }),
           Some (Chat.Msg.Assistant { tool_calls; _ })
           when String.trim text <> "" && List.exists (fun (call : Chat.Msg.tool_call) ->
             call.name = "read_file" && call.id = id) tool_calls -> Ok ()
         | _ -> Error "Expected a public read_file result and a final answer")
    | _ -> Error "Expected a read_file call, a result, and a final answer")
  in
  result

let () =
  let endpoint, model = match Array.to_list Sys.argv with
    | [_] -> "http://desktop:8080/v1/chat/completions", "Qwen4-KO-Gate"
    | [_; endpoint; model] -> endpoint, model
    | _ -> prerr_endline "Usage: chat_smoke.exe [MODEL_ENDPOINT MODEL_NAME]"; exit 2
  in
  Resolver_lwt.set_service ~f:Resolver_lwt_unix.static_service Resolver_lwt_unix.system;
  (* Stage only the sample document, not the rest of the repository. *)
  let marker = Filename.temp_file "taskt-plan-smoke-" "" in
  let workspace = marker ^ ".workspace" in
  let destination = Filename.concat workspace "PLAN.org" in
  let result =
    Fun.protect ~finally:(fun () -> Sys.remove marker) (fun () ->
      Unix.mkdir workspace 0o700;
      Fun.protect ~finally:(fun () ->
        if Sys.file_exists destination then Sys.remove destination;
        Unix.rmdir workspace) (fun () ->
        let contents = In_channel.with_open_bin "PLAN.org" In_channel.input_all in
        Out_channel.with_open_bin destination (fun ch -> output_string ch contents);
        Lwt_main.run (run endpoint model workspace)))
  in
  match result with
  | Ok () -> ()
  | Error e ->
      prerr_endline ("Error: " ^ e);
      exit 1
