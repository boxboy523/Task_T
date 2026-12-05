open Taskt

let ( let* ) = Result.bind

let () =
  let model_id = "local-reasoner" in
  let config : Yojson.Safe.t =
    `Assoc [ "models", `List [
      `Assoc [
        "id", `String model_id;
        "endpoint", `String "http://desktop:8080/v1/chat/completions";
        "model", `String "Inkling 2 Mini";
        "location", `String "local";
      ];
    ];
    "agents", `List [
      `Assoc [ "name", `String "chat"; "model_id", `String model_id ];
    ] ]
  in
  let result =
    let* core = Core.from_json config in
    let history = Convo.from_system_prompt "You are a helpful assistant." in
    let* agent = Convo.gen_agent core "chat" (Convo.Ready history)
                 |> Option.to_result ~none:"Agent not found" in
    let user_message = Core.gen_public_payload (Chat.Msg.User "It's raining today.") in
    let* updated_agent = Agent.run agent user_message in
    let* () =
      match Agent.state updated_agent with
      | Convo.Ready _ -> Ok ()
      | Convo.Awaiting _ -> Error "Unexpected tool request in text-only example"
    in
    let user_message2 = Core.gen_public_payload (Chat.Msg.User "What is the weather like today?") in
    let* updated_agent = Agent.run updated_agent user_message2 in
    match Agent.state updated_agent with
    | Convo.Ready history -> Ok history
    | Convo.Awaiting _ -> Error "Unexpected tool request in text-only example"
  in
  match result with
  | Ok history ->
     (match (List.rev history) with
     | [] -> print_endline "No messages in history."
     | last_message::_ ->
        let message = Core.Classified.unwrap_public last_message in
       ( match message with
        | Some (Chat.Msg.Assistant { content = Some text; _ }) ->
            print_endline ("Last message: " ^ text)
        | Some _ -> print_endline "Last message has no assistant text."
        | None -> print_endline "Last message is not public."))
  | Error e -> print_endline ("Error: " ^ e)
