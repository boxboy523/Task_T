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
    ] ]
  in
  let result =
    let* core = Core.from_json config in
    let history = Conversation.from_system_prompt "You are a helpful assistant." in
    let agent = Conversation.gen_agent core model_id history in
    let user_message = Core.gen_public_payload { Chat.Message.role = Chat.Message.User; content = "It's raining today." } in
    let* updated_agent = Agent.run agent user_message in
    let user_message2 = Core.gen_public_payload { Chat.Message.role = Chat.Message.User; content = "What is the weather like today?" } in
    let* updated_agent = Agent.run updated_agent user_message2 in
    let updated_history = Agent.state updated_agent in
    Ok updated_history
  in
  match result with
  | Ok history ->
     (match (List.rev history) with
     | [] -> print_endline "No messages in history."
     | last_message::_ ->
        let message = Core.Classified.unwrap_public last_message in
       ( match message with
        | Some msg -> print_endline ("Last message: " ^ msg.content)
        | None -> print_endline "Last message is not public."))
  | Error e -> print_endline ("Error: " ^ e)
