open Taskt

let ( let* ) = Result.bind

let () =
  let model_id = "local-reasoner" in
  let config : Yojson.Safe.t =
    `Assoc [ "models", `List [
      `Assoc [
        "id", `String model_id;
        "endpoint", `String "http://127.0.0.1:8080/v1/chat/completions";
        "model", `String "swift-1.5";
        "location", `String "local";
      ];
    ] ]
  in
  let result =
    let* core = Core.from_json config in
    let history = Conversation.from_system_prompt "You are a helpful assistant." in
    Conversation.one_turn core model_id (Core.gen_public_payload { Chat.Message.role = Chat.Message.User; content = "Hello, how are you?" }) history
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
