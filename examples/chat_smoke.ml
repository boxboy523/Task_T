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
    let message = Chat.Message.{ role = User; content = "Reply with a short greeting in Korean" } in
    let messages = [Core.gen_public_payload message] in
    let* request = Core.gen_request core model_id messages in
    let* task = Core.chat_request core request in
    let* response = Task.run task in
    List.nth_opt response.choices 0 |> Option.to_result ~none:"No choices returned"
  in
  match result with
  | Ok choice ->
     let message = choice.message in
     Printf.printf "Role: %s\nContent: %s\n"
       (Chat.Message.role_to_str message.role)
       message.content
  | Error msg ->
     Printf.eprintf "Error: %s\n" msg;
     exit 1
