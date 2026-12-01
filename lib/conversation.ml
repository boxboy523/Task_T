type history = Chat.Message.t Core.Classified.t list

let from_system_prompt (prompt: string) : history =
  [Core.gen_public_payload { Chat.Message.role = Chat.Message.System; content = prompt }]

let ( let* ) = Result.bind

let one_turn (core: Core.t) (model_id: Model.id) (user_message: Chat.Message.t Core.Classified.t) (history: history) : (history, string) result =
  let* request = Core.gen_request core model_id (history @ [user_message]) in
  let* response_task = Core.chat_request core request in
  let* response = Task.run response_task in
  let* message = Core.response_to_message response |> Option.to_result ~none:"No message returned" in
  Ok (history @ [user_message; message])
