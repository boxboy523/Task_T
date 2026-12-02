type history = Chat.Message.t Core.Classified.t list

type chat_agent = (Chat.Message.t Core.Classified.t, history) Agent.t

let from_system_prompt (prompt: string) : history =
  [Core.gen_public_payload { Chat.Message.role = Chat.Message.System; content = prompt }]

let ( let* ) = Result.bind

let agent
      (core: Core.t)
      (model: Model.id)
      (state: history)
    : chat_agent =
  Agent.create (Agent.Model model) (
      fun s i ->
      Task.create (fun () ->
          let* request = Core.gen_request core model (s @ [i]) in
          let* response_task = Core.chat_request core request in
          let* response = Task.run response_task in
          let* message = Core.response_to_message response |> Option.to_result ~none:"No message in response" in
          Ok (s @ [i; message])
        )
    ) state
