type history = Chat.Message.t Core.Classified.t list

type agent = (Chat.Message.t Core.Classified.t, history) Agent.t

let from_system_prompt (prompt: string) : history =
  [Core.gen_public_payload { Chat.Message.role = Chat.Message.System; content = prompt }]

let ( let* ) = Result.bind

let gen_agent
      (core: Core.t)
      (agent_name: Agent.name)
      (state: history)
    : agent option =
  match Core.get_agent_id core agent_name with
  | Some model ->
    Some(
        Agent.create (Agent.Model model) (
            fun s i ->
            Task.create (fun () ->
                let* response_task = Core.send_chat core agent_name s in
                let* response = Task.run response_task in
                let* message = Core.response_to_message response
                               |> Option.to_result ~none:"No message in response" in
                Ok (s @ [i; message])
              )
          ) state
      )
  | None -> None
