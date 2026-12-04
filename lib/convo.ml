type history = Chat.Msg.t Core.Classified.t list

type state =
  | Ready of history
  | AwaitingTools of history * Chat.Msg.tool_call list Core.Classified.t

type agent = (Chat.Msg.t Core.Classified.t, state) Agent.t

let from_system_prompt (prompt: string) : history =
  [Core.gen_public_payload (Chat.Msg.System prompt)]

let ( let* ) = Result.bind

let gen_agent
      (core: Core.t)
      (agent_name: Agent.name)
      (st: state)
    : agent option =
  match Core.get_agent_id core agent_name with
  | Some model ->
    Some(
        Agent.create (Agent.Model model) (
            fun s i ->
            Task.create (fun () ->
                match s with
                | Ready history ->
                   let* response_task = Core.send_chat core agent_name history in
                   let* response = Task.run response_task in
                   let* message =
                     Core.response_to_msg response
                     |> Option.to_result ~none:"No message in response" in
                   let* tool_calls = Core.extract_tool_calls core agent_name message in
                   match tool_calls with
                   | [] -> Ok (Ready (history @ [i; message]))
                   | tool_calls -> Ok (AwaitingTools (history @ [i; message], tool_calls))
                | AwaitingTools (history, tool_calls) ->
                   let* tool_results_task = Core.run_tool_calls
              )
          ) st
      )
  | None -> None
