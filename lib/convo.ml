type history = Chat.Msg.t Core.Classified.t list
type tool_calls = Chat.Msg.tool_call Core.Classified.t list

type state =
  Ready of history
| Awaiting of history * tool_calls

type agent = (Chat.Msg.t Core.Classified.t, state) Agent.t

let from_system_prompt (prompt: string) : history =
  [Core.gen_public_payload (Chat.Msg.System prompt)]

let ( let* ) = Result.bind

let get_next_state (core: Core.t) (agent_name: Agent.name) (h: history) : (state , string) result =
   let* response_task = Core.send_chat core agent_name h in
   let* response = Task.run response_task in
   let* msg = Core.response_to_msg response
              |> Option.to_result ~none:"No message in response" in
   let* tool_calls = Core.extract_tool_calls core agent_name msg in
   match tool_calls with
   | [] -> Ok (Ready (h @ [msg]))
   | _ -> Ok (Awaiting (h @ [msg], tool_calls))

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
                     get_next_state core agent_name (history @ [i])
                | Awaiting (history, awaiting) ->
                   let* (new_awaiting, _) = Core.check_tool_call core agent_name awaiting i in
                   (match new_awaiting with
                    | [] ->
                       get_next_state core agent_name (history @ [i])
                    | _ -> Ok (Awaiting (history @ [i], new_awaiting)))
              )
          ) st
      )
  | None -> None
