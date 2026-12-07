type history = Chat.Msg.t Core.Classified.t list
type agent = (Chat.Msg.t Core.Classified.t, history) Agent.t

let from_system_prompt (prompt: string) : history =
  [Core.gen_public_payload (Chat.Msg.System prompt)]

let gen_agent (core: Core.t) (agent_name: Agent.name) (history: history) : agent option =
  match Core.get_agent_id core agent_name with
  | None -> None
  | Some model ->
      Some (Agent.create (Agent.Model model)
        (fun history message -> Core.run_turn core agent_name (history @ [message]))
        history)
