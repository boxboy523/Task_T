type history = Chat.Msg.t Core.Classified.t list
type tool_calls = Chat.Msg.tool_call Core.Classified.t list

type state =
  Ready of history
| Awaiting of history * tool_calls

type agent = (Chat.Msg.t Core.Classified.t, state) Agent.t

val from_system_prompt : string -> history

val gen_agent : Core.t -> Agent.name -> state -> agent option
