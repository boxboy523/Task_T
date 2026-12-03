type history = Chat.Message.t Core.Classified.t list
type agent = (Chat.Message.t Core.Classified.t, history) Agent.t

val from_system_prompt : string -> history

val gen_agent : Core.t -> Agent.name -> history -> agent option
