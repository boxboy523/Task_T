type history = Chat.Message.t Core.Classified.t list
type chat_agent = (Chat.Message.t Core.Classified.t, history) Agent.t

val from_system_prompt : string -> history

val agent : Core.t -> Model.id -> history -> chat_agent
