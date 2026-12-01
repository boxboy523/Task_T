type history = Chat.Message.t Core.Classified.t list

val from_system_prompt : string -> history

val one_turn :
  Core.t ->
  Model.id ->
  Chat.Message.t Core.Classified.t ->
  history ->
  (history, string) result
