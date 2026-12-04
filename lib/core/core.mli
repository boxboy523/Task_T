module Classified : sig
  type 'a t
  val get_level : 'a t -> Classified.level
  val unwrap_public : 'a t -> 'a option
end

type t

val send_chat : t -> Agent.name -> Chat.Msg.t Classified.t list -> ((Chat.Response.t Classified.t, string) result Task.t, string) result

val response_to_msg : Chat.Response.t Classified.t -> Chat.Msg.t Classified.t option

val extract_tool_calls : t -> Agent.name -> Chat.Msg.t Classified.t -> (Chat.Msg.tool_call list Classified.t, string) result

val run_tool_calls : t -> Agent.name -> Chat.Msg.t Classified.t -> (Chat.Msg.t Classified.t list, string) result Task.t

val from_json : Yojson.Safe.t -> (t, string) result

val gen_public_payload : 'a -> 'a Classified.t

val get_agent_id : t -> Agent.name -> Model.id option
