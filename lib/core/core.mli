module Classified : sig
  type 'a t
  val get_level : 'a t -> Classified.level
  val unwrap_public : 'a t -> 'a option
end

type t

val run_turn :
  t -> Agent.name -> Chat.Msg.t Classified.t list ->
  (Chat.Msg.t Classified.t list, string) result Task.t

val response_to_msg : Chat.Response.t Classified.t -> Chat.Msg.t Classified.t option

val from_json : Yojson.Safe.t -> (t, string) result

val gen_public_payload : 'a -> 'a Classified.t

val get_agent_id : t -> Agent.name -> Model.id option
