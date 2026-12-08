module Classified : sig
  type 'a t
  val get_level : 'a t -> Classified.level
  val unwrap_public : 'a t -> 'a option
end

type t

val run_turn :
  t -> Agent.name -> Chat.Msg.t Classified.t list ->
  (Chat.Msg.t Classified.t list, string) Lwt_result.t

val response_to_msg : Chat.Response.t Classified.t -> Chat.Msg.t Classified.t option

val from_json :
  ?transport:(Model.id -> Model.connection -> string -> (string, string) Lwt_result.t) ->
  Yojson.Safe.t -> (t, string) result

val gen_public_payload : 'a -> 'a Classified.t

val get_agent_id : t -> Agent.name -> Model.id option

(** Host-side read for an already authorized workspace, not an agent tool. *)
val read_workspace_text : root:string -> string -> (string, string) Lwt_result.t
