module Classified : sig
  type 'a t
  val get_level : 'a t -> Classified.level
  val unwrap_public : 'a t -> 'a option
end

type t

type request = {
    model_id: Model.id;
    chat: Chat.Request.t Classified.t;
  }

val chat_request : t -> request -> ((Chat.Response.t Classified.t, string) result Task.t, string) result

val response_to_message : Chat.Response.t Classified.t -> Chat.Message.t Classified.t option

val from_json : Yojson.Safe.t -> (t, string) result

val gen_public_payload : 'a -> 'a Classified.t

val gen_request : t -> Model.id -> Chat.Message.t Classified.t list -> (request, string) result
