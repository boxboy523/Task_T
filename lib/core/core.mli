module Classified : sig
  type 'a t
  val get_level : 'a t -> Classified.level
end

type t

type request = {
    model_id: Model.id;
    chat: Chat.Request.t Classified.t;
  }

val chat_request : t -> request -> ((Chat.Response.t, string) result Task.t, string) result

val from_json : Yojson.Safe.t -> (t, string) result

val gen_public_payload : 'a -> 'a Classified.t

val gen_request : t -> Model.id -> Chat.Message.t Classified.t list -> (request, string) result
