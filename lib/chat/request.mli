type t = {
    messages : Msg.t list;
    tools: Yojson.Safe.t list;
    max_tokens : int option;
}

val to_json : t -> string -> Yojson.Safe.t
val send :
  ?transport:(Model.connection -> string -> (string, string) Lwt_result.t) ->
  Model.connection -> t -> (string, string) Lwt_result.t
