type choice = {
  index: int;
  message: Msg.t;
  finish_reason: string;
  }

type t = {
  id: string;
  object_type: string;
  created: int;
  model: string;
  choices: choice list;
  }

let ( let* ) = Result.bind

let parse (body: string) : (t, string) result =
  try
    let json = Yojson.Safe.from_string body in
    let open Yojson.Safe.Util in
    let id = member "id" json |> to_string in
    let object_type = member "object" json |> to_string in
    let created = member "created" json |> to_int in
    let model = member "model" json |> to_string in
    let rec collect acc = function
      | [] -> Ok (List.rev acc)
      | (Ok v)::xs -> collect (v::acc) xs
      | (Error e)::_ -> Error e
    in
    let* choices = member "choices" json |> to_list |> List.map (fun choice_json ->
      let index = member "index" choice_json |> to_int in
      let message_json = member "message" choice_json in
      let* content =
        match member "content" message_json with
        | `String s -> Ok (Some s)
        | `Null -> Ok None
        | _ -> Error "Invalid content in message"
      in
      let* () =
        match member "role" message_json with
        | `String "assistant" -> Ok ()
        | `String role -> Error ("Unexpected role: " ^ role)
        | _ -> Error "Missing role in message"
      in
      let* tool_calls =
        match member "tool_calls" message_json with
        | `List calls -> collect [] (List.map Msg.parse_tool_call calls)
        | `Null -> Ok []
        | _ -> Error "Invalid tool_calls in message"
      in
      let finish_reason = member "finish_reason" choice_json |> to_string in
      Ok { index;
           message =
             Msg.Assistant {
                 content;
                 tool_calls;
                 thought_signature = Msg.thought_signature_of_json message_json;
               };
           finish_reason }) |> fun results -> collect [] results
    in
    Ok { id; object_type; created; model; choices }
  with Yojson.Json_error msg -> Error ("JSON parsing error: " ^ msg)
