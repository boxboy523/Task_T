module Classified = Classified

type t = {
    models: (Model.id, Model.t) Hashtbl.t;
  }

let ( let* ) = Result.bind

let from_json (json: Yojson.Safe.t) : (t, string) result =
  let open Yojson.Safe.Util in
  let models_json = json |> member "models" |> to_list in
  let models = Hashtbl.create (List.length models_json) in
  let rec parse_models = function
    | [] -> Ok ()
    | model_json::rest ->
      let* model = Model.from_json model_json in
      Hashtbl.add models model.id model;
      parse_models rest
  in
  let* () = parse_models models_json in
    Ok { models }

type request = {
    model_id: Model.id;
    chat: Chat.Request.t Classified.t;
  }

let chat_request (core: t) (request: request) : ((Chat.Response.t Classified.t, string) result Task.t, string) result =
  let* model = Hashtbl.find_opt core.models request.model_id |> Option.to_result ~none:"Model not found" in
  let level = Classified.get_level request.chat in
  let* request = Classified.get_payload model request.chat in
  Ok (
      Task.create
        (fun () ->
          let* body =
            try Lwt_main.run (Chat.Request.send model.connection request)
            with
            | Unix.Unix_error (err, op, _) ->
               Error (Printf.sprintf "Unix error in %s: %s" op (Unix.error_message err))
          in
          let* response = Chat.Response.parse body in
          Ok(Classified.gen_payload level response)))

let response_to_message (response: Chat.Response.t Classified.t) : Chat.Message.t Classified.t option =
  match response.payload.choices with
  | [] -> None
  | choice::_ -> Some (Classified.gen_payload (Classified.get_level response) choice.message)

let gen_public_payload (payload: 'a) : 'a Classified.t =
  { Classified.level = Classified.Public; payload }

let gen_request (core: t) (model_id: Model.id) (history: Chat.Message.t Classified.t list) : (request, string) result =
  let* model = Hashtbl.find_opt core.models model_id |> Option.to_result ~none:"Model not found" in
  let max_level = List.fold_left (fun acc msg -> Classified.join_levels acc (Classified.get_level msg)) Classified.Public history in
  let* history = (fun msgs ->
      let rec unwrap = function
        | [] -> Ok []
        | msg::rest ->
           let* payload = Classified.get_payload model msg in
           let* rest_payloads = unwrap rest in
           Ok (payload::rest_payloads)
      in
      unwrap msgs) history in
  Ok { model_id; chat = { Classified.level = max_level; payload = { Chat.Request.messages = history; max_tokens = model.max_tokens } } }
