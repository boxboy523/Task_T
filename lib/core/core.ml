module Classified = Classified

type agent_entry = {
    model_id: Model.id;
    allowd_tools: Tool.name list;
  }

type tool_entry = {
    schema: Yojson.Safe.t;
    apply: Yojson.Safe.t -> ((Yojson.Safe.t, string) result Task.t, string) result;
  }

type t = {
    models: (Model.id, Model.t) Hashtbl.t;
    tools: (Tool.name, tool_entry) Hashtbl.t;
    agents: (Agent.name, agent_entry) Hashtbl.t;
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
  Ok { models; tools = Hashtbl.create 0; agents = Hashtbl.create 0 }


let gen_tool_schemes (core: t) (tool_names: Tool.name list) : (Yojson.Safe.t list, string) result =
  let rec aux acc = function
    | [] -> Ok (List.rev acc)
    | name::rest ->
      match Hashtbl.find_opt core.tools name with
      | None -> Error ("Tool not found: " ^ name)
      | Some tool_entry ->
        aux (tool_entry.schema :: acc) rest
  in
  aux [] tool_names

let gen_chat_request
      (model: Model.t)
      (tool_schemes: Yojson.Safe.t list)
      (history: Chat.Message.t Classified.t list)
    : (Chat.Request.t Classified.t, string) result =
  let max_level =
    List.fold_left
      (fun acc msg -> Classified.join_levels acc (Classified.get_level msg))
      Classified.Public history in
  let* history = (fun msgs ->
      let rec unwrap = function
        | [] -> Ok []
        | msg::rest ->
           let* payload = Classified.get_payload model msg in
           let* rest_payloads = unwrap rest in
           Ok (payload::rest_payloads)
      in
      unwrap msgs) history in
  Ok {
      Classified.level = max_level;
      payload = { Chat.Request.messages = history; tools = tool_schemes; max_tokens = model.max_tokens }
    }


let send_chat (core: t) (agent_name: Agent.name) (history: Chat.Message.t Classified.t list)
    : ((Chat.Response.t Classified.t, string) result Task.t, string) result =
  let* agent_entry = Hashtbl.find_opt core.agents agent_name |> Option.to_result ~none:"Agent not found" in
  let* model = Hashtbl.find_opt core.models agent_entry.model_id
               |> Option.to_result ~none:"Model not found" in
  let* tool_schemes = gen_tool_schemes core agent_entry.allowd_tools in
  let* chat_request = gen_chat_request model tool_schemes history in
  let level = Classified.get_level chat_request in
  let* request = Classified.get_payload model chat_request in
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
  Classified.map (fun (r: Chat.Response.t) ->
      match r.choices with
      | [] -> None
      | choice::_ -> Some (choice.message)
    ) response |> Classified.sequence_option

let gen_public_payload (payload: 'a) : 'a Classified.t =
  { Classified.level = Classified.Public; payload }

let get_agent_id (core: t) (agent_name: Agent.name) : Model.id option =
    match Hashtbl.find_opt core.agents agent_name with
    | None -> None
    | Some entry -> Some entry.model_id
