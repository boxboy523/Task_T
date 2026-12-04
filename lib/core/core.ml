module Classified = Classified

type agent_entry = {
    model_id: Model.id;
    allowed_tools: Tool.name list;
  }

type tool_entry = {
    schema: Yojson.Safe.t;
    apply: (Yojson.Safe.t -> ((Yojson.Safe.t, string) result Task.t, string) result)
      [@warning "-69"];
  }

type t = {
    models: (Model.id, Model.t) Hashtbl.t;
    tools: (Tool.name, tool_entry) Hashtbl.t;
    agents: (Agent.name, agent_entry) Hashtbl.t;
  }

let ( let* ) = Result.bind

let from_json (json: Yojson.Safe.t) : (t, string) result =
  let open Yojson.Safe.Util in
  let optional_list field json =
    match member field json with
    | `Null -> []
    | value -> to_list value
  in
  let register kind table name entry =
    if Hashtbl.mem table name then Error ("Duplicate " ^ kind ^ ": " ^ name)
    else Ok (Hashtbl.add table name entry)
  in
  let rec load f = function
    | [] -> Ok ()
    | item :: rest ->
        let* () = f item in
        load f rest
  in
  try
    let models = Hashtbl.create 0 in
    let tools = Hashtbl.create 0 in
    let agents = Hashtbl.create 0 in
    let* () = load (fun entry ->
      let* model = Model.from_json entry in
      register "model" models model.id model
    ) (json |> member "models" |> to_list) in
    let* () = load (fun entry ->
      let name = to_string entry in
      let tool = Adder.tool in
      if name <> tool.name then Error ("Unknown built-in tool: " ^ name)
      else register "tool" tools name
        { schema = Tool.desc tool; apply = Tool.apply tool }
    ) (optional_list "tools" json) in
    let* () = load (fun entry ->
      let name = entry |> member "name" |> to_string in
      let model_id = entry |> member "model_id" |> to_string in
      let allowed_tools = optional_list "allowed_tools" entry |> List.map to_string in
      if not (Hashtbl.mem models model_id) then
        Error ("Agent " ^ name ^ " references unknown model: " ^ model_id)
      else
        match List.find_opt (fun tool -> not (Hashtbl.mem tools tool)) allowed_tools with
        | Some tool -> Error ("Agent " ^ name ^ " references unregistered tool: " ^ tool)
        | None -> register "agent" agents name { model_id; allowed_tools }
    ) (optional_list "agents" json) in
    Ok { models; tools; agents }
  with Type_error (message, _) -> Error ("Invalid core config: " ^ message)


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
      (history: Chat.Msg.t Classified.t list)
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


let send_chat (core: t) (agent_name: Agent.name) (history: Chat.Msg.t Classified.t list)
    : ((Chat.Response.t Classified.t, string) result Task.t, string) result =
  let* agent_entry = Hashtbl.find_opt core.agents agent_name |> Option.to_result ~none:"Agent not found" in
  let* model = Hashtbl.find_opt core.models agent_entry.model_id
               |> Option.to_result ~none:"Model not found" in
  let* tool_schemes = gen_tool_schemes core agent_entry.allowed_tools in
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

let response_to_msg (response: Chat.Response.t Classified.t) : Chat.Msg.t Classified.t option =
  Classified.map (fun (r: Chat.Response.t) ->
      match r.choices with
      | [] -> None
      | choice::_ -> Some (choice.message)
    ) response |> Classified.sequence_option

let extract_tool_calls (core: t) (agent : Agent.name) (msg_cls: Chat.Msg.t Classified.t)
    : (Chat.Msg.tool_call list Classified.t, string) result =
  let* agent_entry = Hashtbl.find_opt core.agents agent |> Option.to_result ~none:"Agent not found" in
  let* model = Hashtbl.find_opt core.models agent_entry.model_id
               |> Option.to_result ~none:"Model not found" in
  let* msg = Classified.get_payload model msg_cls in
  match msg with
  | Chat.Msg.Assistant { content = _; tool_calls } -> Ok (Classified.gen_payload (Classified.get_level msg_cls) tool_calls)
  | _ -> Error "Message is not from assistant"

let run_tool_calls (core: t) (agent_name: Agent.name) (msg_cls: Chat.Msg.t Classified.t)
    : ((Chat.Msg.t Classified.t list, string) result Task.t, string) result
  =
  let* agent_entry = Hashtbl.find_opt core.agents agent_name |> Option.to_result ~none:"Agent not found" in
  let* model = Hashtbl.find_opt core.models agent_entry.model_id
               |> Option.to_result ~none:"Model not found" in
  let* msg = Classified.get_payload model msg_cls in
  let* tool_calls =
    match msg with
    | Chat.Msg.Assistant { content = _; tool_calls } -> Ok tool_calls
    | _ -> Error "Message is not from assistant"
  in
  let* () =
    List.fold_left (fun acc (tool_call: Chat.Msg.tool_call) ->
        let* () = acc in
        if List.mem tool_call.name agent_entry.allowed_tools then Ok ()
        else Error ("Tool not allowed for agent: " ^ tool_call.name)
      ) (Ok ()) tool_calls in
  Ok(
      Task.create (fun () ->
          let rec run_calls acc (calls: Chat.Msg.tool_call list) =
            match calls with
            | [] -> Ok (List.rev acc)
            | tool_call::rest ->
               match Hashtbl.find_opt core.tools tool_call.name with
               | None -> Error ("Tool not found: " ^ tool_call.name)
               | Some tool_entry ->
                  let* arg_json =
                    try Ok (Yojson.Safe.from_string tool_call.args)
                    with Yojson.Json_error msg -> Error ("Invalid JSON args for tool " ^ tool_call.name ^ ": " ^ msg)
                  in
                  let* task = tool_entry.apply arg_json in
                  let* result_json = Task.run task in
                  let result_str = Yojson.Safe.to_string result_json in
                  let result_msg = Chat.Msg.Tool { tool_call_id = tool_call.id; content = result_str } in
                  let result = Classified.gen_payload (Classified.get_level msg_cls) result_msg in
                  run_calls (result::acc) rest
          in
          run_calls [] tool_calls)
    )

let gen_public_payload (payload: 'a) : 'a Classified.t =
  { Classified.level = Classified.Public; payload }

let get_agent_id (core: t) (agent_name: Agent.name) : Model.id option =
    match Hashtbl.find_opt core.agents agent_name with
    | None -> None
    | Some entry -> Some entry.model_id
