module Classified = Classified

type t = Registry.t

let ( let* ) = Result.bind

let from_json = Registry.from_json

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

type pending_tool_call = Tool_call.pending_tool_call

let response_to_msg (response: Chat.Response.t Classified.t) : Chat.Msg.t Classified.t option =
  Classified.map (fun (r: Chat.Response.t) ->
      match r.choices with
      | [] -> None
      | choice::_ -> Some (choice.message)
    ) response |> Classified.sequence_option

let send_chat (core: t) (agent_name: Agent.name) (history: Chat.Msg.t Classified.t list)
    : (((Chat.Msg.t Classified.t * pending_tool_call list), string) result Task.t, string) result =
  let* agent_entry = Hashtbl.find_opt core.agents agent_name |> Option.to_result ~none:"Agent not found" in
  let* model = Hashtbl.find_opt core.models agent_entry.model_id
               |> Option.to_result ~none:"Model not found" in
  let* tool_schemes = Registry.gen_tool_schemes core agent_entry.allowed_tools in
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
          let response = Classified.gen_payload level response in
          let* msg = response_to_msg response |> Option.to_result ~none:"No message in response" in
          let* pending = Tool_call.extract_tool_calls core agent_name msg in
          Ok (msg, pending)))

let run_turn core agent_name history =
  let rec run_tools acc = function
    | [] -> Ok (List.rev acc)
    | call :: rest ->
        let* task = Tool_call.run_tool_call core call in
        let* result = Task.run task in
        run_tools (result :: acc) rest
  in
  let rec loop remaining history =
    let* task = send_chat core agent_name history in
    let* (message, pending) = Task.run task in
    let history = history @ [message] in
    match pending with
    | [] -> Ok history
    | _ when remaining = 0 -> Error "Tool round limit exceeded"
    | _ ->
        let* results = run_tools [] pending in
        loop (remaining - 1) (history @ results)
  in
  Task.create (fun () -> loop 4 history)

let gen_public_payload (payload: 'a) : 'a Classified.t =
  { Classified.level = Classified.Public; payload }

let get_agent_id = Registry.get_agent_id
