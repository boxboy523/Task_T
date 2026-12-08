let ( let* ) = Result.bind

type pending_tool_call = {
    agent_name: Agent.name;
    call: Chat.Msg.tool_call Classified.t;
  }

let extract_tool_calls (core: Registry.t) (agent : Agent.name) (msg_cls: Chat.Msg.t Classified.t)
    : (pending_tool_call list, string) result =
  let* agent_entry = Hashtbl.find_opt core.agents agent |> Option.to_result ~none:"Agent not found" in
  let* model = Hashtbl.find_opt core.models agent_entry.model_id
               |> Option.to_result ~none:"Model not found" in
  let* msg = Classified.get_payload model msg_cls in
  match msg with
  | Chat.Msg.Assistant { tool_calls; _ } ->
     let* () =
    List.fold_left (fun acc (tool_call: Chat.Msg.tool_call) ->
            let* () = acc in
            if List.mem tool_call.name agent_entry.allowed_tools then Ok ()
            else Error ("Tool not allowed for agent: " ^ tool_call.name)
        ) (Ok ()) tool_calls in
     let level = Classified.get_level msg_cls in
     Ok (List.map (fun call ->
         { agent_name = agent; call = Classified.gen_payload level call }) tool_calls)
  | _ -> Error "Message is not from assistant"

let run_tool_call (core : Registry.t) ?run_agent (pending : pending_tool_call)
    : ((Chat.Msg.t Classified.t, string) Lwt_result.t, string) result =
  let* agent = Hashtbl.find_opt core.agents pending.agent_name
               |> Option.to_result ~none:"Agent not found" in
  let* call = Classified.unwrap_public pending.call
              |> Option.to_result ~none:"Only public tool calls are supported" in
  if not (List.mem call.name agent.allowed_tools) then
    Error ("Tool not allowed for agent: " ^ call.name)
  else
    let* args =
      try Ok (Yojson.Safe.from_string call.args)
      with Yojson.Json_error msg -> Error ("Invalid tool arguments: " ^ msg)
    in
    let* model = Hashtbl.find_opt core.models agent.model_id
                 |> Option.to_result ~none:"Model not found" in
    let make_result level result =
      let content = Yojson.Safe.to_string result in
      Classified.gen_payload level (Chat.Msg.Tool { id = call.id; content })
    in
    let call_level = Classified.get_level pending.call in
    match Hashtbl.find_opt core.chat_tools call.name with
    | Some tool ->
        let* run_agent = Option.to_result ~none:"Chat tool execution is unavailable" run_agent in
        let* input = Chat_tool.decode_input args in
        let history = [Classified.gen_payload Classified.Public (Chat.Msg.System tool.system_prompt);
                       Classified.gen_payload call_level (Chat.Msg.User input)] in
        Ok (Lwt.bind (run_agent tool.agent history) (function
            | Error _ -> Lwt_result.fail "Chat tool agent failed"
            | Ok history ->
                Lwt_result.lift (
                  let* final = List.nth_opt (List.rev history) 0
                               |> Option.to_result ~none:"Chat tool produced no response" in
                  let* response = Classified.get_payload model final in
                  match response with
                  | Chat.Msg.Assistant { content = Some output; tool_calls = []; _ }
                    when String.trim output <> "" ->
                      let level = Classified.join_levels call_level (Classified.get_level final) in
                      Ok (make_result level (`Assoc ["output", `String output]))
                  | _ -> Error "Chat tool produced no final text response")))
    | None ->
        let* tool = Hashtbl.find_opt core.tools call.name
                    |> Option.to_result ~none:("Tool not found: " ^ call.name) in
        let* result_level = tool.result_level agent args in
        let level = Classified.join_levels call_level result_level in
        let* () = Classified.get_payload model (Classified.gen_payload level ()) in
        let open Lwt_result.Syntax in
        Ok (
          let* task = Lwt_result.lift (tool.apply agent args) in
          let* result = task in
          Lwt_result.return (make_result level result))
