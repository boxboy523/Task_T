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
  | Chat.Msg.Assistant { content = _; tool_calls } ->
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

let run_tool_call (core : Registry.t) (pending : pending_tool_call)
    : ((Chat.Msg.t Classified.t, string) Lwt_result.t, string) result =
  let* agent = Hashtbl.find_opt core.agents pending.agent_name
               |> Option.to_result ~none:"Agent not found" in
  let* call = Classified.unwrap_public pending.call
              |> Option.to_result ~none:"Only public tool calls are supported" in
  if not (List.mem call.name agent.allowed_tools) then
    Error ("Tool not allowed for agent: " ^ call.name)
  else
    let* tool = Hashtbl.find_opt core.tools call.name
                |> Option.to_result ~none:("Tool not found: " ^ call.name) in
    let* args =
      try Ok (Yojson.Safe.from_string call.args)
      with Yojson.Json_error msg -> Error ("Invalid tool arguments: " ^ msg)
    in
    let* result_level = tool.result_level agent args in
    let level = Classified.join_levels (Classified.get_level pending.call) result_level in
    let* model = Hashtbl.find_opt core.models agent.model_id
                 |> Option.to_result ~none:"Model not found" in
    let* () = Classified.get_payload model (Classified.gen_payload level ()) in
    let open Lwt_result.Syntax in
    Ok (
        let* task = Lwt_result.lift(tool.apply agent args) in
        let* result = task in
        let msg =
          Chat.Msg.Tool { id = call.id; content = Yojson.Safe.to_string result }
        in
        let msg_cls = Classified.gen_payload level msg in
        Lwt.return (Ok msg_cls)
      )
