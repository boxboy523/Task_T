type agent_entry = {
    model_id: Model.id;
    allowed_tools: Tool.name list;
    working_directory: string option;
    readable_paths: (string * Classified.level) list;
  }

type tool_entry = {
    schema: Yojson.Safe.t;
    result_level: agent_entry -> Yojson.Safe.t -> (Classified.level, string) result;
    apply: agent_entry -> Yojson.Safe.t -> ((Yojson.Safe.t, string) result Task.t, string) result;
  }

type t = {
    models: (Model.id, Model.t) Hashtbl.t;
    tools: (Tool.name, tool_entry) Hashtbl.t;
    agents: (Agent.name, agent_entry) Hashtbl.t;
  }

let ( let* ) = Result.bind

let parse_readable_paths json =
  let rec collect paths = function
    | [] -> Ok paths
    | (path, _) :: _ when not (Read_file.relative_path path) ->
        Error ("Invalid readable path: " ^ path)
    | (path, _) :: _ when List.mem_assoc path paths ->
        Error ("Duplicate readable path: " ^ path)
    | (path, value) :: rest ->
        let* level = match value with
          | `String "public" -> Ok Classified.Public
          | `String "private" -> Ok Classified.Private
          | `String "secret" -> Ok Classified.Secret
          | _ -> Error ("Invalid classification for readable path: " ^ path)
        in
        collect ((path, level) :: paths) rest
  in
  match json with
  | `Null -> Ok []
  | `Assoc entries -> collect [] entries
  | _ -> Error "readable_paths must be an object"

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
      match name with
      | "adder" -> register "tool" tools name
          { schema = Tool.desc Adder.tool; result_level = (fun _ _ -> Ok Classified.Public);
            apply = (fun _ -> Tool.apply Adder.tool) }
      | "read_file" -> register "tool" tools name
          { schema = Tool.desc (Read_file.tool "");
            result_level = (fun agent args ->
              let* path = Read_file.decode_args args in
              List.assoc_opt path agent.readable_paths
              |> Option.to_result ~none:"File is not in the agent's readable_paths");
            apply = (fun agent args ->
              match agent.working_directory with
              | None -> Error "read_file requires an agent working_directory"
              | Some root -> Tool.apply (Read_file.tool root) args) }
      | _ -> Error ("Unknown built-in tool: " ^ name)
    ) (optional_list "tools" json) in
    let* () = load (fun entry ->
      let name = entry |> member "name" |> to_string in
      let model_id = entry |> member "model_id" |> to_string in
      let allowed_tools = optional_list "allowed_tools" entry |> List.map to_string in
      let working_directory = entry |> member "working_directory" |> to_option to_string in
      let* readable_paths = parse_readable_paths (member "readable_paths" entry) in
      if not (Hashtbl.mem models model_id) then
        Error ("Agent " ^ name ^ " references unknown model: " ^ model_id)
      else
        match List.find_opt (fun tool -> not (Hashtbl.mem tools tool)) allowed_tools with
        | Some tool -> Error ("Agent " ^ name ^ " references unregistered tool: " ^ tool)
        | None ->
            let* () = match working_directory with
              | Some root when Filename.is_relative root || String.contains root '\000' ->
                  Error ("Agent " ^ name ^ " requires an absolute working_directory")
              | None when List.mem "read_file" allowed_tools ->
                  Error ("Agent " ^ name ^ " needs working_directory for read_file")
              | _ -> Ok ()
            in
            register "agent" agents name { model_id; allowed_tools; working_directory; readable_paths }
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

let get_agent_id (core: t) (agent_name: Agent.name) : Model.id option =
    match Hashtbl.find_opt core.agents agent_name with
    | None -> None
    | Some entry -> Some entry.model_id
