type agent_entry = {
    model_id: Model.id;
    allowed_tools: Tool.name list;
    working_directory: string option;
    readable_paths: (string * Classified.level) list;
    writable_directory: string option;
    executable_directory: string option;
    listing_directory: string option;
  }

type tool_entry = {
    schema: Yojson.Safe.t;
    result_level: agent_entry -> Yojson.Safe.t -> (Classified.level, string) result;
    apply: agent_entry -> Yojson.Safe.t -> ((Yojson.Safe.t, string) Lwt_result.t, string) result;
  }

type transport = Model.id -> Model.connection -> string -> (string, string) Lwt_result.t

type t = {
    models: (Model.id, Model.t) Hashtbl.t;
    tools: (Tool.name, tool_entry) Hashtbl.t;
    chat_tools: (Tool.name, Chat_tool.t) Hashtbl.t;
    agents: (Agent.name, agent_entry) Hashtbl.t;
    transport: transport option;
  }

let ( let* ) = Result.bind

let read_file_tool root =
  let io = Read_write.for_workspace root in
  Read_file.tool ~read:io.read

let write_file_tool ?writable_directory root =
  let io = Read_write.for_workspace ?writable_directory root in
  Write_file.tool ~write:io.write

let parse_readable_paths json =
  let rec collect paths = function
    | [] -> Ok paths
    | (path, _) :: _ when not (Read_write.relative_path path) ->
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

let from_json ?transport (json: Yojson.Safe.t) : (t, string) result =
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
    let chat_tools = Hashtbl.create 0 in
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
          { schema = Tool.desc (read_file_tool "");
            result_level = (fun agent args ->
              let* path = Read_file.decode_args args in
              if not (Read_write.relative_path path) then
                Error "Expected a workspace-relative file path without . or .. components"
              else
                List.assoc_opt path agent.readable_paths
                |> Option.to_result ~none:"File is not in the agent's readable_paths");
            apply = (fun agent args ->
              match agent.working_directory with
              | None -> Error "read_file requires an agent working_directory"
              | Some root -> Tool.apply (read_file_tool root) args) }
      | "write_file" -> register "tool" tools name
          { schema = Tool.desc (write_file_tool "");
            result_level = (fun _ _ -> Ok Classified.Public);
            apply = (fun agent args ->
              match agent.working_directory, agent.writable_directory with
              | Some root, Some dir -> Tool.apply (write_file_tool ~writable_directory:dir root) args
              | _ -> Error "write_file requires a working_directory and a writable_directory") }
      | "ls" -> register "tool" tools name
          { schema = Tool.desc (Ls_tool.tool ~list:(fun _ -> Lwt_result.fail "Missing configuration"));
            result_level = (fun _ _ -> Ok Classified.Public);
            apply = (fun agent args ->
              match agent.working_directory, agent.listing_directory with
              | Some root, Some directory ->
                  Tool.apply (Ls_tool.tool ~list:(Ls_exec.list ~root ~directory)) args
              | _ -> Error "ls requires a working_directory and a listing_directory") }
      | "python_version" ->
          let tool = Python_tool.version ~run:Python_exec.version in
          register "tool" tools name
            { schema = Tool.desc tool; result_level = (fun _ _ -> Ok Classified.Public);
              apply = (fun _ -> Tool.apply tool) }
      | "python_run" ->
          register "tool" tools name
            { schema = Tool.desc (Python_tool.script ~run:(fun _ -> Lwt_result.fail "Missing configuration"));
              result_level = (fun agent args ->
                let* path = Python_tool.decode_path args in
                Ok (Option.value ~default:Classified.Private (List.assoc_opt path agent.readable_paths)));
              apply = (fun agent args ->
                match agent.working_directory, agent.executable_directory with
                | Some root, Some directory ->
                    Tool.apply (Python_tool.script ~run:(Python_exec.script ~root ~directory)) args
                | _ -> Error "python_run requires a working_directory and an executable_directory") }
      | "python_test" ->
          register "tool" tools name
            { schema = Tool.desc (Python_tool.test ~directory:"" ~run:(fun () -> Lwt_result.fail "Missing configuration"));
              result_level = (fun _ _ -> Ok Classified.Public);
              apply = (fun agent args ->
                match agent.working_directory, agent.executable_directory with
                | Some root, Some directory ->
                    let tool = Python_tool.test ~directory:(Python_exec.test_directory directory)
                        ~run:(Python_exec.test ~root ~directory) in
                    Tool.apply tool args
                | _ -> Error "python_test requires a working_directory and an executable_directory") }
      | _ -> Error ("Unknown built-in tool: " ^ name)
    ) (optional_list "tools" json) in
    let* () = load (fun entry ->
      let* tool = Chat_tool.of_json entry in
      if Hashtbl.mem tools tool.name then Error ("Duplicate tool: " ^ tool.name)
      else register "chat tool" chat_tools tool.name tool
    ) (optional_list "chat_tools" json) in
    let* () = load (fun entry ->
      let name = entry |> member "name" |> to_string in
      let model_id = entry |> member "model_id" |> to_string in
      let allowed_tools = optional_list "allowed_tools" entry |> List.map to_string in
      let working_directory = entry |> member "working_directory" |> to_option to_string in
      let* readable_paths = parse_readable_paths (member "readable_paths" entry) in
      let writable_directory = entry |> member "writable_directory" |> to_option to_string in
      let executable_directory = entry |> member "executable_directory" |> to_option to_string in
      let listing_directory = entry |> member "listing_directory" |> to_option to_string in
      let uses_python_code = List.mem "python_run" allowed_tools || List.mem "python_test" allowed_tools in
      if not (Hashtbl.mem models model_id) then
        Error ("Agent " ^ name ^ " references unknown model: " ^ model_id)
      else
        match List.find_opt (fun tool -> not (Hashtbl.mem tools tool || Hashtbl.mem chat_tools tool)) allowed_tools with
        | Some tool -> Error ("Agent " ^ name ^ " references unregistered tool: " ^ tool)
        | None ->
            let* () = match working_directory with
              | Some root when Filename.is_relative root || String.contains root '\000' ->
                  Error ("Agent " ^ name ^ " requires an absolute working_directory")
              | None when List.mem "read_file" allowed_tools || List.mem "write_file" allowed_tools
                          || List.mem "ls" allowed_tools || uses_python_code ->
                  Error ("Agent " ^ name ^ " needs working_directory for path-based tools")
              | _ -> Ok ()
            in
            let* () = match writable_directory with
              | Some dir when not (Read_write.relative_path dir) ->
                  Error ("Agent " ^ name ^ " requires a workspace-relative writable_directory")
              | None when List.mem "write_file" allowed_tools ->
                  Error ("Agent " ^ name ^ " needs writable_directory for write_file")
              | _ -> Ok ()
            in
            let* () = match executable_directory with
              | Some dir when not (Read_write.relative_path dir) ->
                  Error ("Agent " ^ name ^ " requires a workspace-relative executable_directory")
              | Some dir when Option.fold ~none:false ~some:(Python_exec.overlap dir) writable_directory ->
                  Error ("Agent " ^ name ^ " cannot have overlapping writable and executable directories")
              | None when uses_python_code ->
                  Error ("Agent " ^ name ^ " needs executable_directory for Python code tools")
              | _ -> Ok ()
            in
            let* () = match listing_directory with
              | Some dir when not (Read_write.relative_path dir) ->
                  Error ("Agent " ^ name ^ " requires a workspace-relative listing_directory")
              | None when List.mem "ls" allowed_tools ->
                  Error ("Agent " ^ name ^ " needs listing_directory for ls")
              | _ -> Ok ()
            in
            register "agent" agents name
              { model_id; allowed_tools; working_directory; readable_paths; writable_directory;
                executable_directory; listing_directory }
    ) (optional_list "agents" json) in
    let* () = Hashtbl.fold (fun name (tool: Chat_tool.t) checked ->
        let* () = checked in
        match Hashtbl.find_opt agents tool.agent with
        | None -> Error ("Chat tool " ^ name ^ " references an unknown agent: " ^ tool.agent)
        | Some agent when List.exists (Hashtbl.mem chat_tools) agent.allowed_tools ->
            Error ("Chat tool " ^ name ^ " targets an agent allowed to call chat tools")
        | Some _ -> Ok ()) chat_tools (Ok ()) in
    Ok { models; tools; chat_tools; agents; transport }
  with Type_error (message, _) -> Error ("Invalid core config: " ^ message)

let gen_tool_schemes (core: t) (tool_names: Tool.name list) : (Yojson.Safe.t list, string) result =
  let rec aux acc = function
    | [] -> Ok (List.rev acc)
    | name::rest ->
      let schema = match Hashtbl.find_opt core.tools name with
        | Some tool -> Some tool.schema
        | None -> Option.map Chat_tool.schema (Hashtbl.find_opt core.chat_tools name)
      in
      match schema with
      | None -> Error ("Tool not found: " ^ name)
      | Some schema -> aux (schema :: acc) rest
  in
  aux [] tool_names

let get_agent_id (core: t) (agent_name: Agent.name) : Model.id option =
    match Hashtbl.find_opt core.agents agent_name with
    | None -> None
    | Some entry -> Some entry.model_id
