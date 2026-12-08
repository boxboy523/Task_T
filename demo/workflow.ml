open Taskt

let builtin_tools = ["adder"; "read_file"; "write_file"; "ls"; "python_run"]

let prepare ~workspace ~credentials config =
  let open Yojson.Safe.Util in
  let string value = `String value in
  let invalid message = raise (Invalid_argument message) in
  let fields allowed = function
    | `Assoc entries ->
        let keys = List.map fst entries in
        if List.length (List.sort_uniq String.compare keys) <> List.length keys ||
           List.exists (fun key -> not (List.mem key allowed)) keys then
          invalid "설정에 허용되지 않거나 중복된 항목이 있어요."
    | _ -> invalid "설정은 JSON 객체여야 해요."
  in
  let required key json = member key json |> to_string in
  let optional key json = member key json |> to_option to_string in
  let array key json transform =
    let elements = member key json |> to_list in
    if List.length elements > 24 then invalid "설정 항목은 종류별로 최대 24개까지 가능해요.";
    `List (List.map transform elements)
  in
  try
    fields ["entry_agent"; "models"; "agents"; "tools"; "chat_tools"] config;
    let entry_agent = required "entry_agent" config in
    let entry_prompt = ref None in
    let auth = Hashtbl.create 4 in
    let models = array "models" config (fun json ->
        fields ["id"; "endpoint"; "model"] json;
        let id = required "id" json in
        let endpoint = match Public_endpoint.parse (required "endpoint" json) with
          | Ok endpoint -> endpoint | Error message -> invalid message in
        let model = required "model" json |> String.trim in
        if model = "" || String.length model > 256 then invalid "모델 이름을 확인하세요.";
        let key = Option.value ~default:"" (optional id credentials) in
        if not (Public_endpoint.valid_key key) then invalid "모델의 Bearer API 키를 확인하세요.";
        Hashtbl.replace auth id (endpoint, key);
        `Assoc ["id", string id; "endpoint", string endpoint.url;
                "model", string model; "location", string "cloud"]) in
    let tools = array "tools" config (fun json ->
        let tool = to_string json in
        if not (List.mem tool builtin_tools) then invalid "공유 데모에서 사용할 수 없는 도구예요.";
        json) in
    let agents = array "agents" config (fun json ->
        fields ["name"; "model_id"; "allowed_tools"; "system_prompt"; "working_directory";
                "readable_paths"; "writable_directory"; "listing_directory"; "executable_directory"] json;
        let name = required "name" json in
        if name = entry_agent then entry_prompt := Some (Option.value ~default:"" (optional "system_prompt" json));
        (match optional "working_directory" json with
         | None | Some "." -> ()
         | Some _ -> invalid "작업 디렉터리는 세션에 할당된 루트(.)만 사용할 수 있어요.");
        let directories = List.filter_map (fun key ->
            match optional key json with
            | None -> None
            | Some "files" -> Some (key, string "files")
            | Some "scripts" when key = "executable_directory" -> Some (key, string "scripts")
            | Some _ when key = "executable_directory" ->
                invalid "실행 디렉터리는 scripts 또는 files만 사용할 수 있어요."
            | Some _ -> invalid "쓰기와 목록 조회 디렉터리는 files만 사용할 수 있어요.")
            ["writable_directory"; "listing_directory"; "executable_directory"] in
        let supported = ["name", string name; "model_id", string (required "model_id" json);
                         "allowed_tools", array "allowed_tools" json (fun v -> string (to_string v));
                         "working_directory", string workspace;
                         "readable_paths", member "readable_paths" json] in
        `Assoc (supported @ directories)) in
    let chat_tools = array "chat_tools" config (fun json ->
        fields ["name"; "description"; "agent"; "system_prompt"] json;
        json) in
    match !entry_prompt with
    | None -> Error "채팅을 시작할 에이전트를 선택하세요."
    | Some prompt ->
        let prompt = if String.trim prompt = "" then "You are a helpful assistant." else prompt in
        let core_config = `Assoc ["models", models; "tools", tools; "agents", agents; "chat_tools", chat_tools] in
        let transport id _ body =
          match Hashtbl.find_opt auth id with
          | Some (endpoint, key) -> Public_endpoint.post ~key endpoint body
          | None -> Lwt_result.fail "Model credentials unavailable" in
        Result.bind (Core.from_json ~transport core_config) (fun core ->
            Convo.gen_agent core entry_agent (Convo.from_system_prompt prompt)
            |> Option.to_result ~none:"채팅을 시작할 에이전트를 찾을 수 없어요.")
  with
  | Type_error _ -> Error "설정 JSON의 형식이 올바르지 않아요."
  | Invalid_argument message -> Error message
