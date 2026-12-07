type name = string

type permission = Read | Write | Execute

type ('i, 'o) t = {
  name: name;
  description: string;
  parameters: Yojson.Safe.t;
  decode_args: Yojson.Safe.t -> ('i, string) result;
  required_permissions: 'i -> (permission * string) list;
  func: 'i -> ('o, string) Lwt_result.t;
  encode_result: 'o -> Yojson.Safe.t;
  }

let desc (tool: ('i, 'o) t) : Yojson.Safe.t =
  `Assoc [
      ("type", `String "function");
        ("function",
         `Assoc [
             ("name", `String tool.name);
             ("description", `String tool.description);
             ("parameters", tool.parameters);
      ]);
    ]

let (let*) = Result.bind

let apply (tool: ('i, 'o) t) (input: Yojson.Safe.t) : ((Yojson.Safe.t, string) Lwt_result.t, string) result =
  let* args = tool.decode_args input in
  let next_state_task = tool.func args in
  Ok (Lwt_result.map tool.encode_result next_state_task)
