type name = string

type ('i, 'o) t = {
  name: name;
  description: string;
  parameters: Yojson.Safe.t;
  decode_args: Yojson.Safe.t -> ('i, string) result;
  func: 'i -> ('o, string) result Task.t;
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

let apply (tool: ('i, 'o) t) (input: Yojson.Safe.t) : ((Yojson.Safe.t, string) result Task.t, string) result =
  let* args = tool.decode_args input in
  let next_state_task = tool.func args in
  Ok (Task.map (fun state_result ->
          Result.map tool.encode_result state_result
        ) next_state_task)


let run (tool: ('i, 'o) t) (input: Yojson.Safe.t) : (Yojson.Safe.t, string) result =
  let* next_state_task = apply tool input in
  Task.run next_state_task
