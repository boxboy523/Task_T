external read_beneath : string -> string -> string = "taskt_read_beneath"

let relative_path path =
  not (String.contains path '\000') &&
  List.for_all (fun part -> part <> "" && part <> "." && part <> "..")
    (String.split_on_char '/' path)

let decode_args = function
  | `Assoc ["path", `String path] when relative_path path -> Ok path
  | _ -> Error "Expected a workspace-relative file path without . or .. components"

let tool root : (string, string) Tool.t =
  { name = "read_file";
    description = "Read a UTF-8 text file inside this agent's workspace.";
    parameters = `Assoc [
      "type", `String "object";
      "properties", `Assoc ["path", `Assoc ["type", `String "string"]];
      "required", `List [`String "path"];
      "additionalProperties", `Bool false;
    ];
    decode_args;
    func = (fun path -> Task.create (fun () ->
      try
        let content = read_beneath root path in
        if String.is_valid_utf_8 content then Ok content else Error "File is not UTF-8 text"
      with Failure message -> Error message));
    encode_result = (fun content -> `String content);
  }
