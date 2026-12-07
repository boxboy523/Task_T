let decode_args = function
  | `Assoc ["path", `String path; "content", `String content]
  | `Assoc ["content", `String content; "path", `String path] -> Ok (path, content)
  | _ -> Error "Expected string fields path and content"

let tool ~write : (string * string, unit) Tool.t =
  { name = "write_file";
    description = "Create or replace a UTF-8 text file. Supply the full new contents.";
    parameters = `Assoc [
      "type", `String "object";
      "properties", `Assoc [
        "path", `Assoc ["type", `String "string"];
        "content", `Assoc ["type", `String "string"];
      ];
      "required", `List [`String "path"; `String "content"];
      "additionalProperties", `Bool false;
    ];
    decode_args;
    required_permissions = (fun (path, _) -> [Tool.Write, path]);
    func = (fun (path, content) -> write ~path ~content);
    encode_result = (fun () -> `Assoc ["written", `Bool true]);
  }
