let decode_args = function
  | `Assoc ["path", `String path] -> Ok path
  | _ -> Error "Expected a workspace-relative file path without . or .. components"

let tool ~read : (string, string) Tool.t =
  { name = "read_file";
    description = "Read a UTF-8 text file inside this agent's workspace.";
    parameters = `Assoc [
      "type", `String "object";
      "properties", `Assoc ["path", `Assoc ["type", `String "string"]];
      "required", `List [`String "path"];
      "additionalProperties", `Bool false;
    ];
    decode_args;
    required_permissions = (fun path -> [Tool.Read, path]);
    func = read;
    encode_result = (fun content -> `String content);
  }
