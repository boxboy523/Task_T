let decode_args = function
  | `Assoc ["path", `String path] -> Ok path
  | _ -> Error "Expected one string field: path"

let tool ~list : (string, string) Tool.t =
  { name = "ls";
    description = "List visible names directly inside the allowed directory without reading files.";
    parameters = `Assoc ["type", `String "object";
                         "properties", `Assoc ["path", `Assoc ["type", `String "string"]];
                         "required", `List [`String "path"]; "additionalProperties", `Bool false];
    decode_args;
    required_permissions = (fun path -> [Tool.Read, path]);
    func = list;
    encode_result = (fun names -> `String names);
  }
