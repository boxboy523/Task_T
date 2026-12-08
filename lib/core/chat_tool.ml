type t = {
  name: Tool.name;
  description: string;
  agent: Agent.name;
  system_prompt: string;
}

let of_json json =
  let open Yojson.Safe.Util in
  let field key = json |> member key |> to_string in
  let name = field "name" in
  let valid_char = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' -> true
    | _ -> false
  in
  if name = "" || String.length name > 64 || not (String.for_all valid_char name) then
    Error "Invalid chat tool name"
  else Ok { name; description = field "description"; agent = field "agent";
            system_prompt = field "system_prompt" }

let schema tool =
  `Assoc ["type", `String "function"; "function", `Assoc [
    "name", `String tool.name;
    "description", `String tool.description;
    "parameters", `Assoc [
      "type", `String "object";
      "properties", `Assoc ["input", `Assoc ["type", `String "string"]];
      "required", `List [`String "input"];
      "additionalProperties", `Bool false;
    ];
  ]]

let decode_input = function
  | `Assoc ["input", `String input] -> Ok input
  | _ -> Error "Expected one string field: input"
