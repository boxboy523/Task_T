type tool_call = {
    id: string;
    name: string;
    args: string;
    thought_signature: string option;
  }

type t = System of string
       | User of string
       | Assistant of {
           content: string option;
           tool_calls: tool_call list;
           thought_signature: string option;
         }
       | Tool of {
           id: string;
           content: string;
         }

let role_to_str = function
  | System _ -> "system"
  | User _ -> "user"
  | Assistant _ -> "assistant"
  | Tool _ -> "tool"

(* Gemini uses this optional extension in its OpenAI-compatible responses. *)
let thought_signature_of_json (json: Yojson.Safe.t) =
  let member key = function
    | `Assoc fields -> Option.value ~default:`Null (List.assoc_opt key fields)
    | _ -> `Null
  in
  match json |> member "extra_content" |> member "google" |> member "thought_signature" with
  | `String signature -> Some signature
  | _ -> None

let thought_signature_fields = function
  | None -> []
  | Some signature ->
      ["extra_content", `Assoc ["google", `Assoc ["thought_signature", `String signature]]]

let to_json (msg: t) : Yojson.Safe.t =
  match msg with
  | System content ->
      `Assoc [
          ("role", `String "system");
        ("content", `String content)
      ]
  | User content ->
      `Assoc [
        ("role", `String "user");
        ("content", `String content)
      ]
  | Assistant { content; tool_calls; thought_signature } ->
      let tool_calls_json = List.map (fun (tc: tool_call) ->
          `Assoc ([
              ("id", `String tc.id);
              ("type", `String "function");
              ("function",
               `Assoc [
                   ("name", `String tc.name);
                   ("arguments", `String tc.args)
              ]);
          ] @ thought_signature_fields tc.thought_signature)
        ) tool_calls in
      let content_json = match content with
        | Some c -> Some (`String c)
        | None -> None
      in
      let assoc_list = [
        ("role", `String "assistant");
        ("tool_calls", `List tool_calls_json)
      ] @ (match content_json with
           | Some c -> [("content", c)]
           | None -> [])
      in
      `Assoc (assoc_list @ thought_signature_fields thought_signature)
  | Tool { id; content } ->
      `Assoc [
        ("role", `String "tool");
        ("tool_call_id", `String id);
        ("content", `String content)
      ]

let parse_tool_call (json: Yojson.Safe.t) : (tool_call, string) result =
  let open Yojson.Safe.Util in
  try
    let id = member "id" json |> to_string in
    let () =
      match member "type" json with
      | `String "function" -> ()
      | _ -> raise (Type_error ("Expected type 'function'", json))
    in
    let name = member "function" json |> member "name" |> to_string in
    let args = member "function" json |> member "arguments" |> to_string in
    Ok { id; name; args; thought_signature = thought_signature_of_json json }
  with Type_error (msg, _) -> Error ("Tool call parsing error: " ^ msg)
