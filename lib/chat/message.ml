type tool_call = {
    id: string;
    name: string;
    arguments: string;
  }

type t = System of string
       | User of string
       | Assistant of {
           content: string option;
           tool_calls: tool_call list;
         }
       | Tool of {
           tool_call_id: string;
           content: string;
         }

let role_to_str = function
  | System _ -> "system"
  | User _ -> "user"
  | Assistant _ -> "assistant"
  | Tool _ -> "tool"
