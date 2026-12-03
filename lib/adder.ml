type agent = ((int * int), int option) Agent.t

let gen_agent () : agent =
  Agent.create (Agent.Bulitin) (
      fun _s (a, b) ->
      Task.create (fun () -> Ok (Some (a + b)))
    ) None

let tool : ((int * int), int option) Tool.t =
  {
    name = "adder";
    description = "Add two integers and return their sum.";
    parameters =
      `Assoc [
        ("type", `String "object");
        ("properties", `Assoc [
          ("a", `Assoc [("type", `String "integer")]);
          ("b", `Assoc [("type", `String "integer")]);
        ]);
        ("required", `List [`String "a"; `String "b"]);
        ("additionalProperties", `Bool false);
      ];
    decode_args = (function
      | `Assoc [("a", `Int a); ("b", `Int b)]
      | `Assoc [("b", `Int b); ("a", `Int a)] -> Ok (a, b)
      | _ -> Error "Expected exactly two integer fields: a and b.");
    func = (fun i ->
      let agent = gen_agent () in
      Task.map (fun agent_result ->
          Result.map (fun agent ->
              Agent.state agent) agent_result
        )
        (Agent.apply agent i)
    );
    encode_result = (function
      | Some sum -> `Int sum
      | None -> `Null);
  }
