open Taskt

let check label condition =
  if not condition then failwith label

(* 작업을 만들거나 map해도 실행되지 않고, run할 때마다 다시 실행된다. *)
let test_task () =
  let executions = ref 0 in
  let task =
    Task.create (fun () ->
      incr executions;
      21)
  in
  let doubled = Task.map (fun value -> value * 2) task in
  check "create/map must not execute the task" (!executions = 0);
  check "map must transform the result" (Task.run doubled = 42);
  check "the original task must execute once" (!executions = 1);
  check "a task can execute again" (Task.run doubled = 42);
  check "results are not cached" (!executions = 2)

let expect_ok = function
  | Ok value -> value
  | Error message -> failwith message

(* 첫 Agent의 갱신된 상태를 두 번째 Agent의 입력으로 전달한다. *)
let test_agent_workflow () =
  let events = ref [] in
  let normalize =
    Agent.create Agent.Bulitin (fun _state input ->
      Task.create (fun () ->
        events := !events @ [ "normalize" ];
        Ok (String.trim input))) ""
  in
  let measure =
    Agent.create Agent.Bulitin (fun _state input ->
      Task.create (fun () ->
        events := !events @ [ "measure" ];
        Ok (String.length input))) 0
  in
  let workflow =
    Agent.apply normalize "  hello  "
    |> Task.bind (fun result ->
      match result with
      | Error message -> Task.create (fun () -> Error message)
      | Ok updated -> Agent.apply measure (Agent.state updated))
  in
  check "building the workflow must not execute its tasks" (!events = []);
  let updated = Task.run workflow |> expect_ok in
  let result = Agent.state updated in
  check "the second agent must receive the first agent's state" (result = 5);
  check "agents must execute in order"
    (!events = [ "normalize"; "measure" ]);
  Printf.printf "Agent workflow: trim -> length = %d\n" result

let test_agent_run () =
  let executions = ref 0 in
  let accumulator =
    Agent.create Agent.Bulitin (fun state input ->
      Task.create (fun () ->
        incr executions;
        Ok (state + input))) 0
  in
  let first = Agent.run accumulator 21 |> expect_ok in
  check "Agent.run must execute the task once" (!executions = 1);
  let second = Agent.run first 21 |> expect_ok in
  check "the next run must use the updated state" (Agent.state second = 42);
  check "the first update must remain unchanged" (Agent.state first = 21);
  check "the initial agent must remain unchanged" (Agent.state accumulator = 0)

let test_adder () =
  let initial = Adder.gen_agent () in
  let first = Agent.run initial (2, 3) |> expect_ok in
  let second = Agent.run first (4, -4) |> expect_ok in
  check "adder must preserve its empty initial state"
    (Agent.state initial = None);
  check "adder must sum both inputs" (Agent.state first = Some 5);
  check "adder must ignore the previous sum and represent zero as a result"
    (Agent.state second = Some 0)

let test_adder_tool_desc () =
  match Tool.desc Adder.tool with
  | `Assoc fields ->
      check "tool description must declare a function"
        (List.assoc_opt "type" fields = Some (`String "function"));
      (match List.assoc_opt "function" fields with
       | Some (`Assoc fields) ->
           check "tool description must include the tool name"
             (List.assoc_opt "name" fields = Some (`String "adder"));
           check "tool description must include the schema under parameters"
             (List.assoc_opt "parameters" fields = Some Adder.tool.parameters)
       | _ -> failwith "tool description must include a function object")
  | _ -> failwith "tool description must be a JSON object"

let test_adder_tool_run () =
  let run fields = Tool.run Adder.tool (`Assoc fields) in
  check "adder tool must return the sum as a JSON integer"
    (run [ "a", `Int 2; "b", `Int 3 ] = Ok (`Int 5));
  check "adder tool must accept either field order and preserve zero"
    (run [ "b", `Int (-4); "a", `Int 4 ] = Ok (`Int 0));
  List.iter (fun (label, fields) ->
    check label (match run fields with Error _ -> true | Ok _ -> false))
    [ "adder tool must reject missing arguments", [ "a", `Int 2 ];
      "adder tool must reject non-integer arguments", [ "a", `String "2"; "b", `Int 3 ];
      "adder tool must reject extra arguments", [ "a", `Int 2; "b", `Int 3; "c", `Int 4 ] ]

let () =
  test_task ();
  test_agent_workflow ();
  test_agent_run ();
  test_adder ();
  test_adder_tool_desc ();
  test_adder_tool_run ();
  print_endline "All Task/Agent/Tool tests passed."
