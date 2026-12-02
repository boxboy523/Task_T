type source =
  | Model of Model.id
  | Bulitin

type ('i, 's) t = {
    step: 's -> 'i -> ('s, string) result Task.t;
    state: 's;
    source: source [@warning "-69"];
  }

let create src f s =
  { step = f; state = s; source = src; }

let apply agent input =
  let next_state_task = agent.step agent.state input in
  Task.map (fun state_result ->
      Result.map (fun new_state -> { agent with state = new_state }) state_result
    ) next_state_task

let run agent input = Task.run (apply agent input)

let state agent = agent.state
