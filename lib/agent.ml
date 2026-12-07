type name = string

type source =
  | Model of Model.id
  | Bulitin

type ('i, 's) t = {
    step: 's -> 'i -> ('s, string) Lwt_result.t;
    state: 's;
    source: source [@warning "-69"];
  }

let create src f s =
  { step = f; state = s; source = src; }

let apply agent input =
  let next_state_task = agent.step agent.state input in
  Lwt.map (fun state_result ->
      Result.map (fun new_state -> { agent with state = new_state }) state_result
    ) next_state_task

let state agent = agent.state

let apply_multi_step agent inputs =
  let open Lwt_result.Syntax in
  let rec aux agent inputs =
    match inputs with
    | [] -> Lwt_result.return agent
    | input :: rest ->
       let* next_state = apply agent input in
       aux next_state rest
  in
  aux agent inputs
