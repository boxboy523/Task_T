type level = | Public | Private | Secret
type 'a t = {
    level: level;
    payload: 'a;
  }

let ( let* ) = Result.bind

let get_payload (model: Model.t) (classified: 'a t) : ('a, string) result =
  match classified.level with
  | Public -> Ok classified.payload
  | Private -> (match model.location with
    | Model.Local -> Ok classified.payload
    | Model.Cloud -> Error "Cannot access private payload in cloud model"
    | Model.Deterministic -> Ok classified.payload)
  | Secret -> Error "Cannot access secret payload"

let join_levels (level1: level) (level2: level) : level =
  match (level1, level2) with
  | (Secret, _) | (_, Secret) -> Secret
  | (Private, _) | (_, Private) -> Private
  | (Public, Public) -> Public

let get_level (classified: 'a t) : level =
  classified.level
