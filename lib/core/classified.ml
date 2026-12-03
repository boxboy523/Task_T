type level = | Public | Private | Secret
type 'a t = {
    level: level;
    payload: 'a;
  }

let ( let* ) = Result.bind

let gen_payload (level: level) (payload: 'a) : 'a t =
  { level; payload }

let get_payload (model: Model.t) (classified: 'a t) : ('a, string) result =
  match classified.level with
  | Public -> Ok classified.payload
  | Private -> (match model.location with
    | Model.Local -> Ok classified.payload
    | Model.Cloud -> Error "Cannot access private payload in cloud model")
  | Secret -> Error "Cannot access secret payload"

let join_levels (level1: level) (level2: level) : level =
  match (level1, level2) with
  | (Secret, _) | (_, Secret) -> Secret
  | (Private, _) | (_, Private) -> Private
  | (Public, Public) -> Public

let get_level (classified: 'a t) : level =
  classified.level

let unwrap_public (classified: 'a t) : 'a option =
  match classified.level with
  | Public -> Some classified.payload
  | _ -> None

let map(f: 'a -> 'b) (classified: 'a t) : 'b t =
  { level = classified.level; payload = f classified.payload }

let sequence_option (classified: 'a option t) : 'a t option =
  match classified.payload with
  | Some value -> Some { level = classified.level; payload = value }
  | None -> None
