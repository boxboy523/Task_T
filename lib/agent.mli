type name = string

type ('i, 's) t

type source =
  | Model of Model.id
  | Bulitin

val create : source -> ('s -> 'i -> ('s, string) Lwt_result.t) -> 's -> ('i, 's) t
val apply : ('i, 's) t -> 'i -> (('i, 's) t, string) Lwt_result.t
val state : ('i, 's) t -> 's

val apply_multi_step : ('i, 's) t -> 'i list -> (('i, 's) t, string) Lwt_result.t
