type name = string

type ('i, 's) t

type source =
  | Model of Model.id
  | Bulitin

val create : source -> ('s -> 'i -> ('s, string) result Task.t) -> 's -> ('i, 's) t
val apply : ('i, 's) t -> 'i -> (('i, 's) t, string) result Task.t
val run : ('i, 's) t -> 'i -> (('i, 's) t, string) result
val state : ('i, 's) t -> 's

val apply_multi_step : ('i, 's) t -> 'i list -> (('i, 's) t, string) result Task.t
val run_multi_step : ('i, 's) t -> 'i list -> (('i, 's) t, string) result
