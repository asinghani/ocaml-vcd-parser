open! Core

type t

val open_file : ?debug:bool -> string -> t
val get_metadata : t -> Metadata.t
val get_var_list : t -> Var.t list
val get_value_at_current_time_exn : t -> string -> Var_value.t
val get_current_time : t -> int
(* val advance_timestep : t -> [ `Eof | `Timestep of Var_value.t String.Map.t ] *)
