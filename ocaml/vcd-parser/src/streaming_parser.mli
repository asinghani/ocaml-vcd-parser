open! Core

type t [@@deriving sexp_of]

val open_file : ?debug:bool -> string -> t
val from_string : ?debug:bool -> string -> t
val get_metadata : t -> Metadata.t
val get_var_list : t -> Var.t list
val get_value_at_current_time_exn : t -> Var_name.t -> Var_value.t
val get_current_time : t -> int
val advance_timestep : t -> [ `Eof | `Timestep of int * Var_value.t Var_name.Map.t ]
