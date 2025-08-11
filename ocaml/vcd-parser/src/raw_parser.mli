open! Core

module Statement : sig
  type t =
    | Eof
    | Ignore
    | Enddefinitions
    | Metadata_comment of string
    | Metadata_date of string
    | Metadata_timescale of string
    | Metadata_version of string
    | Timestep of int
    | Var_definition of Var.t
    | Var_initial_values of (string * Var_value.t) list
    | Var_update of (string * Var_value.t)
  [@@deriving sexp]
end

type t

val open_file : ?debug:bool -> string -> t
val from_string : ?debug:bool -> string -> t
val read_statement : scope:string Stack.t -> t -> Statement.t
