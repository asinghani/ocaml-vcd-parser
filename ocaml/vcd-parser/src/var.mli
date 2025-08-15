open! Core

type t =
  { name : Var_name.t
  ; identifier : string
  ; width : int
  ; signal_type : string
  }
[@@deriving sexp]

val get_basename : t -> string
val get_full_name_hum : t -> string
val parse_vcd_definition : prefix:string list -> string -> t
