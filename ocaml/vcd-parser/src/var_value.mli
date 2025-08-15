open! Core
open! Hardcaml

type t [@@deriving sexp]

val width : t -> int
val to_int_exn : t -> int
val to_bits : t -> Bits.t
val to_four_state_vector : t -> Logic.Four_state_vector.t
val of_string_exn : string -> t
val x : width:int -> t
