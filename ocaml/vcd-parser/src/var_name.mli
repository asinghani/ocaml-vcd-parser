open! Core

type t = string list [@@deriving hash, compare, sexp]

val to_string_hum : t -> string
val basename : t -> string

module Map : Map.S with type Key.t := t
module Hashtbl : Hashtbl.S with type key := t
