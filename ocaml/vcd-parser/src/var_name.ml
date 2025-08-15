open! Core

module T = struct
  type t = string list [@@deriving hash, compare, sexp]
end

include T

let to_string_hum = String.concat ~sep:","
let basename = List.last_exn

module Map = Map.Make (T)
module Set = Set.Make (T)
module Hashtbl = Hashtbl.Make (T)
