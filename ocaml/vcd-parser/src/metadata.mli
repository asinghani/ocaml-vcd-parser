(** All of the metadata fields fields (except the signals) found in a VCD *)
open! Core

type t =
  { date : string option
  ; version : string option
  ; timescale : string option
  ; comments : string list
  }
[@@deriving sexp]

val empty : unit -> t
