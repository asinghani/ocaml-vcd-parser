open! Core

type t =
  { date : string option
  ; version : string option
  ; timescale : string option
  ; comments : string list
  }
[@@deriving sexp]

let empty () = { date = None; version = None; timescale = None; comments = [] }
