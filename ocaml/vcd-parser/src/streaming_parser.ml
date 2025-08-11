open! Core

type t =
  { parser : Raw_parser.t
  ; mutable metadata : Metadata.t
  ; vars : Var.t list String.Map.t
  ; last_values : Var_value.t Hashtbl.M(String).t
  ; mutable current_time : int
  }

let 

let open_file ?debug filename = 
  let parser = Raw_parser.open_file ?debug filename in
  {
  }


let get_metadata { metadata; _ } = metadata
let get_var_list { vars; _ } = Map.to_alist vars |> List.map ~f:Tuple2.get2 |> List.concat

let get_value_at_current_time_exn { last_values; _ } var_name =
  Hashtbl.find_exn last_values var_name
;;

let get_current_time { current_time; _ } = current_time
let open_file filename = ()

(*
   val open_file : string -> t Or_error.t
val advance_timestep : t -> [ `Eof | `Timestep of Var_value.t String.Map.t ]
*)
