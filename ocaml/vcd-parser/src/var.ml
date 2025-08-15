open! Core

type t =
  { name : Var_name.t
  ; identifier : string
  ; width : int
  ; signal_type : string
  }
[@@deriving sexp]

let get_basename { name; _ } = Var_name.basename name
let get_full_name_hum { name; _ } = Var_name.to_string_hum name

let parse_vcd_definition ~prefix defn =
  match defn |> String.split ~on:' ' |> List.filter ~f:(Fn.non String.is_empty) with
  | signal_type :: width :: identifier :: name :: name_rest ->
    let basename = String.concat ~sep:"" (name :: name_rest) in
    { name = prefix @ [ basename ]; identifier; width = Int.of_string width; signal_type }
  | _ ->
    raise_s
      [%message "Invalid var definition in VCD" (prefix : string list) (defn : string)]
;;
