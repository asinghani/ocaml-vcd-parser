open! Core
open! Hardcaml

type t = Logic.Four_state_vector.t [@@deriving sexp]

let width t = Logic.Four_state_vector.width t

let to_bits t =
  (t :> Logic.Four_state.t list)
  |> List.map ~f:(function
    | L1 -> 1
    | L0 | X | Z -> 0)
  |> Bits.of_bit_list
;;

let to_int_exn t = to_bits t |> Bits.to_unsigned_int
let to_four_state_vector t = t
let of_string_exn s = s |> String.to_list |> List.map ~f:Logic.Four_state.of_char_exn
let x ~width = of_string_exn (String.init width ~f:(fun _ -> 'x'))
