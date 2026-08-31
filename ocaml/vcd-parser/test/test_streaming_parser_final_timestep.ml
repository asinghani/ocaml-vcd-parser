open! Core
open! Expect_test_helpers_core
open Vcd_parser

let minimal_vcd ~trailing_timestamp =
  let trailer = if trailing_timestamp then "\n#20\n" else "\n" in
  String.concat
    [ "$scope module top $end\n"
    ; "$var wire 1 ! sig $end\n"
    ; "$upscope $end\n"
    ; "$enddefinitions $end\n"
    ; "#0\n"
    ; "0!\n"
    ; "#10\n"
    ; "1!"
    ; trailer
    ]
;;

let print_steps parser ~n =
  let rec loop i =
    if i = n
    then ()
    else (
      match Streaming_parser.advance_timestep parser with
      | `Timestep (time, updates) ->
        print_s [%message "" (time : int) (updates : Var_value.t Var_name.Map.t)];
        loop (i + 1)
      | `Eof ->
        print_endline "Eof";
        loop (i + 1))
  in
  loop 0
;;

let%expect_test "final timestep updates are returned when EOF follows them" =
  let parser = Streaming_parser.from_string (minimal_vcd ~trailing_timestamp:false) in
  print_steps parser ~n:5;
  [%expect
    {|
    ((time 0) (updates (((top sig) 0))))
    ((time 10) (updates (((top sig) 1))))
    Eof
    Eof
    Eof
    |}]
;;

let%expect_test "intermediate timestamps still flush the previous timestep" =
  let parser = Streaming_parser.from_string (minimal_vcd ~trailing_timestamp:true) in
  print_steps parser ~n:5;
  [%expect
    {|
    ((time 0) (updates (((top sig) 0))))
    ((time 10) (updates (((top sig) 1))))
    Eof
    Eof
    Eof
    |}]
;;
