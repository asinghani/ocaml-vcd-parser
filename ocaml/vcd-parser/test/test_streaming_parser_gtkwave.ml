open! Core
open! Expect_test_helpers_core
open Vcd_parser

let%expect_test "test initial loading with a gtkwave decoder vcd" =
  let filename = "testdata/gtkwave_axistream.vcd" in
  [ (fun () -> Streaming_parser.open_file ~debug:true filename)
  ; (fun () -> Streaming_parser.from_string ~debug:true (In_channel.read_all filename))
  ]
  |> List.iter ~f:(fun create_fn ->
    print_s [%message "" ~_:(create_fn () : Streaming_parser.t)];
    (* Expect block inside the loop lets us assert that both versions are equivalent. *)
    [%expect
      {|
      (Debug)    1 $comment data_start 0x555556962ec0 $end
      (Debug)    2 $comment name <Vector> $end
      (Debug)    3 $timescale 1ps $end
      (Debug)    4 $comment min_time 0 $end
      (Debug)    5 $comment max_time 78500000 $end
      (Debug)    6 $comment max_seqn 6 $end
      (Debug)    7 $scope module axi_stream_tb $end
      (Debug)    8 $comment seqn 6 axi_stream_tb.tdata[31:0] $end
      (Debug)    9 $var reg 32 6 tdata[31:0] $end
      (Debug)   10 $comment seqn 5 axi_stream_tb.tkeep[3:0] $end
      (Debug)   11 $var reg 4 5 tkeep[3:0] $end
      (Debug)   12 $comment seqn 3 axi_stream_tb.tready $end
      (Debug)   13 $var reg 1 3 tready $end
      (Debug)   14 $comment seqn 2 axi_stream_tb.tuser[7:0] $end
      (Debug)   15 $var reg 8 2 tuser[7:0] $end
      (Debug)   16 $comment seqn 1 axi_stream_tb.tvalid $end
      (Debug)   17 $var reg 1 1 tvalid $end
      (Debug)   18 $comment seqn 4 axi_stream_tb.tlast $end
      (Debug)   19 $var wire 1 4 tlast $end
      (Debug)   20 $upscope $end
      (Debug)   21 $enddefinitions $end
      (Debug)   22 #0
      ((metadata (
         (date    ())
         (version ())
         (timescale (1ps))
         (comments (
           "data_start 0x555556962ec0"
           "name <Vector>"
           "min_time 0"
           "max_time 78500000"
           "max_seqn 6"
           "seqn 6 axi_stream_tb.tdata[31:0]"
           "seqn 5 axi_stream_tb.tkeep[3:0]"
           "seqn 3 axi_stream_tb.tready"
           "seqn 2 axi_stream_tb.tuser[7:0]"
           "seqn 1 axi_stream_tb.tvalid"
           "seqn 4 axi_stream_tb.tlast"))))
       (vars (
         (1 ((
           (name (axi_stream_tb tvalid))
           (identifier  1)
           (width       1)
           (signal_type reg))))
         (2 ((
           (name (axi_stream_tb tuser[7:0]))
           (identifier  2)
           (width       8)
           (signal_type reg))))
         (3 ((
           (name (axi_stream_tb tready))
           (identifier  3)
           (width       1)
           (signal_type reg))))
         (4 ((
           (name (axi_stream_tb tlast))
           (identifier  4)
           (width       1)
           (signal_type wire))))
         (5 ((
           (name (axi_stream_tb tkeep[3:0]))
           (identifier  5)
           (width       4)
           (signal_type reg))))
         (6 ((
           (name (axi_stream_tb tdata[31:0]))
           (identifier  6)
           (width       32)
           (signal_type reg))))))
       (last_values (
         ((axi_stream_tb tdata[31:0]) xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx)
         ((axi_stream_tb tkeep[3:0]) xxxx)
         ((axi_stream_tb tlast)      x)
         ((axi_stream_tb tready)     x)
         ((axi_stream_tb tuser[7:0]) xxxxxxxx)
         ((axi_stream_tb tvalid)     x)))
       (current_time 0)
       (next_time    0))
      |}])
;;

let%expect_test "test initial loading with a gtkwave decoder vcd" =
  let filename = "testdata/gtkwave_axistream.vcd" in
  [ (fun () -> Streaming_parser.open_file ~debug:true filename)
  ; (fun () -> Streaming_parser.from_string ~debug:true (In_channel.read_all filename))
  ]
  |> List.iter ~f:(fun create_fn ->
    let parser = create_fn () in
    let rec loop () =
      match Streaming_parser.advance_timestep parser with
      | `Timestep (time, updates) ->
        print_s [%message "" (time : int) (updates : Var_value.t Var_name.Map.t)];
        print_endline "";
        loop ()
      | `Eof -> ()
    in
    loop ();
    (* Expect block inside the loop lets us assert that both versions are equivalent. *)
    [%expect
      {|
      (Debug)    1 $comment data_start 0x555556962ec0 $end
      (Debug)    2 $comment name <Vector> $end
      (Debug)    3 $timescale 1ps $end
      (Debug)    4 $comment min_time 0 $end
      (Debug)    5 $comment max_time 78500000 $end
      (Debug)    6 $comment max_seqn 6 $end
      (Debug)    7 $scope module axi_stream_tb $end
      (Debug)    8 $comment seqn 6 axi_stream_tb.tdata[31:0] $end
      (Debug)    9 $var reg 32 6 tdata[31:0] $end
      (Debug)   10 $comment seqn 5 axi_stream_tb.tkeep[3:0] $end
      (Debug)   11 $var reg 4 5 tkeep[3:0] $end
      (Debug)   12 $comment seqn 3 axi_stream_tb.tready $end
      (Debug)   13 $var reg 1 3 tready $end
      (Debug)   14 $comment seqn 2 axi_stream_tb.tuser[7:0] $end
      (Debug)   15 $var reg 8 2 tuser[7:0] $end
      (Debug)   16 $comment seqn 1 axi_stream_tb.tvalid $end
      (Debug)   17 $var reg 1 1 tvalid $end
      (Debug)   18 $comment seqn 4 axi_stream_tb.tlast $end
      (Debug)   19 $var wire 1 4 tlast $end
      (Debug)   20 $upscope $end
      (Debug)   21 $enddefinitions $end
      (Debug)   22 #0
      (Debug)   23 $dumpvars
      (Debug)   24 04
      (Debug)   25 b0 2
      (Debug)   26 b0 6
      (Debug)   27 b0 5
      (Debug)   28 13
      (Debug)   29 01
      (Debug)   30 $end
      (Debug)   31 #3500000
      ((time 0)
       (updates (
         ((axi_stream_tb tdata[31:0]) 0)
         ((axi_stream_tb tkeep[3:0])  0)
         ((axi_stream_tb tlast)       0)
         ((axi_stream_tb tready)      1)
         ((axi_stream_tb tuser[7:0])  0)
         ((axi_stream_tb tvalid)      0))))

      (Debug)   32 11
      (Debug)   33 b1101100011011000110010101001000 6
      (Debug)   34 b1111 5
      (Debug)   35 #4500000
      ((time 3500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 1101100011011000110010101001000)
         ((axi_stream_tb tkeep[3:0]) 1111)
         ((axi_stream_tb tvalid)     1))))

      (Debug)   36 b1101111010101110010000001101111 6
      (Debug)   37 #5500000
      ((time 4500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101111010101110010000001101111))))

      (Debug)   38 b100000011001000110110001110010 6
      (Debug)   39 #6500000
      ((time 5500000)
       (updates (((axi_stream_tb tdata[31:0]) 100000011001000110110001110010))))

      (Debug)   40 b1101101011011110111001001100110 6
      (Debug)   41 #7500000
      ((time 6500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101101011011110111001001100110))))

      (Debug)   42 b1001001010110000100000100100000 6
      (Debug)   43 #8500000
      ((time 7500000)
       (updates (((axi_stream_tb tdata[31:0]) 1001001010110000100000100100000))))

      (Debug)   44 b1110010011101000101001100100000 6
      (Debug)   45 #9500000
      ((time 8500000)
       (updates (((axi_stream_tb tdata[31:0]) 1110010011101000101001100100000))))

      (Debug)   46 b100001011011010110000101100101 6
      (Debug)   47 14
      (Debug)   48 b1 2
      (Debug)   49 #10500000
      ((time 9500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 100001011011010110000101100101)
         ((axi_stream_tb tlast)      1)
         ((axi_stream_tb tuser[7:0]) 1))))

      (Debug)   50 b0 2
      (Debug)   51 04
      (Debug)   52 01
      (Debug)   53 b0 6
      (Debug)   54 b0 5
      (Debug)   55 #14500000
      ((time 10500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 0)
         ((axi_stream_tb tkeep[3:0])  0)
         ((axi_stream_tb tlast)       0)
         ((axi_stream_tb tuser[7:0])  0)
         ((axi_stream_tb tvalid)      0))))

      (Debug)   56 b1111 5
      (Debug)   57 11
      (Debug)   58 b1110011011010010110100001010100 6
      (Debug)   59 #15500000
      ((time 14500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 1110011011010010110100001010100)
         ((axi_stream_tb tkeep[3:0]) 1111)
         ((axi_stream_tb tvalid)     1))))

      (Debug)   60 b100000011100110110100100100000 6
      (Debug)   61 #16500000
      ((time 15500000)
       (updates (((axi_stream_tb tdata[31:0]) 100000011100110110100100100000))))

      (Debug)   62 b1101011011000110110000101110000 6
      (Debug)   63 03
      (Debug)   64 #18500000
      ((time 16500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 1101011011000110110000101110000)
         ((axi_stream_tb tready) 0))))

      (Debug)   65 13
      (Debug)   66 #19500000
      ((time 18500000) (updates (((axi_stream_tb tready) 1))))

      (Debug)   67 b1101110001000000111010001100101 6
      (Debug)   68 #20500000
      ((time 19500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101110001000000111010001100101))))

      (Debug)   69 b1100101011000100110110101110101 6
      (Debug)   70 #21500000
      ((time 20500000)
       (updates (((axi_stream_tb tdata[31:0]) 1100101011000100110110101110101))))

      (Debug)   71 b1110111011101000010000001110010 6
      (Debug)   72 03
      (Debug)   73 #22500000
      ((time 21500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 1110111011101000010000001110010)
         ((axi_stream_tb tready) 0))))

      (Debug)   74 13
      (Debug)   75 #23500000
      ((time 22500000) (updates (((axi_stream_tb tready) 1))))

      (Debug)   76 b1101001011101110010000001101111 6
      (Debug)   77 #24500000
      ((time 23500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101001011101110010000001101111))))

      (Debug)   78 b1101101001000000110100001110100 6
      (Debug)   79 #25500000
      ((time 24500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101101001000000110100001110100))))

      (Debug)   80 b100000011001010111001001101111 6
      (Debug)   81 #26500000
      ((time 25500000)
       (updates (((axi_stream_tb tdata[31:0]) 100000011001010111001001101111))))

      (Debug)   82 b1100001011101000110000101100100 6
      (Debug)   83 b1 2
      (Debug)   84 14
      (Debug)   85 #27500000
      ((time 26500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 1100001011101000110000101100100)
         ((axi_stream_tb tlast)      1)
         ((axi_stream_tb tuser[7:0]) 1))))

      (Debug)   86 04
      (Debug)   87 b0 2
      (Debug)   88 b0 5
      (Debug)   89 b0 6
      (Debug)   90 03
      (Debug)   91 01
      (Debug)   92 #29500000
      ((time 27500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 0)
         ((axi_stream_tb tkeep[3:0])  0)
         ((axi_stream_tb tlast)       0)
         ((axi_stream_tb tready)      0)
         ((axi_stream_tb tuser[7:0])  0)
         ((axi_stream_tb tvalid)      0))))

      (Debug)   93 13
      (Debug)   94 #31500000
      ((time 29500000) (updates (((axi_stream_tb tready) 1))))

      (Debug)   95 b1111 5
      (Debug)   96 11
      (Debug)   97 b1110010011010010110100001010100 6
      (Debug)   98 #32500000
      ((time 31500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 1110010011010010110100001010100)
         ((axi_stream_tb tkeep[3:0]) 1111)
         ((axi_stream_tb tvalid)     1))))

      (Debug)   99 b1100001011100000010000001100100 6
      (Debug)  100 #33500000
      ((time 32500000)
       (updates (((axi_stream_tb tdata[31:0]) 1100001011100000010000001100100))))

      (Debug)  101 b1110100011001010110101101100011 6
      (Debug)  102 #34500000
      ((time 33500000)
       (updates (((axi_stream_tb tdata[31:0]) 1110100011001010110101101100011))))

      (Debug)  103 b1101110011011110110001100100000 6
      (Debug)  104 03
      (Debug)  105 #36500000
      ((time 34500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 1101110011011110110001100100000)
         ((axi_stream_tb tready) 0))))

      (Debug)  106 13
      (Debug)  107 #37500000
      ((time 36500000) (updates (((axi_stream_tb tready) 1))))

      (Debug)  108 b1101110011010010110000101110100 6
      (Debug)  109 #38500000
      ((time 37500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101110011010010110000101110100))))

      (Debug)  110 b1110110011001010010000001110011 6
      (Debug)  111 #39500000
      ((time 38500000)
       (updates (((axi_stream_tb tdata[31:0]) 1110110011001010010000001110011))))

      (Debug)  112 b1101100001000000110111001100101 6
      (Debug)  113 #40500000
      ((time 39500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101100001000000110111001100101))))

      (Debug)  114 b1100101011001110110111001101111 6
      (Debug)  115 #41500000
      ((time 40500000)
       (updates (((axi_stream_tb tdata[31:0]) 1100101011001110110111001101111))))

      (Debug)  116 b1110100011100110010000001110010 6
      (Debug)  117 03
      (Debug)  118 #42500000
      ((time 41500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 1110100011100110010000001110010)
         ((axi_stream_tb tready) 0))))

      (Debug)  119 13
      (Debug)  120 #43500000
      ((time 42500000) (updates (((axi_stream_tb tready) 1))))

      (Debug)  121 b1100111011011100110100101110010 6
      (Debug)  122 #44500000
      ((time 43500000)
       (updates (((axi_stream_tb tdata[31:0]) 1100111011011100110100101110010))))

      (Debug)  123 b1110100011000010110010000100000 6
      (Debug)  124 #45500000
      ((time 44500000)
       (updates (((axi_stream_tb tdata[31:0]) 1110100011000010110010000100000))))

      (Debug)  125 b1101111011001100010000001100001 6
      (Debug)  126 #46500000
      ((time 45500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101111011001100010000001100001))))

      (Debug)  127 b1100101011101000010000001110010 6
      (Debug)  128 #47500000
      ((time 46500000)
       (updates (((axi_stream_tb tdata[31:0]) 1100101011101000010000001110010))))

      (Debug)  129 b1101110011010010111010001110011 6
      (Debug)  130 #48500000
      ((time 47500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101110011010010111010001110011))))

      (Debug)  131 b1100111 6
      (Debug)  132 03
      (Debug)  133 14
      (Debug)  134 b1 2
      (Debug)  135 b1 5
      (Debug)  136 #49500000
      ((time 48500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 1100111)
         ((axi_stream_tb tkeep[3:0])  1)
         ((axi_stream_tb tlast)       1)
         ((axi_stream_tb tready)      0)
         ((axi_stream_tb tuser[7:0])  1))))

      (Debug)  137 13
      (Debug)  138 #50500000
      ((time 49500000) (updates (((axi_stream_tb tready) 1))))

      (Debug)  139 b0 5
      (Debug)  140 b0 6
      (Debug)  141 04
      (Debug)  142 b0 2
      (Debug)  143 01
      (Debug)  144 #54500000
      ((time 50500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 0)
         ((axi_stream_tb tkeep[3:0])  0)
         ((axi_stream_tb tlast)       0)
         ((axi_stream_tb tuser[7:0])  0)
         ((axi_stream_tb tvalid)      0))))

      (Debug)  145 11
      (Debug)  146 b1100001011011100110100101000110 6
      (Debug)  147 03
      (Debug)  148 b1111 5
      (Debug)  149 #55500000
      ((time 54500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 1100001011011100110100101000110)
         ((axi_stream_tb tkeep[3:0]) 1111)
         ((axi_stream_tb tready)     0)
         ((axi_stream_tb tvalid)     1))))

      (Debug)  150 13
      (Debug)  151 #56500000
      ((time 55500000) (updates (((axi_stream_tb tready) 1))))

      (Debug)  152 b1100101011101000010000001101100 6
      (Debug)  153 #57500000
      ((time 56500000)
       (updates (((axi_stream_tb tdata[31:0]) 1100101011101000010000001101100))))

      (Debug)  154 b1110000001000000111010001110011 6
      (Debug)  155 #58500000
      ((time 57500000)
       (updates (((axi_stream_tb tdata[31:0]) 1110000001000000111010001110011))))

      (Debug)  156 b1100101011010110110001101100001 6
      (Debug)  157 #59500000
      ((time 58500000)
       (updates (((axi_stream_tb tdata[31:0]) 1100101011010110110001101100001))))

      (Debug)  158 b1101001011101110010000001110100 6
      (Debug)  159 #60500000
      ((time 59500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101001011101110010000001110100))))

      (Debug)  160 b1110011001000000110100001110100 6
      (Debug)  161 #61500000
      ((time 60500000)
       (updates (((axi_stream_tb tdata[31:0]) 1110011001000000110100001110100))))

      (Debug)  162 b1101001011001100110011001110101 6
      (Debug)  163 #62500000
      ((time 61500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101001011001100110011001110101))))

      (Debug)  164 b1101110011001010110100101100011 6
      (Debug)  165 #63500000
      ((time 62500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101110011001010110100101100011))))

      (Debug)  166 b1100101011011000010000001110100 6
      (Debug)  167 03
      (Debug)  168 #65500000
      ((time 63500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 1100101011011000010000001110100)
         ((axi_stream_tb tready) 0))))

      (Debug)  169 13
      (Debug)  170 #66500000
      ((time 65500000) (updates (((axi_stream_tb tready) 1))))

      (Debug)  171 b1101000011101000110011101101110 6
      (Debug)  172 #67500000
      ((time 66500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101000011101000110011101101110))))

      (Debug)  173 b1110010011011110110011000100000 6
      (Debug)  174 #68500000
      ((time 67500000)
       (updates (((axi_stream_tb tdata[31:0]) 1110010011011110110011000100000))))

      (Debug)  175 b1101100011101010110110100100000 6
      (Debug)  176 #69500000
      ((time 68500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101100011101010110110100100000))))

      (Debug)  177 b1101100011100000110100101110100 6
      (Debug)  178 #70500000
      ((time 69500000)
       (updates (((axi_stream_tb tdata[31:0]) 1101100011100000110100101110100))))

      (Debug)  179 b1100101011000100010000001100101 6
      (Debug)  180 03
      (Debug)  181 #71500000
      ((time 70500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 1100101011000100010000001100101)
         ((axi_stream_tb tready) 0))))

      (Debug)  182 13
      (Debug)  183 #72500000
      ((time 71500000) (updates (((axi_stream_tb tready) 1))))

      (Debug)  184 b11100110111010001100001 6
      (Debug)  185 b111 5
      (Debug)  186 b1 2
      (Debug)  187 14
      (Debug)  188 #73500000
      ((time 72500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 11100110111010001100001)
         ((axi_stream_tb tkeep[3:0])  111)
         ((axi_stream_tb tlast)       1)
         ((axi_stream_tb tuser[7:0])  1))))

      (Debug)  189 04
      (Debug)  190 b0 6
      (Debug)  191 01
      (Debug)  192 b0 2
      (Debug)  193 b0 5
      (Debug)  194 #78500000
      ((time 73500000)
       (updates (
         ((axi_stream_tb tdata[31:0]) 0)
         ((axi_stream_tb tkeep[3:0])  0)
         ((axi_stream_tb tlast)       0)
         ((axi_stream_tb tuser[7:0])  0)
         ((axi_stream_tb tvalid)      0))))

      (Debug)  195 $comment data_end 0x555556962ec0 $end
      (Debug) EOF
      |}])
;;
