open! Core
open Vcd_parser

let%expect_test "test with a gtkwave transaction filter process vcd" =
  let filename = "testdata/gtkwave_axistream.vcd" in
  [ Raw_parser.open_file ~debug:true filename
  ; Raw_parser.from_string ~debug:true (In_channel.read_all filename)
  ]
  |> List.iter ~f:(fun parser ->
    let scope = Stack.create () in
    let rec loop () =
      let stmt = Raw_parser.read_statement ~scope parser in
      print_s [%message "" ~statement:(stmt : Raw_parser.Statement.t)];
      print_endline "";
      match stmt with
      | Eof -> ()
      | _ -> loop ()
    in
    loop ();
    (* Expect block inside the loop lets us assert that both versions are equivalent. *)
    [%expect {|
      (Debug)    1 $comment data_start 0x555556962ec0 $end
      (statement (Metadata_comment "data_start 0x555556962ec0"))

      (Debug)    2 $comment name <Vector> $end
      (statement (Metadata_comment "name <Vector>"))

      (Debug)    3 $timescale 1ps $end
      (statement (Metadata_timescale 1ps))

      (Debug)    4 $comment min_time 0 $end
      (statement (Metadata_comment "min_time 0"))

      (Debug)    5 $comment max_time 78500000 $end
      (statement (Metadata_comment "max_time 78500000"))

      (Debug)    6 $comment max_seqn 6 $end
      (statement (Metadata_comment "max_seqn 6"))

      (Debug)    7 $scope module axi_stream_tb $end
      (statement Ignore)

      (Debug)    8 $comment seqn 6 axi_stream_tb.tdata[31:0] $end
      (statement (Metadata_comment "seqn 6 axi_stream_tb.tdata[31:0]"))

      (Debug)    9 $var reg 32 6 tdata[31:0] $end
      (statement
       (Var_definition
        ((name (axi_stream_tb tdata[31:0])) (identifier 6) (width 32)
         (signal_type reg))))

      (Debug)   10 $comment seqn 5 axi_stream_tb.tkeep[3:0] $end
      (statement (Metadata_comment "seqn 5 axi_stream_tb.tkeep[3:0]"))

      (Debug)   11 $var reg 4 5 tkeep[3:0] $end
      (statement
       (Var_definition
        ((name (axi_stream_tb tkeep[3:0])) (identifier 5) (width 4)
         (signal_type reg))))

      (Debug)   12 $comment seqn 3 axi_stream_tb.tready $end
      (statement (Metadata_comment "seqn 3 axi_stream_tb.tready"))

      (Debug)   13 $var reg 1 3 tready $end
      (statement
       (Var_definition
        ((name (axi_stream_tb tready)) (identifier 3) (width 1) (signal_type reg))))

      (Debug)   14 $comment seqn 2 axi_stream_tb.tuser[7:0] $end
      (statement (Metadata_comment "seqn 2 axi_stream_tb.tuser[7:0]"))

      (Debug)   15 $var reg 8 2 tuser[7:0] $end
      (statement
       (Var_definition
        ((name (axi_stream_tb tuser[7:0])) (identifier 2) (width 8)
         (signal_type reg))))

      (Debug)   16 $comment seqn 1 axi_stream_tb.tvalid $end
      (statement (Metadata_comment "seqn 1 axi_stream_tb.tvalid"))

      (Debug)   17 $var reg 1 1 tvalid $end
      (statement
       (Var_definition
        ((name (axi_stream_tb tvalid)) (identifier 1) (width 1) (signal_type reg))))

      (Debug)   18 $comment seqn 4 axi_stream_tb.tlast $end
      (statement (Metadata_comment "seqn 4 axi_stream_tb.tlast"))

      (Debug)   19 $var wire 1 4 tlast $end
      (statement
       (Var_definition
        ((name (axi_stream_tb tlast)) (identifier 4) (width 1) (signal_type wire))))

      (Debug)   20 $upscope $end
      (statement Ignore)

      (Debug)   21 $enddefinitions $end
      (statement Enddefinitions)

      (Debug)   22 #0
      (statement (Timestep 0))

      (Debug)   23 $dumpvars
      (Debug)   24 04
      (Debug)   25 b0 2
      (Debug)   26 b0 6
      (Debug)   27 b0 5
      (Debug)   28 13
      (Debug)   29 01
      (Debug)   30 $end
      (statement (Var_initial_values ((4 0) (2 0) (6 0) (5 0) (3 1) (1 0))))

      (Debug)   31 #3500000
      (statement (Timestep 3500000))

      (Debug)   32 11
      (statement (Var_update (1 1)))

      (Debug)   33 b1101100011011000110010101001000 6
      (statement (Var_update (6 1101100011011000110010101001000)))

      (Debug)   34 b1111 5
      (statement (Var_update (5 1111)))

      (Debug)   35 #4500000
      (statement (Timestep 4500000))

      (Debug)   36 b1101111010101110010000001101111 6
      (statement (Var_update (6 1101111010101110010000001101111)))

      (Debug)   37 #5500000
      (statement (Timestep 5500000))

      (Debug)   38 b100000011001000110110001110010 6
      (statement (Var_update (6 100000011001000110110001110010)))

      (Debug)   39 #6500000
      (statement (Timestep 6500000))

      (Debug)   40 b1101101011011110111001001100110 6
      (statement (Var_update (6 1101101011011110111001001100110)))

      (Debug)   41 #7500000
      (statement (Timestep 7500000))

      (Debug)   42 b1001001010110000100000100100000 6
      (statement (Var_update (6 1001001010110000100000100100000)))

      (Debug)   43 #8500000
      (statement (Timestep 8500000))

      (Debug)   44 b1110010011101000101001100100000 6
      (statement (Var_update (6 1110010011101000101001100100000)))

      (Debug)   45 #9500000
      (statement (Timestep 9500000))

      (Debug)   46 b100001011011010110000101100101 6
      (statement (Var_update (6 100001011011010110000101100101)))

      (Debug)   47 14
      (statement (Var_update (4 1)))

      (Debug)   48 b1 2
      (statement (Var_update (2 1)))

      (Debug)   49 #10500000
      (statement (Timestep 10500000))

      (Debug)   50 b0 2
      (statement (Var_update (2 0)))

      (Debug)   51 04
      (statement (Var_update (4 0)))

      (Debug)   52 01
      (statement (Var_update (1 0)))

      (Debug)   53 b0 6
      (statement (Var_update (6 0)))

      (Debug)   54 b0 5
      (statement (Var_update (5 0)))

      (Debug)   55 #14500000
      (statement (Timestep 14500000))

      (Debug)   56 b1111 5
      (statement (Var_update (5 1111)))

      (Debug)   57 11
      (statement (Var_update (1 1)))

      (Debug)   58 b1110011011010010110100001010100 6
      (statement (Var_update (6 1110011011010010110100001010100)))

      (Debug)   59 #15500000
      (statement (Timestep 15500000))

      (Debug)   60 b100000011100110110100100100000 6
      (statement (Var_update (6 100000011100110110100100100000)))

      (Debug)   61 #16500000
      (statement (Timestep 16500000))

      (Debug)   62 b1101011011000110110000101110000 6
      (statement (Var_update (6 1101011011000110110000101110000)))

      (Debug)   63 03
      (statement (Var_update (3 0)))

      (Debug)   64 #18500000
      (statement (Timestep 18500000))

      (Debug)   65 13
      (statement (Var_update (3 1)))

      (Debug)   66 #19500000
      (statement (Timestep 19500000))

      (Debug)   67 b1101110001000000111010001100101 6
      (statement (Var_update (6 1101110001000000111010001100101)))

      (Debug)   68 #20500000
      (statement (Timestep 20500000))

      (Debug)   69 b1100101011000100110110101110101 6
      (statement (Var_update (6 1100101011000100110110101110101)))

      (Debug)   70 #21500000
      (statement (Timestep 21500000))

      (Debug)   71 b1110111011101000010000001110010 6
      (statement (Var_update (6 1110111011101000010000001110010)))

      (Debug)   72 03
      (statement (Var_update (3 0)))

      (Debug)   73 #22500000
      (statement (Timestep 22500000))

      (Debug)   74 13
      (statement (Var_update (3 1)))

      (Debug)   75 #23500000
      (statement (Timestep 23500000))

      (Debug)   76 b1101001011101110010000001101111 6
      (statement (Var_update (6 1101001011101110010000001101111)))

      (Debug)   77 #24500000
      (statement (Timestep 24500000))

      (Debug)   78 b1101101001000000110100001110100 6
      (statement (Var_update (6 1101101001000000110100001110100)))

      (Debug)   79 #25500000
      (statement (Timestep 25500000))

      (Debug)   80 b100000011001010111001001101111 6
      (statement (Var_update (6 100000011001010111001001101111)))

      (Debug)   81 #26500000
      (statement (Timestep 26500000))

      (Debug)   82 b1100001011101000110000101100100 6
      (statement (Var_update (6 1100001011101000110000101100100)))

      (Debug)   83 b1 2
      (statement (Var_update (2 1)))

      (Debug)   84 14
      (statement (Var_update (4 1)))

      (Debug)   85 #27500000
      (statement (Timestep 27500000))

      (Debug)   86 04
      (statement (Var_update (4 0)))

      (Debug)   87 b0 2
      (statement (Var_update (2 0)))

      (Debug)   88 b0 5
      (statement (Var_update (5 0)))

      (Debug)   89 b0 6
      (statement (Var_update (6 0)))

      (Debug)   90 03
      (statement (Var_update (3 0)))

      (Debug)   91 01
      (statement (Var_update (1 0)))

      (Debug)   92 #29500000
      (statement (Timestep 29500000))

      (Debug)   93 13
      (statement (Var_update (3 1)))

      (Debug)   94 #31500000
      (statement (Timestep 31500000))

      (Debug)   95 b1111 5
      (statement (Var_update (5 1111)))

      (Debug)   96 11
      (statement (Var_update (1 1)))

      (Debug)   97 b1110010011010010110100001010100 6
      (statement (Var_update (6 1110010011010010110100001010100)))

      (Debug)   98 #32500000
      (statement (Timestep 32500000))

      (Debug)   99 b1100001011100000010000001100100 6
      (statement (Var_update (6 1100001011100000010000001100100)))

      (Debug)  100 #33500000
      (statement (Timestep 33500000))

      (Debug)  101 b1110100011001010110101101100011 6
      (statement (Var_update (6 1110100011001010110101101100011)))

      (Debug)  102 #34500000
      (statement (Timestep 34500000))

      (Debug)  103 b1101110011011110110001100100000 6
      (statement (Var_update (6 1101110011011110110001100100000)))

      (Debug)  104 03
      (statement (Var_update (3 0)))

      (Debug)  105 #36500000
      (statement (Timestep 36500000))

      (Debug)  106 13
      (statement (Var_update (3 1)))

      (Debug)  107 #37500000
      (statement (Timestep 37500000))

      (Debug)  108 b1101110011010010110000101110100 6
      (statement (Var_update (6 1101110011010010110000101110100)))

      (Debug)  109 #38500000
      (statement (Timestep 38500000))

      (Debug)  110 b1110110011001010010000001110011 6
      (statement (Var_update (6 1110110011001010010000001110011)))

      (Debug)  111 #39500000
      (statement (Timestep 39500000))

      (Debug)  112 b1101100001000000110111001100101 6
      (statement (Var_update (6 1101100001000000110111001100101)))

      (Debug)  113 #40500000
      (statement (Timestep 40500000))

      (Debug)  114 b1100101011001110110111001101111 6
      (statement (Var_update (6 1100101011001110110111001101111)))

      (Debug)  115 #41500000
      (statement (Timestep 41500000))

      (Debug)  116 b1110100011100110010000001110010 6
      (statement (Var_update (6 1110100011100110010000001110010)))

      (Debug)  117 03
      (statement (Var_update (3 0)))

      (Debug)  118 #42500000
      (statement (Timestep 42500000))

      (Debug)  119 13
      (statement (Var_update (3 1)))

      (Debug)  120 #43500000
      (statement (Timestep 43500000))

      (Debug)  121 b1100111011011100110100101110010 6
      (statement (Var_update (6 1100111011011100110100101110010)))

      (Debug)  122 #44500000
      (statement (Timestep 44500000))

      (Debug)  123 b1110100011000010110010000100000 6
      (statement (Var_update (6 1110100011000010110010000100000)))

      (Debug)  124 #45500000
      (statement (Timestep 45500000))

      (Debug)  125 b1101111011001100010000001100001 6
      (statement (Var_update (6 1101111011001100010000001100001)))

      (Debug)  126 #46500000
      (statement (Timestep 46500000))

      (Debug)  127 b1100101011101000010000001110010 6
      (statement (Var_update (6 1100101011101000010000001110010)))

      (Debug)  128 #47500000
      (statement (Timestep 47500000))

      (Debug)  129 b1101110011010010111010001110011 6
      (statement (Var_update (6 1101110011010010111010001110011)))

      (Debug)  130 #48500000
      (statement (Timestep 48500000))

      (Debug)  131 b1100111 6
      (statement (Var_update (6 1100111)))

      (Debug)  132 03
      (statement (Var_update (3 0)))

      (Debug)  133 14
      (statement (Var_update (4 1)))

      (Debug)  134 b1 2
      (statement (Var_update (2 1)))

      (Debug)  135 b1 5
      (statement (Var_update (5 1)))

      (Debug)  136 #49500000
      (statement (Timestep 49500000))

      (Debug)  137 13
      (statement (Var_update (3 1)))

      (Debug)  138 #50500000
      (statement (Timestep 50500000))

      (Debug)  139 b0 5
      (statement (Var_update (5 0)))

      (Debug)  140 b0 6
      (statement (Var_update (6 0)))

      (Debug)  141 04
      (statement (Var_update (4 0)))

      (Debug)  142 b0 2
      (statement (Var_update (2 0)))

      (Debug)  143 01
      (statement (Var_update (1 0)))

      (Debug)  144 #54500000
      (statement (Timestep 54500000))

      (Debug)  145 11
      (statement (Var_update (1 1)))

      (Debug)  146 b1100001011011100110100101000110 6
      (statement (Var_update (6 1100001011011100110100101000110)))

      (Debug)  147 03
      (statement (Var_update (3 0)))

      (Debug)  148 b1111 5
      (statement (Var_update (5 1111)))

      (Debug)  149 #55500000
      (statement (Timestep 55500000))

      (Debug)  150 13
      (statement (Var_update (3 1)))

      (Debug)  151 #56500000
      (statement (Timestep 56500000))

      (Debug)  152 b1100101011101000010000001101100 6
      (statement (Var_update (6 1100101011101000010000001101100)))

      (Debug)  153 #57500000
      (statement (Timestep 57500000))

      (Debug)  154 b1110000001000000111010001110011 6
      (statement (Var_update (6 1110000001000000111010001110011)))

      (Debug)  155 #58500000
      (statement (Timestep 58500000))

      (Debug)  156 b1100101011010110110001101100001 6
      (statement (Var_update (6 1100101011010110110001101100001)))

      (Debug)  157 #59500000
      (statement (Timestep 59500000))

      (Debug)  158 b1101001011101110010000001110100 6
      (statement (Var_update (6 1101001011101110010000001110100)))

      (Debug)  159 #60500000
      (statement (Timestep 60500000))

      (Debug)  160 b1110011001000000110100001110100 6
      (statement (Var_update (6 1110011001000000110100001110100)))

      (Debug)  161 #61500000
      (statement (Timestep 61500000))

      (Debug)  162 b1101001011001100110011001110101 6
      (statement (Var_update (6 1101001011001100110011001110101)))

      (Debug)  163 #62500000
      (statement (Timestep 62500000))

      (Debug)  164 b1101110011001010110100101100011 6
      (statement (Var_update (6 1101110011001010110100101100011)))

      (Debug)  165 #63500000
      (statement (Timestep 63500000))

      (Debug)  166 b1100101011011000010000001110100 6
      (statement (Var_update (6 1100101011011000010000001110100)))

      (Debug)  167 03
      (statement (Var_update (3 0)))

      (Debug)  168 #65500000
      (statement (Timestep 65500000))

      (Debug)  169 13
      (statement (Var_update (3 1)))

      (Debug)  170 #66500000
      (statement (Timestep 66500000))

      (Debug)  171 b1101000011101000110011101101110 6
      (statement (Var_update (6 1101000011101000110011101101110)))

      (Debug)  172 #67500000
      (statement (Timestep 67500000))

      (Debug)  173 b1110010011011110110011000100000 6
      (statement (Var_update (6 1110010011011110110011000100000)))

      (Debug)  174 #68500000
      (statement (Timestep 68500000))

      (Debug)  175 b1101100011101010110110100100000 6
      (statement (Var_update (6 1101100011101010110110100100000)))

      (Debug)  176 #69500000
      (statement (Timestep 69500000))

      (Debug)  177 b1101100011100000110100101110100 6
      (statement (Var_update (6 1101100011100000110100101110100)))

      (Debug)  178 #70500000
      (statement (Timestep 70500000))

      (Debug)  179 b1100101011000100010000001100101 6
      (statement (Var_update (6 1100101011000100010000001100101)))

      (Debug)  180 03
      (statement (Var_update (3 0)))

      (Debug)  181 #71500000
      (statement (Timestep 71500000))

      (Debug)  182 13
      (statement (Var_update (3 1)))

      (Debug)  183 #72500000
      (statement (Timestep 72500000))

      (Debug)  184 b11100110111010001100001 6
      (statement (Var_update (6 11100110111010001100001)))

      (Debug)  185 b111 5
      (statement (Var_update (5 111)))

      (Debug)  186 b1 2
      (statement (Var_update (2 1)))

      (Debug)  187 14
      (statement (Var_update (4 1)))

      (Debug)  188 #73500000
      (statement (Timestep 73500000))

      (Debug)  189 04
      (statement (Var_update (4 0)))

      (Debug)  190 b0 6
      (statement (Var_update (6 0)))

      (Debug)  191 01
      (statement (Var_update (1 0)))

      (Debug)  192 b0 2
      (statement (Var_update (2 0)))

      (Debug)  193 b0 5
      (statement (Var_update (5 0)))

      (Debug)  194 #78500000
      (statement (Timestep 78500000))

      (Debug)  195 $comment data_end 0x555556962ec0 $end
      (statement (Metadata_comment "data_end 0x555556962ec0"))

      (Debug) EOF
      (statement Eof)
      |}])
;;
