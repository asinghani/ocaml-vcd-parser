open! Core

module Statement = struct
  type t =
    | Eof
    | Ignore
    | Enddefinitions
    | Metadata_comment of string
    | Metadata_date of string
    | Metadata_timescale of string
    | Metadata_version of string
    | Timestep of int
    | Var_definition of Var.t
    | Var_initial_values of (string * Var_value.t) list
    | Var_update of (string * Var_value.t)
  [@@deriving sexp]
end

type t =
  { read_line : unit -> string option
  ; cur_line_num : int ref
  ; debug : bool
  }

let open_file ?(debug = false) filename =
  let ic = In_channel.create ~binary:false filename in
  { read_line = (fun () -> In_channel.input_line ic); cur_line_num = ref 0; debug }
;;

let from_string ?(debug = false) string =
  let queue = String.split_lines string |> Queue.of_list in
  let read_line () = Queue.dequeue queue in
  { read_line; cur_line_num = ref 0; debug }
;;

let read_line { read_line; cur_line_num; debug } =
  Int.incr cur_line_num;
  let line = read_line () |> Option.map ~f:String.strip in
  if debug
  then (
    match line with
    | None -> print_endline "(Debug) EOF"
    | Some line ->
      print_endline
        ("(Debug) " ^ (Int.to_string !cur_line_num |> String.pad_left ~len:4) ^ " " ^ line));
  !cur_line_num, line
;;

let rec read_line_skip_blank t =
  match read_line t with
  | _, Some "" -> read_line_skip_blank t
  | x -> x
;;

let read_line_exn t =
  match read_line t with
  | line_num, None -> raise_s [%message "Unexpected EOF" (line_num : int)]
  | line_num, Some line -> line_num, line
;;

let parse_var_update ~line_num line =
  let line = String.strip line in
  match String.get line 0 with
  | ('0' | '1' | 'x' | 'z' | 'X' | 'Z') as bit ->
    let var_identifier = String.subo ~pos:1 line in
    let var_value = Var_value.of_string_exn (Char.to_string bit) in
    var_identifier, var_value
  | 'b' ->
    (match String.subo ~pos:1 line |> String.split ~on:' ' with
     | [ bit_vector; var_identifier ] ->
       let var_value = Var_value.of_string_exn bit_vector in
       var_identifier, var_value
     | _ -> raise_s [%message "Invalid line" (line_num : int) (line : string)])
  | _ -> raise_s [%message "Invalid variable update" (line_num : int) (line : string)]
;;

let read_statement ~scope t : Statement.t =
  let line_num, line = read_line_skip_blank t in
  match line with
  | None -> Eof
  | Some line ->
    (match String.get line 0 with
     | '0' | '1' | 'x' | 'z' | 'X' | 'Z' | 'b' ->
       Var_update (parse_var_update ~line_num line)
     | '#' -> Timestep (Int.of_string (String.subo ~pos:1 line))
     | '$' ->
       let rec read_til_end s =
         if String.is_substring s ~substring:"$end"
         then s
         else (
           let _, line = read_line_exn t in
           read_til_end (s ^ "\n" ^ line))
       in
       let block = read_til_end line |> String.strip in
       let raise_error message =
         raise_s
           [%message
             message
               ~start_line:(line_num : int)
               ~end_line:(line_num + String.count block ~f:(Char.equal '\n') : int)
               (block : string)]
       in
       if not (String.is_suffix block ~suffix:"$end") then raise_error "Malformed block";
       let keyword = String.split_on_chars block ~on:[ '\n'; '\r'; ' ' ] |> List.hd_exn in
       let contents =
         block
         |> String.chop_prefix_exn ~prefix:keyword
         |> String.chop_suffix_exn ~suffix:"$end"
         |> String.strip
       in
       (match keyword with
        | "$date" -> Metadata_date contents
        | "$version" -> Metadata_version contents
        | "$timescale" -> Metadata_timescale contents
        | "$comment" -> Metadata_comment contents
        | "$scope" ->
          (match String.split contents ~on:' ' with
           | [ _scope_type; scope_name ] -> Stack.push scope scope_name
           | [ _scope_type ] -> Stack.push scope "ROOT"
           | _ -> raise_s [%message "Invalid $scope block" (block : string)]);
          Ignore
        | "$upscope" ->
          ignore (Stack.pop_exn scope : string);
          Ignore
        | "$var" ->
          Var_definition
            (Var.parse_vcd_definition
               ~prefix:(scope |> Stack.to_list |> List.rev)
               contents)
        | "$enddefinitions" -> Enddefinitions
        | "$dumpvars" ->
          let updates =
            contents
            |> String.split_lines
            |> List.mapi ~f:(fun i line ->
              parse_var_update ~line_num:(line_num + 1 + i) line)
          in
          Var_initial_values updates
        | "$dumpall" -> Ignore
        | _ -> raise_error "Unknown block type")
     | _ -> raise_s [%message "Invalid line" (line_num : int) (line : string)])
;;
