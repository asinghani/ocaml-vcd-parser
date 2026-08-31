open! Core

module StringListHashtbl = Hashtbl.Make (struct
    type t = string list [@@deriving hash, compare, sexp]
  end)

type t =
  { parser : Raw_parser.t
  ; mutable metadata : Metadata.t
  ; vars : Var.t list String.Map.t
  ; last_values : Var_value.t StringListHashtbl.t
  ; mutable current_time : int
  ; mutable next_time : int
  ; mutable reached_eof : bool
  }

let from_parser parser =
  let last_values = StringListHashtbl.create () in
  let vars = Hashtbl.create (module String) in
  let metadata = ref (Metadata.empty ()) in
  let scope = Stack.create () in
  let update_value ~identifier ~value =
    Hashtbl.find_exn vars identifier
    |> List.iter ~f:(fun (var : Var.t) ->
      Hashtbl.set last_values ~key:var.name ~data:value)
  in
  let rec loop () =
    let statement = Raw_parser.read_statement ~scope parser in
    match statement with
    | Timestep t -> t
    | _ ->
      (match statement with
       | Ignore | Enddefinitions -> ()
       | Eof -> failwith "Unexpected EOF before seeing any time steps"
       | Metadata_comment s ->
         metadata := { !metadata with comments = !metadata.comments @ [ s ] }
       | Metadata_date s -> metadata := { !metadata with date = Some s }
       | Metadata_version s -> metadata := { !metadata with version = Some s }
       | Metadata_timescale s -> metadata := { !metadata with timescale = Some s }
       | Var_definition var ->
         Hashtbl.update vars var.identifier ~f:(function
           | None -> [ var ]
           | Some l -> var :: l);
         update_value ~identifier:var.identifier ~value:(Var_value.x ~width:var.width)
       | Var_initial_values values ->
         List.iter values ~f:(fun (identifier, value) -> update_value ~identifier ~value)
       | Var_update (identifier, value) -> update_value ~identifier ~value
       | Timestep _ -> failwith "unreachable");
      loop ()
  in
  let next_time = loop () in
  { parser
  ; metadata = !metadata
  ; vars = vars |> Hashtbl.to_alist |> String.Map.of_alist_exn
  ; last_values
  ; current_time = 0
  ; next_time
  ; reached_eof = false
  }
;;

let open_file ?debug filename =
  let parser = Raw_parser.open_file ?debug filename in
  from_parser parser
;;

let from_string ?debug string =
  let parser = Raw_parser.from_string ?debug string in
  from_parser parser
;;

let sexp_of_t
      { parser = _
      ; metadata
      ; vars
      ; last_values
      ; current_time
      ; next_time
      ; reached_eof = _
      }
  =
  [%sexp
    { metadata : Metadata.t
    ; vars : Var.t list String.Map.t
    ; last_values : Var_value.t StringListHashtbl.t
    ; current_time : int
    ; next_time : int
    }]
;;

let get_metadata { metadata; _ } = metadata
let get_var_list { vars; _ } = Map.to_alist vars |> List.map ~f:Tuple2.get2 |> List.concat

let get_value_at_current_time_exn { last_values; _ } var_name =
  Hashtbl.find_exn last_values var_name
;;

let get_current_time { current_time; _ } = current_time

let advance_timestep t =
  if t.reached_eof
  then `Eof
  else (
    t.current_time <- t.next_time;
    let updates = StringListHashtbl.create () in
    let update_value ~identifier ~value =
      Map.find_exn t.vars identifier
      |> List.iter ~f:(fun (var : Var.t) ->
        Hashtbl.set updates ~key:var.name ~data:value;
        Hashtbl.set t.last_values ~key:var.name ~data:value)
    in
    let scope = Stack.create () in
    let rec loop () =
      let statement = Raw_parser.read_statement ~scope t.parser in
      match statement with
      | Timestep t -> `Timestep t
      | Eof -> `Eof
      | _ ->
        (match statement with
         | Metadata_comment s ->
           t.metadata <- { t.metadata with comments = t.metadata.comments @ [ s ] }
         | Var_initial_values values ->
           List.iter values ~f:(fun (identifier, value) ->
             update_value ~identifier ~value)
         | Var_update (identifier, value) -> update_value ~identifier ~value
         | Timestep _ | Eof -> failwith "unreachable"
         | _ -> ());
        loop ()
    in
    let next_time = loop () in
    match next_time with
    | `Eof ->
      t.reached_eof <- true;
      if Hashtbl.is_empty updates
      then `Eof
      else
        `Timestep
          (t.current_time, updates |> Hashtbl.to_alist |> Var_name.Map.of_alist_exn)
    | `Timestep next_time ->
      t.next_time <- next_time;
      `Timestep (t.current_time, updates |> Hashtbl.to_alist |> Var_name.Map.of_alist_exn))
;;
