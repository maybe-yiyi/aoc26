(* Command Argument Parsing *)

let usage_msg = "day6 -part {A | B} -file <filename>"
let part = ref ""
let file = ref ""
let anon_fun _ = ()

let speclist =
  [
    ("-part", Arg.Set_string part, "The part of the problem to run");
    ("-file", Arg.Set_string file, "The input file to read data from");
  ]

let () = Arg.parse speclist anon_fun usage_msg

let input =
  In_channel.with_open_text !file (fun ic ->
      let rec loop acc =
        match In_channel.input_line ic with
        | None -> List.rev acc
        | Some line -> loop (line :: acc)
      in
      loop [])

(* Problem Implementation *)

let remove_border graph =
  (* remove all vertices with either two or three neighbors *)
  Hashtbl.filter_map_inplace
    (fun _ list -> if List.length list < 4 then None else Some list)
    graph;
  (* then remove all neighbors that are not real *)
  Hashtbl.filter_map_inplace
    (fun _ list -> Some (List.filter (Hashtbl.mem graph) list))
    graph

let parse_adj str =
  let head_tail = String.split_on_char '-' str in
  ( List.nth head_tail 0 |> int_of_string,
    String.split_on_char ',' (List.nth head_tail 1) |> List.map int_of_string )

let append graph a list =
  match Hashtbl.find_opt graph a with
  | None -> Hashtbl.replace graph a list
  | Some x -> Hashtbl.replace graph a (List.append list x)

let add_list graph (a, list) =
  append graph a list;
  List.iter (fun x -> append graph x [ a ]) list

(* let label graph labels = *)
(* label a corner *)
(* label all of the *)

(* Part A / Part B *)

let () =
  let length = List.length input in
  let graph = Hashtbl.create length in
  List.iter (fun str -> (fun x -> add_list graph x) (parse_adj str)) input;
  match !part with
  | "A" ->
      List.iter
        (fun _ -> remove_border graph)
        (List.init
           ( Hashtbl.length graph |> float_of_int |> sqrt |> int_of_float
           |> fun x -> x / 2 )
           Fun.id);
      Printf.printf "%d\n"
        ( graph |> Hashtbl.to_seq |> List.of_seq |> fun list ->
          List.nth list 0 |> fun item -> match item with a, _ -> a )
  | "B" ->
      (* let coord1 = (47, 30) in *)
      ()
  | _ -> invalid_arg "unknown part argument"
