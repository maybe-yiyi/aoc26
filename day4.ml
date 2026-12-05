(* Command Argument Parsing *)

let usage_msg = "day1 -part {A | B} -file <filename>"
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

type color = R | O | Y | G | B | V | Nothing

exception Overlaps

let check_overlap list size =
  let arr = Array.make size Nothing in
  let map_array i elem =
    if not (elem = Nothing) then
      match Array.get arr (i mod size) with
      | Nothing -> Array.set arr (i mod size) elem
      | color -> if not (color = elem) then raise Overlaps
  in
  try
    List.iteri map_array list;
    true
  with Overlaps -> false

let min_number list =
  let iter = List.init (List.length list) (fun x -> x + 1) in
  List.find (check_overlap list) iter

let map_list list =
  let map_char c =
    match c with
    | 'r' -> R
    | 'o' -> O
    | 'y' -> Y
    | 'g' -> G
    | 'b' -> B
    | 'v' -> V
    | '?' -> Nothing
    | _ -> invalid_arg "unknown color"
  in
  List.map map_char list

(* Part A / Part B *)

let () =
  let explode s = List.init (String.length s) (String.get s) in
  let parse_input input =
    match !part with
    | "A" -> input
    | "B" -> List.fold_left (fun acc s -> acc ^ s) "" input :: []
    | _ -> invalid_arg "unknown part argument"
  in
  parse_input input
  |> List.map (Fun.compose map_list explode)
  |> List.map min_number
  |> List.fold_left (fun a b -> a + b) 0
  |> Printf.printf "%d\n"
