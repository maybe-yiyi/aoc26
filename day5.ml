(* Command Argument Parsing *)

let usage_msg = "day5 -part {A | B} -file <filename>"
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
      match In_channel.input_line ic with None -> "" | Some line -> line)

(* Problem Implementation *)

type op =
  | Append of int
  | Multiply of int
  | Divide of int
  | Map of int * int
  | Octal
  | Backspace

let operate int op =
  let transform_digits f int base =
    let rec aux acc f n =
      if n < base then f n :: acc else aux (f (n mod base) :: acc) f (n / base)
    in
    aux [] f int |> List.fold_left (fun acc x -> (acc * 10) + x) 0
  in
  match op with
  | Append x -> (int * 10) + x
  | Multiply x -> int * x
  | Divide x -> int / x
  | Map (a, b) -> transform_digits (fun x -> if x = a then b else x) int 10
  | Octal -> transform_digits Fun.id int 8
  | Backspace -> int / 10

let rec tree_search_A oplist depth n =
  if depth = 0 then [ n ]
  else
    List.map (operate n) oplist
    |> List.map (tree_search_A oplist (depth - 1))
    |> List.flatten

module IntSet = Set.Make (Int)

let rec tree_search_B oplist set depth n =
  if Int.of_float @@ floor @@ log10 @@ Int.to_float n >= 4 || IntSet.mem n set
  then set
  else
    List.fold_left
      (fun set' op -> tree_search_B oplist set' (depth + 1) (operate n op))
      (IntSet.add n set) oplist

let get_unique list = IntSet.of_list list |> IntSet.elements

let parse_input str =
  let explode s = List.init (String.length s) (String.get s) in
  let parse_operation str =
    match explode str with
    | [ '['; x; ']' ] -> Append (Char.Ascii.digit_to_int x)
    | [ '['; '*'; x; ']' ] -> Multiply (Char.Ascii.digit_to_int x)
    | [ '['; '/'; x; ']' ] -> Divide (Char.Ascii.digit_to_int x)
    | [ '['; a; '-'; '>'; b; ']' ] ->
        Map (Char.Ascii.digit_to_int a, Char.Ascii.digit_to_int b)
    | [ '['; 'o'; 'c'; 't'; ']' ] -> Octal
    | [ '['; 'b'; 'k'; 's'; 'p'; ']' ] -> Backspace
    | _ -> invalid_arg "unknown operation"
  in
  String.split_on_char ' ' str |> List.map parse_operation

(* Part A / Part B *)

let () =
  let oplist = parse_input input in
  (match !part with
    | "A" ->
        tree_search_A oplist 3 0 |> get_unique
        |> List.fold_left (fun acc x -> acc + x) 0
    | "B" ->
        tree_search_B oplist IntSet.empty 0 0
        |> IntSet.elements
        |> List.fold_left (fun acc x -> acc + x) 0
    | _ -> invalid_arg "unknown part argument")
  |> Printf.printf "%d\n"
