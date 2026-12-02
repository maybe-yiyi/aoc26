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
      match In_channel.input_line ic with None -> "" | Some line -> line)

(* Problem Implementation *)

let modulus c =
  match c with
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> failwith "unknown character"

let total_distance stops =
  let next_dist (block, stop) next_stop_char =
    let next_stop = modulus next_stop_char in
    if stop < next_stop then (block, next_stop) else (block + 1, next_stop)
  in
  match List.fold_left next_dist (0, 0) stops with a, b -> (6 * a) + b

(* Part A / Part B *)

let () =
  let explode s = List.init (String.length s) (String.get s) in
  let part_function =
    let cmp a b =
      let modulus c =
        match c with
        | 'r' -> 0
        | 'v' -> 1
        | 'b' -> 2
        | 'g' -> 3
        | 'y' -> 4
        | 'o' -> 5
        | _ -> failwith "unknown character"
      in
      modulus a - modulus b
    in
    match !part with
    | "A" -> Fun.id
    | "B" -> List.sort cmp
    | _ -> invalid_arg "unknown part argument"
  in
  explode input |> part_function |> total_distance |> Printf.printf "%d\n"
