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
        | Some line -> loop (int_of_string line :: acc)
      in
      loop [])

(* Problem Implementation *)

module Mset : sig
  type 'a elem = 'a * int
  type 'a multiset

  val empty : 'a multiset
  val insert : ('a -> 'a -> int) -> 'a -> 'a multiset -> 'a multiset

  val take_top :
    ('a elem -> 'a elem -> int) -> int -> 'a multiset -> 'a elem list
end = struct
  type 'a elem = 'a * int
  type 'a multiset = 'a elem list

  let empty = []

  let insert cmp elem set =
    if List.exists (function x, _ -> cmp x elem = 0) set then
      List.map
        (function x, cnt -> if cmp x elem = 0 then (x, cnt + 1) else (x, cnt))
        set
    else (elem, 1) :: set

  let take_top cmp n set = List.take n (List.sort cmp set)
end

let parse_input input =
  List.fold_left (fun acc x -> Mset.insert Int.compare x acc) Mset.empty input

let take_top_three cmp mset = Mset.take_top cmp 3 mset

let multiply_elems list =
  list |> List.map (function x, _ -> x) |> List.fold_left (fun x y -> x * y) 1

let print_answer input cmp =
  input |> parse_input |> take_top_three cmp |> multiply_elems
  |> Printf.printf "%d\n"

(* Part A / Part B *)

let () =
  let cmp =
    match !part with
    | "A" -> fun (_, a) (_, b) -> b - a
    | "B" -> fun (_, a) (_, b) -> a - b
    | _ -> failwith "unknown part argument"
  in
  print_answer input cmp
