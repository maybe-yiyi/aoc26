(* Command Argument Parsing *)

let usage_msg = "day3 -part {A | B} -file <filename>"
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

let cartesian_product l1 l2 =
  List.concat_map (fun x -> List.map (fun y -> (x, y)) l2) l1

let sol grid generate_dir_vectors size =
  let is_tree c = c = '#' in
  let access grid i j = Array.get (Array.get grid i) j in
  let is_tree_square grid (i, j) (di, dj) =
    is_tree (access grid i j)
    && is_tree (access grid (i + di) (j + dj))
    && is_tree (access grid (i + di - dj) (j + dj + di))
    && is_tree (access grid (i - dj) (j + di))
  in
  let squares_array =
    cartesian_product (List.init size Fun.id) (List.init size Fun.id)
    |> List.map (fun (i, j) -> ((i, j), generate_dir_vectors size i j))
  in
  List.map
    (fun ((i, j), vec_list) -> List.map (is_tree_square grid (i, j)) vec_list)
    squares_array
  |> List.flatten
  |> List.fold_left (fun acc x -> acc + if x then 1 else 0) 0

(* Part A / Part B *)

let () =
  let explode s = Array.init (String.length s) (String.get s) in
  let grid = List.map explode input |> Array.of_list in
  let generate_dir_vectors size i j =
    match !part with
    | "A" -> List.init (size - Int.max i j - 1) (fun di -> (di + 1, 0))
    | "B" ->
        List.init
          (size - Int.max i j - 1)
          (fun di ->
            List.init
              (Int.min (i + 1) (size - j - (di + 1)))
              (fun dj -> (di + 1, dj)))
        |> List.flatten
    | _ -> invalid_arg "unknown part argument"
  in
  Printf.printf "%d\n" (sol grid generate_dir_vectors (Array.length grid))
