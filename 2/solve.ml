let read_str filename =
  let ic = open_in filename in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () ->
      let rec loop acc =
        match input_line ic with
        | line -> loop (String.trim line :: acc)
        | exception End_of_file -> List.rev acc
      in
      loop [])

let explode s =
  let rec expl i l = if i < 0 then l else expl (i - 1) (s.[i] :: l) in
  expl (String.length s - 1) []

let s = List.hd (read_str "2/input.txt")
let program = explode s
let pattern = explode "roygbvroygbv"

let distance pattern s e =
  let rec trim_to_start pattern start =
    match pattern with
    | [] -> []
    | x :: lr when x = start -> lr
    | x :: lr -> trim_to_start lr start
  in
  let rec count_to_end pattern stop acc =
    match pattern with
    | [] -> acc
    | x :: lr when x = stop -> acc + 1
    | x :: lr -> count_to_end lr stop (acc + 1)
  in
  count_to_end (trim_to_start pattern s) e 0

let rec count_steps program pattern current acc =
  match program with
  | [] -> acc
  | next :: rest ->
      count_steps rest pattern next (acc + distance pattern current next)
;;

count_steps program pattern 'r' 0
