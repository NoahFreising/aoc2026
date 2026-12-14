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

let grid = Array.of_list (read_str "3/input.txt")
let is_tree grid r c = grid.(r).[c] = '#'

let is_square grid rows cols r c d =
  if r + d >= rows || c + d >= cols then false
  else if
    is_tree grid r c
    && is_tree grid (r + d) c
    && is_tree grid r (c + d)
    && is_tree grid (r + d) (c + d)
  then true
  else false

let count_from grid rows cols r c =
  let rec loop d acc =
    if r + d >= rows || c + d >= cols then acc
    else
      let acc' = if is_square grid rows cols r c d then acc + 1 else acc in
      loop (d + 1) acc'
  in
  if is_tree grid r c then loop 1 0 else 0

let count_squares grid =
  let rows = Array.length grid in
  let cols = String.length grid.(0) in
  let rec loop r c acc =
    if r >= rows then acc
    else if c >= cols then loop (r + 1) 0 acc
    else loop r (c + 1) (acc + count_from grid rows cols r c)
  in
  loop 0 0 0
