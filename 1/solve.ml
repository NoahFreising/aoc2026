let read_ints filename =
  let ic = open_in filename in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () ->
      let rec loop acc =
        match input_line ic with
        | line -> loop (int_of_string (String.trim line) :: acc)
        | exception End_of_file -> List.rev acc
      in
      loop [])

let l = read_ints "1/input.txt"

type ('a, 'b) dict = ('a * 'b) list

let empty : ('a, 'b) dict = []
let update d a b = (a, b) :: d
let rec lookup d a =
 match d with
 | [] -> None
 | (a', b) :: d' ->
 if a' = a then Some b else lookup d' a
let rec removeKey d a =
 match d with
 | [] -> []
 | (a', b) :: d' -> if a' = a then removeKey d' a
 else (a', b) :: removeKey d' a


(* find 3 most common id*)
let count_id (l: int list) : (int, int) dict =
  let rec aux l d = 
    match l with 
    | [] -> d
    | x::lr -> let c = match lookup d x with 
      | None -> 0
      | Some n -> n 
    in aux lr (update (removeKey d x) x (c+1))
  in
  aux l empty

let find_smallest_pos (t: (int * int) * (int * int) * (int * int)) : int =
  let first = match t with | (x, _), _, _ -> x in 
  let second = match t with | _, (x, _), _ -> x in
  let third = match t with | _, _, (x, _) -> x in
  if first <= second then 
    if first <= third then 
      1 
    else
      3 
  else 
    if second <= third 
      then 2
    else 
      if first <= third
        then 1
      else 
        3

let replace_smallest (((a, _) as first), ((b, _) as second), ((c, _) as third) as t) new_value =
  match find_smallest_pos t with
  | 1 -> if fst new_value > a then (new_value, second, third) else t
  | 2 -> if fst new_value > b then (first, new_value, third) else t
  | 3 -> if fst new_value > c then (first, second, new_value) else t
  | _ -> assert false

let top_3 (l: int list) : (int * int * int) =
  let rec aux d (t: (int * int) * (int * int) * (int * int)) =
    match d with 
    | [] -> t
    | (x, c)::dr -> aux dr (replace_smallest t (c, x))
    in
  let d = count_id l in
  let ((_, a), (_, b), (_, c)) = aux d ((-1, 0), (-1, 0), (-1, 0)) in
  (a, b, c)

let prod (a, b, c) : int =
  a * (b * c)
;;
prod (top_3 l)
