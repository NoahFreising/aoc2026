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

let barcodes = read_str "4/input.txt"

let rec split_at n l =
  match (n, l) with
  | 0, l' -> ([], l')
  | _, [] -> ([], [])
  | n', x :: l' ->
      let taken, rest = split_at (n' - 1) l' in
      (x :: taken, rest)

let chunks size l =
  let rec loop l acc =
    match l with
    | [] -> acc
    | l' ->
        let taken, rest = split_at size l' in
        loop rest (taken :: acc)
  in
  loop l []

let merge_chars x y =
  match (x, y) with
  | '?', y' -> Some y'
  | x', '?' -> Some x'
  | x', y' when x' = y' -> Some x'
  | _, _ -> None

let merge_chunks c1 c2 =
  let rec aux c1 c2 acc =
    match (c1, c2) with
    | [], [] -> Some (List.rev acc)
    | x :: lr, [] -> aux lr [] (x :: acc)
    | [], x :: lr -> aux [] lr (x :: acc)
    | x :: lr1, y :: lr2 -> (
        match merge_chars x y with
        | None -> None
        | Some a -> aux lr1 lr2 (a :: acc))
  in
  aux c1 c2 []

let check_chunks l =
  match
    List.fold_left
      (fun acc chunk ->
        match acc with None -> None | Some acc' -> merge_chunks acc' chunk)
      (Some []) l
  with
  | None -> false
  | Some _ -> true

let find_min_ins barcode =
  let l = explode barcode in
  let rec loop p =
    let c = chunks p l in
    if check_chunks c then p else loop (p + 1)
  in
  loop 1

let total = List.fold_left (fun acc bc -> acc + find_min_ins bc) 0 barcodes
