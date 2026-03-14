let rec last xs = match xs with
  | [] -> None
  | [x] -> Some x
  | x :: xs -> last xs

let rec last_two xs = match xs with
  | [] -> None
  | [x] -> None
  | [x; y] -> Some (x, y)
  | x :: xs -> last_two xs

let rec at i xs = match xs with
  | [] -> None
  | [x] -> if i == 0 then Some x else None
  | x :: xs -> if i == 0
    then Some x
    else at (i - 1) xs

let rec length xs = match xs with
  | [] -> 0
  | x :: xs -> 1 + length xs

let rec rev xs = match xs with
  | [] -> []
  | [x] -> [x]
  | x :: xs -> rev xs @ [x]

let rev' xs =
  let rec loop newxs oldxs =
    match oldxs with
      | [] -> newxs
      | x :: xs -> loop (x :: newxs) xs
  in
  loop [] xs;;


let is_palindrom s =
  let list = List.init (String.length s) (String.get s) in
  list = List.rev list

let is_palindrom' s = s == List.rev s

type 'a node =
  | One of 'a
  | Many of 'a node list

let flatten nodes =
  let rec loop acc xs =
    match xs with
    | [] -> acc
    | x :: xs  -> let elem = match x with
      | One n -> [n]
      | Many many -> loop [] many
      in loop (acc @ elem) xs
  in
    loop [] nodes

let stringlist_join xs = "[" ^ (String.concat ", " xs) ^ "]"
let opt_to_s x = match x with
  | None -> " "
  | Some x -> x

let compress elems = let rec loop current newxs oldxs =
  (* Printf.printf "current %s, new: %s, old: %s\n" (opt_to_s current) (str_to_s newxs) (str_to_s oldxs); *)
  match (current, oldxs) with
    | (_, []) -> newxs
    | (None, x :: xs) -> loop (Some x) (newxs @ [x]) xs
    | (Some c, x :: xs) -> if compare c x == 0
      then loop (Some c) newxs xs
      else loop (Some x) (newxs @ [x]) xs
in loop None [] elems

let compress' elems = match elems with
  | x :: (y :: rest) -> if compare x y == 0
    then compress rest
    else x :: compress rest
  | other -> other ;;

let encoding_to_string (count, value) = Int.to_string count ^ "," ^ value

let encode list =
  let rec loop count acc elems =
    match elems with
    | [] -> acc
    | [x] -> acc @ [(count + 1, x)]
    | x :: ( y :: _ as rest) -> if x = y
      then loop (count + 1) acc rest
        else
          loop 0 (acc @ [(count + 1, x)]) rest
  in
  loop 0 [] list
