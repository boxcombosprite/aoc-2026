open List

type tile = Tree | Ground

let ( >> ) f g x = g @@ f x
let tile_of_char =
  function
  | '#' -> Tree
  | '.' -> Ground
  | _ -> failwith "bad input"


let read_input fname =
  In_channel.with_open_text fname In_channel.input_lines
  |> map (String.to_seq >> of_seq)
  |> map (map tile_of_char)

let tree_pairs row =
  let f i = function
    | Tree -> Some i
    | Ground -> None
  in
  let rec aux acc = function
    | [] -> acc
    | x::rest ->
      let pairs = rest |> map @@ Pair.make x in
      aux (acc @ pairs) rest
  in
  row |> filter_mapi f |> aux []

let part_1 grid =
  let rec aux acc = function
    | [_] | [] -> acc
    | x::rest ->
      let f acc p =
        let distance = snd p - fst p - 1 in
        if distance < length rest && mem p (nth rest distance) then
          acc + 1
        else
          acc
      in
      aux (x |> fold_left f acc) rest
  in
  grid |> map tree_pairs |> aux 0

let part_2 grid =
  failwith "TODO"

let () =
  let input = read_input "input" in

  input |> part_1 |> Printf.printf "%i\n";
  input |> part_2 |> Printf.printf "%i\n"
