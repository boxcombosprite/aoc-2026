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
    
let combo2 (l: 'a list) =
  let rec aux acc = function
    | [] -> acc
    | x::rest ->
      (* let pairs = rest |> map @@ Pair.make x in *)
      let acc' = rest |> fold_left (fun a e -> (Pair.make x e)::a) acc in
      aux acc' rest
  in
  aux [] l
    
let tree_pairs row =
  let f i = function
    | Tree -> Some i
    | Ground -> None
  in
  row |> filter_mapi f |> combo2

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
  grid
  |> map tree_pairs
  |> aux 0

module Coord = struct
  type t = {x: int; y: int}
  let compare c1 c2 =
    match Int.compare c1.x c2.x with
    | 0 -> Int.compare c1.y c2.y
    | c -> c
end

module CoordPair = struct
  type t = Coord.t * Coord.t
  let compare (a1, a2) (b1, b2) =
    match Coord.compare a1 b1 with
    | 0 -> Coord.compare a2 b2
    | c -> c
  let equal p1 (b1, b2) =
    p1 = (b1, b2) || p1 = (b2, b1)
end

module Rat : sig
  type t = int * int
  val make : int -> int -> t
  val num : t -> int
  val dom : t -> int
  val add : t -> t -> t
  val sub : t -> t -> t
  val recip : t -> t
  val neg : t -> t
  val mul : t -> t -> t
  val div : t -> t -> t
  val to_int_opt : t -> int option
  val ( / ) : t -> t -> t
  val ( * ) : t -> t -> t
  val ( + ) : t -> t -> t
  val ( - ) : t -> t -> t
end = struct
  type t = int * int

  let rec gcd a b = if b = 0 then a else gcd b (a mod b)
  let lcm a b = (a * b) / (gcd a b)
  let num = fst
  let dom = snd
  let make n d =
    let divisor = gcd n d in
    n / divisor, d / divisor
  let neg r = make (~-(num r)) (dom r)
  let add r1 r2 =
    let lcm_doms = lcm (dom r1) (dom r2) in
    let r1_multiplier = lcm_doms / (dom r1) in
    let r2_multiplier = lcm_doms / (dom r2) in
    let n1 = num r1 * r1_multiplier in
    let n2 = num r2 * r2_multiplier in
    make (n1 + n2) lcm_doms
  let sub r1 r2 = add r1 (neg r2)
  let recip r = make (dom r) (num r)
  let mul r1 r2 = make (num r1 * num r2) (dom r1 * dom r2)
  let div r1 r2 = mul r1 (recip r2)
  let to_int_opt r =
    if (num r) mod (dom r) = 0 then
      Some (num r / dom r)
    else
      None
  let ( / ) = div
  let ( * ) = mul
  let ( + ) = add
  let ( - ) = sub
end

let opposite_corners (c1, c2) =
  let open Coord in
  let x1 = c1.x in
  let y1 = c1.y in
  let x2 = c2.x in
  let y2 = c2.y in
  
  let xc = Rat.make (x1 + x2) 2 in
  let yc = Rat.make (y1 + y2) 2 in

  let xd = Rat.make (x1 - x2) 2 in
  let yd = Rat.make (y1 - y2) 2 in

  let x3 = Rat.(xc - yd |> to_int_opt) in
  let y3 = Rat.(yc + xd |> to_int_opt) in

  let x4 = Rat.(xc + yd |> to_int_opt) in
  let y4 = Rat.(yc - xd |> to_int_opt) in

  match x3, y3, x4, y4 with
  | Some x3, Some y3, Some x4, Some y4 -> Some ({x = x3; y = y3}, {x = x4; y = y4})
  | _ -> None

module CoordPairSet = Set.Make(CoordPair)

let tree_coords grid =
  let f i = function
    | Tree -> Some i
    | Ground -> None
  in
  grid
  |> mapi (fun i r ->
      filter_mapi f r
      |> map (fun x ->
          Coord.{x = x; y = i}))
  |> flatten

let part_2 grid =
  let rec aux acc set =
    let open CoordPairSet in
    match choose_opt set with
    | None -> acc
    | Some e ->
      let set' = remove e set in
      match opposite_corners e with
      | Some pair ->
        if mem pair set' then
          aux (acc + 1) (set' |> remove pair)
        else
          aux acc set'
      | None -> aux acc set'
  in
  grid
  |> tree_coords
  |> combo2
  |> CoordPairSet.of_list
  |> aux 0

let () =
  let input = read_input "input" in

  input |> part_1 |> Printf.printf "%i\n";
  input |> part_2 |> Printf.printf "%i\n"
