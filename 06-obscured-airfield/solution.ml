let ( >> ) f g x = g @@ f x

let read_input fname =
  In_channel.with_open_text fname In_channel.input_lines

module IntSet = Set.Make(Int)
module IntMap = Map.Make(Int)

type conn = {src: int; conns: int list}

module Grid = struct
  type t = IntSet.t IntMap.t
  let add c g =
    let f cs = function
      | None -> Some (cs |> List.fold_left (fun acc x -> IntSet.add x acc) IntSet.empty)
      | Some s -> Some (cs |> List.fold_left (fun acc x -> IntSet.add x acc) s)
    in
    let g' = g |> IntMap.update c.src (f c.conns) in
    c.conns
    |> List.fold_left (fun acc x ->
        acc |> IntMap.update x IntSet.(function
            | None -> Some (empty |> add c.src)
            | Some s -> Some (s |> add c.src))) g'
      
  let remove x (g: t) =
    let conns = g |> IntMap.find x in
    IntSet.fold (fun e acc ->
        acc |> IntMap.update e (function
            | None -> None
            | Some set -> Some (set |> IntSet.remove x))) conns g
    |> IntMap.remove x

  let print g =
    g |> IntMap.iter (fun k v ->
        Printf.printf "%i:" k;
        v |> IntSet.iter (Printf.printf "%i ");
        print_newline ())
end

let build = List.fold_left (fun acc x -> Grid.add x acc) IntMap.empty

let decode line =
  let open String in
  match split_first ~sep:"-" line with
  | None -> failwith "invalid input"
  | Some (s, cs) ->
    {
      src = int_of_string s;
      conns = cs |> split_on_char ',' |> List.map int_of_string
    }

let rec loop graph = failwith "todo"

let part_1 input =
  let rec aux acc =
    match IntMap.cardinal acc with
    | 1 -> acc |> IntMap.choose |> fst
    | _ ->
      let acc' =
        IntMap.fold (fun k conns acc ->
            if IntSet.cardinal conns < 4
            then k::acc
            else acc) acc []
        |> List.fold_left (fun acc x ->
            acc |> Grid.remove x) acc
      in
      aux acc'
  in
  input |> List.map decode |> build |> aux
  
let () =
  let input = read_input "input" in
  input |> part_1 |> Printf.printf "%i"
