
let ( >> ) f g x = g @@ f x

let read_input fname =
  In_channel.with_open_text fname In_channel.input_lines

module IntMap = Map.Make(Int)

let solve_barcode bc =  
  let indexes = bc
    |> String.to_seq
    |> List.of_seq
    |> List.filter_mapi (fun i ->
        function
        | '?' -> None
        | c -> Some (i , c))
  in
  let rec aux acc len xs =
    let open IntMap in
    match xs with
    | [] -> len
    | x::rest ->
      let idx = (fst x) mod len in
      match acc |> find_opt idx with
      | None -> aux (acc |> add idx (snd x)) len rest
      | Some c ->
        if c <> snd x then
          aux empty (len + 1) indexes
        else
          aux acc len rest
  in
  let min_length = indexes
    |> List.sort_uniq (fun (_, c1) (_, c2) ->
        Char.compare c1 c2)
    |> List.length
    |> Int.max 1
  in
  aux IntMap.empty min_length indexes

let part_1 =
  List.map solve_barcode
  >> List.fold_left ( + ) 0

let part_2 =
  List.fold_left ( ^ ) ""
  >> solve_barcode

let () =
  let input = read_input "input" in

  input |> part_1 |> Printf.printf "part 1: %i\n";
  input |> part_2 |> Printf.printf "part 2: %i\n";
  
