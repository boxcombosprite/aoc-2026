open List

let ( >> ) f g x = g @@ f x

let read_input fname =
  In_channel.with_open_text fname In_channel.input_lines
  |> map int_of_string

type ct = { id: int; count: int; }

let f state x =
  match state with
  | [] -> [{id = x; count = 1}]
  | cur::rest ->
     if cur.id = x then
       {cur with count = cur.count + 1}::rest
     else
       {id = x; count = 1}::state
  
let part_1 =
  sort Int.compare
  >> fold_left f []
  >> sort (fun x y -> Int.compare y.count x.count)
  >> take 3
  >> map (fun x -> x.id)
  >> fold_left ( * ) 1

let part_2 =
  sort Int.compare
  >> fold_left f []
  >> sort (fun x y -> Int.compare x.count y.count)
  >> take 3
  >> map (fun x -> x.id)
  >> fold_left ( * ) 1

let () =
  let input = read_input "input" in
  
  input
  |> part_1
  |> Printf.printf "part 1: %i\n";

  input
  |> part_2
  |> Printf.printf "part 2: %i\n"
  

