open List

let ( >> ) f g x = g @@ f x

let read_input fname =
  In_channel.with_open_text fname In_channel.input_lines
  |> map int_of_string

module SuppliesMap = Map.Make(Int)
let inc_cnt = function | None -> Some 1 | Some x -> Some (x + 1)

let part_1 =
  fold_left (fun m x -> SuppliesMap.update x inc_cnt m) SuppliesMap.empty
  >> SuppliesMap.to_list
  >> sort (fun x y -> Int.compare (snd y) (snd x))
  >> take 3
  >> map fst
  >> fold_left ( * ) 1

let part_2 =
  fold_left (fun m x -> SuppliesMap.update x inc_cnt m) SuppliesMap.empty
  >> SuppliesMap.to_list
  >> sort (fun x y -> Int.compare (snd x) (snd y))
  >> take 3
  >> map fst
  >> fold_left ( * ) 1
  
let () =
  let input = read_input "input" in
  
  input
  |> part_1
  |> Printf.printf "part 1: %i\n";

  input
  |> part_2
  |> Printf.printf "part 2: %i\n"
  

