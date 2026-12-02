let read_input fname =
  match In_channel.with_open_text fname In_channel.input_line with
  | None -> failwith "bad input"
  | Some s -> s

let part_1 program =
  let open Seq in
  let rec aux acc prg map =
    match prg () with
    | Nil -> acc
    | Cons(target, prg') ->
       let steps = match find_index ((=) target) map with
         | None -> failwith "bad input"
         | Some x -> x + 1
       in
       aux (acc + steps) prg' (drop steps map)
  in
  let map = String.to_seq "roygbv" |> cycle in
  let program_seq = String.to_seq program in
  aux 0 program_seq (map |> drop 1)

let part_2 program =
  let open List in
  let dist = String.index "oygbvr" in
  program
  |> String.to_seq
  |> of_seq
  |> sort (fun x y -> Int.compare (dist y) (dist x))
  |> map String.of_char
  |> fold_left (^) ""
  |> part_1

let () =
  let input = read_input "input" in

  input |> part_1 |> Printf.printf "part 1: %i\n";
  input |> part_2 |> Printf.printf "part 2: %i\n"
