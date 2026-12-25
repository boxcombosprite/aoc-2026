(* way to get all subsets <= cardinality 3 *)
(* dispatch on instruction *)
(*  *)

let ( >> ) f g x = g @@ f x

let read_input fname =
  match In_channel.with_open_text fname In_channel.input_line with
  | None -> failwith "bad input"
  | Some s -> s |> String.split_on_char ' '

type display = int

type instruction =
  | Append of int
  | Multiply of int
  | Divide of int
  | Replace of int * int
  | Octal
  | Backspace

let decode s =
  let s' = String.(s |> drop_first 1 |> drop_last 1) in
  match s' with
  | "oct" -> Octal
  | "bksp" -> Backspace
  | _ ->
    match String.cut_first 1 s' with
    | ("*", s'') -> Multiply (int_of_string s'')
    | ("/", s'') -> Divide (int_of_string s'')
    | _ ->
      match String.split_first ~sep:"->" s' with
      | Some (a, b) -> Replace (int_of_string a, int_of_string b)
      | None -> Append (int_of_string s')

let append x = function
  | 0 -> x
  | v -> (string_of_int v) ^ (string_of_int x) |> int_of_string

let replace a b =
  string_of_int
  >> String.replace_all ~sub:(string_of_int a) ~by:(string_of_int b)
  >> int_of_string

let octal =
  Printf.sprintf "%o" >> int_of_string

let backspace v =
  let s =
    string_of_int v
    |> String.drop_last 1
  in
  match s with
  | "" -> 0
  | _ -> int_of_string s

let exec v = function
  | Append x -> v |> append x
  | Multiply x -> v * x
  | Divide x -> v / x
  | Replace (a, b) -> v |> replace a b
  | Octal -> octal v
  | Backspace -> backspace v

let run = List.fold_left exec 0

module IntSet = Set.Make(Int)

let rec strings c l =
  let open List in
  match c with
  | _ when c < 0 -> invalid_arg "count must be nonnegative"
  | 0 -> [[]]
  | _ ->
    let prev = strings (c - 1) l in
    let f acc x =
      acc @ (prev |> map (cons x))
    in
    l |> fold_left f []

let possible_results c =
  let open IntSet in
  let rec aux acc v = function
    | [] -> acc
    | x::rest ->
      let v' = exec v x in
      aux (acc |> add v') v' rest
  in
  strings c
  >> List.fold_left (fun acc -> aux acc 0) empty

let part_1 input =
  let open List in
  input
  |> map decode
  |> possible_results 3
  |> (fun set -> IntSet.fold (+) set 0)

let part_2 input =
  let open List in
  let instrs = input |> map decode in
  let rec loop acc v =
    let f acc i =
      let open IntSet in
      let result = exec v i in
      if result > 9999 || result = v || mem result acc
      then acc
      else
        acc
        |> add result
        |> (fun set -> loop set result)
    in
    instrs |> fold_left f acc
  in
  loop IntSet.empty 0
  |> (fun set -> IntSet.fold (+) set 0)

let () =
  let open List in 
  let instrs = read_input "input" in

  Printf.printf "part 1: %i\n" @@ part_1 instrs;
  Printf.printf "part 2: %i\n" @@ part_2 instrs
    
