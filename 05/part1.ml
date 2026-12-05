type instruction =
  | Digit of char
  | Mul of char
  | Div of char
  | Subst of char * char
  | Oct
  | Bksp

let parse str =
  let str = String.sub str 1 (String.length str - 2) in
  match str with
  | "bksp" -> Bksp
  | "oct" -> Oct
  | str -> (
      match String.to_seq str |> List.of_seq with
      | [ d ] -> Digit d
      | [ op; d ] -> if op == '*' then Mul d else Div d
      | [ f; _; _; t ] -> Subst (f, t)
      | _ -> raise (Failure "not implemented"))

(** k length permutations, but we allow drawing the same item up to k times **)
let permutations k l =
  let rec inner' cur choices =
    if List.length cur = k then [ cur ]
    else
      choices
      |> List.mapi (fun i x -> inner' (cur @ [ x ]) choices)
      |> List.concat
  in
  inner' [] l

let oct v =
  let rec oct' v j =
    if v = 0 then 0 else (v mod 8 * j) + oct' (v / 8) (j * 10)
  in
  oct' v 1

let eval insts =
  let int_of_digit ch = int_of_char ch - int_of_char '0' in
  let eval' v inst =
    match inst with
    | Digit d -> (v * 10) + int_of_digit d
    | Mul f -> int_of_digit f * v
    | Div d -> v / int_of_digit d
    | Subst (f, t) ->
        string_of_int v
        |> String.map (fun ch -> if ch = f then t else ch)
        |> int_of_string
    | Oct -> oct v
    | Bksp -> v / 10
  in
  insts |> List.fold_left (fun acc inst -> eval' acc inst) 0

let instructions =
  In_channel.with_open_bin "05/input.txt" In_channel.input_line
  |> Option.get |> String.split_on_char ' ' |> List.map parse

module IntSet = Set.Make (Int)

let () =
  let instruction_permutations =
    [
      permutations 1 instructions;
      permutations 2 instructions;
      permutations 3 instructions;
    ]
    |> List.concat
  in
  let results = List.map eval instruction_permutations |> IntSet.of_list in
  let sum = results |> IntSet.to_seq |> Seq.fold_left ( + ) 0 in
  Printf.printf "%d\n" sum;
  Printf.printf "[";
  results |> IntSet.to_list |> List.iter (fun d -> Printf.printf "%d," d);
  Printf.printf "]\n";
