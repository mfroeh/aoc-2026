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

let oct v =
  let rec oct' v j =
    if v = 0 then 0 else (v mod 8 * j) + oct' (v / 8) (j * 10)
  in
  oct' v 1

let eval v inst =
  let int_of_digit ch = int_of_char ch - int_of_char '0' in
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

let rec search v seen instructions =
  if v > 9999 || Hashtbl.mem seen v then 0
  else (
    Hashtbl.add seen v ();
    instructions
    |> List.map (fun inst -> search (eval v inst) seen instructions)
    |> List.fold_left ( + ) v)

let instructions =
  In_channel.with_open_bin "05/input.txt" In_channel.input_line
  |> Option.get |> String.split_on_char ' ' |> List.map parse

module IntSet = Set.Make (Int)

let () =
  let seen = Hashtbl.create ~random:false 8192 in
  let sum = search 0 seen instructions in
  Printf.printf "%d\n" sum
