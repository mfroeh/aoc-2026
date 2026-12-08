let seed, start, length =
  let lines =
    In_channel.with_open_bin "08/input.txt" In_channel.input_lines
    |> List.map (fun line -> List.nth (String.split_on_char ':' line) 1)
    |> List.map (fun s -> String.sub s 1 (String.length s - 1))
  in
  ( List.nth lines 0,
    List.nth lines 1 |> int_of_string,
    List.nth lines 2 |> int_of_string )

let rec reverse str =
  match str with
  | "" -> ""
  | str ->
      String.make 1 str.[String.length str - 1]
      ^ reverse (String.sub str 0 (String.length str - 1))

let rec build cur n =
  if String.length cur < start + length then
    let slice = String.sub cur (n - 1) n |> reverse in
    build (cur ^ slice) (n + 1)
  else cur

let () =
  let password = build seed 1 in
  String.sub password (start - 1) length |> print_endline
