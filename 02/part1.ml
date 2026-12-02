let id_of_char ch =
  match ch with
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> raise (Failure (Printf.sprintf "unexpected char: '%ch'" ch))

let dist a b = if a < b then b - a else 6 - (a - b)

let () =
  In_channel.with_open_bin "02/input.txt" In_channel.input_line
  |> Option.get |> String.to_seq |> Seq.map id_of_char
  |> Seq.fold_left (fun (prev, sum) cur -> (cur, sum + dist prev cur)) (0, 0)
  |> snd |> string_of_int |> print_endline
