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

let rec max_by' max f list =
  match list with
  | [] -> max
  | x :: xs ->
      let max = if f x > snd max then (x, f x) else max in
      max_by' max f xs

let max_by f list =
  match list with [] -> None | x :: xs -> Some (max_by' (x, f x) f xs |> fst)

let rec ordered ~prev rest =
  match rest with
  | [] -> []
  | xs ->
      let max = max_by (dist prev) xs |> Option.get in
      let prefix = List.filter (( = ) max) xs in
      let suffix = List.filter (( <> ) max) xs in
      prefix @ ordered ~prev:max suffix

let () =
  In_channel.with_open_bin "02/input.txt" In_channel.input_line
  |> Option.get |> String.to_seq |> Seq.map id_of_char |> List.of_seq
  |> ordered ~prev:0
  |> List.fold_left (fun (prev, sum) cur -> (cur, sum + dist prev cur)) (0, 0)
  |> snd |> string_of_int |> print_endline
