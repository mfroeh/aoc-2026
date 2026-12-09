let rows, cols, board =
  let lines = In_channel.with_open_bin "09/input.txt" In_channel.input_lines in
  let rows, cols = (List.length lines, String.length (List.hd lines)) in
  (rows, cols, Array.of_list lines)

let at (x, y) =
  match board.(y) with
  | exception Invalid_argument _ -> None
  | row -> (
      match row.[x] with exception Invalid_argument _ -> None | c -> Some c)

let damaged =
  board |> Array.to_seqi
  |> Seq.map (fun (y, row) ->
      Seq.ints 0
      |> Seq.take_while (( > ) cols)
      |> Seq.filter_map (fun x -> if row.[x] = '.' then Some (x, y) else None))
  |> Seq.concat

let open_below tile =
  match tile with Some '7' | Some 'F' | Some '|' -> true | _ -> false

let open_above tile =
  match tile with Some 'L' | Some 'J' | Some '|' -> true | _ -> false

let open_left tile =
  match tile with Some '7' | Some 'J' | Some '-' -> true | _ -> false

let open_right tile =
  match tile with Some 'F' | Some 'L' | Some '-' -> true | _ -> false

let closed_below tile = if tile = Some '.' then false else not (open_below tile)
let closed_above tile = if tile = Some '.' then false else not (open_above tile)
let closed_left tile = if tile = Some '.' then false else not (open_left tile)
let closed_right tile = if tile = Some '.' then false else not (open_right tile)

let deduce_one (x, y) =
  assert (board.(y).[x] = '.');
  let left = at (x - 1, y) in
  let above = at (x, y - 1) in
  let right = at (x + 1, y) in
  let below = at (x, y + 1) in

  if
    (closed_right left && closed_below above)
    || (open_left right && open_above below)
  then Some 'F'
  else if
    (closed_left right && closed_below above)
    || (open_right left && open_above below)
  then Some '7'
  else if
    (closed_left right && closed_above below)
    || (open_right left && open_below above)
  then Some 'J'
  else if
    (closed_right left && closed_above below)
    || (open_left right && open_below above)
  then Some 'L'
  else if
    (open_right left && open_left right)
    || (closed_below above && closed_above below)
  then Some '-'
  else if
    (open_below above && open_above below)
    || (closed_right left && closed_left right)
  then Some '|'
  else None

let rec deduce () =
  let deductions =
    damaged
    |> Seq.filter_map (fun pos ->
        deduce_one pos |> Option.map (fun ch -> (pos, ch)))
    |> List.of_seq
  in
  match deductions with
  | [] -> board
  | ds ->
      ds
      |> List.iter (fun ((x, y), ch) ->
          let old = board.(y) in
          let row =
            String.sub old 0 x ^ String.make 1 ch
            ^ String.sub old (x + 1) (String.length old - x - 1)
          in
          Array.set board y row);
      deduce ()

let cost (x, y) =
  let tile =
    match at (x, y) |> Option.get with
    | '|' -> 2
    | '-' -> 3
    | 'F' -> 5
    | '7' -> 7
    | 'L' -> 11
    | 'J' -> 13
    | _ -> 0
  in
  tile * (1 + y + (1000 * x))

let () =
  let board = deduce () in
  let total_cost =
    board
    |> Array.mapi (fun y row ->
        row |> String.to_seqi
        |> Seq.map (fun (x, _) -> cost (x, y))
        |> Seq.fold_left ( + ) 0)
    |> Array.fold_left ( + ) 0
  in
  board |> Array.iter (fun row -> print_endline row);
  Printf.printf "%d\n" total_cost
