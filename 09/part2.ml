let rows, cols, board =
  let lines = In_channel.with_open_bin "09/input.txt" In_channel.input_lines in
  let rows, cols = (List.length lines, String.length (List.hd lines)) in
  (rows, cols, Array.of_list lines)

let at (x, y) =
  match board.(y) with
  | exception Invalid_argument _ -> None
  | row -> (
      match row.[x] with exception Invalid_argument _ -> None | c -> Some c)

let set (x, y) ch =
  let old = board.(y) in
  let row =
    String.sub old 0 x ^ String.make 1 ch
    ^ String.sub old (x + 1) (String.length old - x - 1)
  in
  Array.set board y row

let damaged =
  board |> Array.to_seqi
  |> Seq.map (fun (y, row) ->
      Seq.ints 0
      |> Seq.take_while (( > ) cols)
      |> Seq.filter_map (fun x -> if row.[x] = '.' then Some (x, y) else None))
  |> Seq.concat

let open_below ?(strict = true) tile =
  match tile with
  | Some '7' | Some 'F' | Some '|' -> true
  | Some '.' -> not strict
  | _ -> false

let open_above ?(strict = true) tile =
  match tile with
  | Some 'L' | Some 'J' | Some '|' -> true
  | Some '.' -> not strict
  | _ -> false

let open_left ?(strict = true) tile =
  match tile with
  | Some '7' | Some 'J' | Some '-' -> true
  | Some '.' -> not strict
  | _ -> false

let open_right ?(strict = true) tile =
  match tile with
  | Some 'F' | Some 'L' | Some '-' -> true
  | Some '.' -> not strict
  | _ -> false

let closed_below tile = if tile = Some '.' then false else not (open_below tile)
let closed_above tile = if tile = Some '.' then false else not (open_above tile)
let closed_left tile = if tile = Some '.' then false else not (open_left tile)
let closed_right tile = if tile = Some '.' then false else not (open_right tile)

let strict_deduce_one (x, y) =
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

let fits (x, y) ch =
  assert (board.(y).[x] = '.');
  let left = at (x - 1, y) in
  let above = at (x, y - 1) in
  let right = at (x + 1, y) in
  let below = at (x, y + 1) in
  match (ch, left, above, right, below) with
  | ( '|',
      (None | Some '#' | Some '.' | Some '|' | Some '7' | Some 'J'),
      (Some '.' | Some '|' | Some '7' | Some 'F'),
      (None | Some '#' | Some '.' | Some '|' | Some 'F' | Some 'L'),
      (Some '.' | Some '|' | Some 'L' | Some 'J') ) ->
      true
  | ( '-',
      (Some '.' | Some '-' | Some 'F' | Some 'L'),
      (None | Some '#' | Some '.' | Some '-' | Some 'L' | Some 'J'),
      (Some '.' | Some '-' | Some '7' | Some 'J'),
      (None | Some '#' | Some '.' | Some '-' | Some 'F' | Some '7') ) ->
      true
  | ( 'F',
      (None | Some '#' | Some '.' | Some '|' | Some '7' | Some 'J'),
      (None | Some '#' | Some '.' | Some '-' | Some 'L' | Some 'J'),
      (Some '.' | Some '-' | Some '7' | Some 'J'),
      (Some '.' | Some '|' | Some 'L' | Some 'J') ) ->
      true
  | ( '7',
      (Some '.' | Some '-' | Some 'F' | Some 'L'),
      (None | Some '#' | Some '.' | Some '-' | Some 'L' | Some 'J'),
      (None | Some '#' | Some '.' | Some '|' | Some 'F' | Some 'L'),
      (Some '.' | Some '|' | Some 'L' | Some 'J') ) ->
      true
  | ( 'L',
      (None | Some '#' | Some '.' | Some '|' | Some '7' | Some 'J'),
      (Some '.' | Some '|' | Some '7' | Some 'F'),
      (Some '.' | Some '-' | Some '7' | Some 'J'),
      (None | Some '#' | Some '.' | Some '-' | Some 'F' | Some '7') ) ->
      true
  | ( 'J',
      (Some '.' | Some '-' | Some 'F' | Some 'L'),
      (Some '.' | Some '|' | Some '7' | Some 'F'),
      (None | Some '#' | Some '.' | Some '|' | Some 'F' | Some 'L'),
      (None | Some '#' | Some '.' | Some '-' | Some 'F' | Some '7') ) ->
      true
  | _ -> false

let cycle (x, y) =
  let visited = Hashtbl.create ~random:false 2048 in
  let rec cycle' (x, y) (px, py) =
    match Hashtbl.find_opt visited (x, y, px, py) with
    | Some p -> true
    | None -> (
        match at (x, y) with
        | None | Some '.' -> false
        | Some ch ->
            Hashtbl.add visited (x, y, px, py) ();
            let a, b =
              match ch with
              | '|' -> ((x, y + 1), (x, y - 1))
              | '-' -> ((x - 1, y), (x + 1, y))
              | 'F' -> ((x + 1, y), (x, y + 1))
              | '7' -> ((x - 1, y), (x, y + 1))
              | 'L' -> ((x + 1, y), (x, y - 1))
              | 'J' -> ((x - 1, y), (x, y - 1))
              | _ -> raise (Failure "Invalid")
            in
            (if a <> (px, py) then cycle' a (x, y) else false)
            || if b <> (px, py) then cycle' b (x, y) else false)
  in
  cycle' (x, y) (-1, -1)

let rec deduce_bt damaged =
  match damaged with
  | [] -> true
  | (x, y) :: xs ->
      [ '|'; '-'; 'F'; '7'; 'L'; 'J' ]
      |> List.filter (fits (x, y))
      |> List.find_opt (fun ch ->
          set (x, y) ch;
          if cycle (x, y) && List.length xs > 0 then (
            set (x, y) '.';
            false)
          else if deduce_bt xs then true
          else (
            set (x, y) '.';
            false))
      |> Option.is_some

let deduce_all =
  let stop = ref false in
  while not !stop do
    let deduced =
      damaged
      |> Seq.filter_map (fun pos ->
          strict_deduce_one pos |> Option.map (fun ch -> (pos, ch)))
      |> List.of_seq
    in
    deduced |> List.iter (fun ((x, y), ch) -> set (x, y) ch);
    stop := List.is_empty deduced
  done;
  deduce_bt (List.of_seq damaged)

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
