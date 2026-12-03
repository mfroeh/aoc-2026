let cartesian a b =
  List.map (fun a -> List.map (fun b -> (a, b)) b) a |> List.concat

let in_bounds grid (i, j) =
  i >= 0 && i < List.length grid && j >= 0 && j < List.length (List.hd grid)

let at grid (i, j) = List.nth (List.nth grid i) j
let off smaller larger = (fst larger - fst smaller, snd larger - snd smaller)

let filter_dir start dir f grid =
  let i, j = start in
  let di, dj = dir in
  let off n = (i + (di * n), j + (dj * n)) in
  Seq.ints 1 |> Seq.map off
  |> Seq.take_while (in_bounds grid)
  |> Seq.filter_map (fun pos -> if f (at grid pos) then Some pos else None)

let squares grid start =
  let is_tree ch = ch = '#' in
  if at grid start = '#' then
    let i, j = start in
    let right =
      filter_dir start (0, 1) is_tree grid |> Seq.map (off start) |> List.of_seq
    in
    let below =
      filter_dir start (1, 0) is_tree grid |> Seq.map (off start) |> List.of_seq
    in
    let pairs = cartesian right below in
    pairs
    |> List.filter (fun ((_, jj), (ii, _)) ->
        ii = jj && is_tree (at grid (i + ii, j + jj)))
    |> List.length
  else 0

let grid =
  In_channel.with_open_bin "03/input.txt" In_channel.input_lines
  |> List.map (fun row -> String.to_seq row |> List.of_seq)

let () =
  let squares =
    List.mapi
      (fun i row -> List.mapi (fun j ch -> squares grid (i, j)) row)
      grid
    |> List.concat |> List.fold_left (+) 0
  in
  Printf.printf "%d\n" squares
