let rows grid = List.length grid
let cols grid = List.length (List.hd grid)
let in_bounds grid (i, j) = i >= 0 && i < rows grid && j >= 0 && j < cols grid

let at grid (i, j) =
  if in_bounds grid (i, j) then Some (List.nth (List.nth grid i) j) else None

let is_square grid start dir =
  let i, j = start in
  let di, dj = dir in
  let tright = (i + di, j + dj) in
  let bright = (fst tright + dj, snd tright - di) in
  let bleft = (fst bright - di, snd bright - dj) in
  [ tright; bright; bleft ] |> List.for_all (fun p -> at grid p = Some '#')

let squares grid trees start =
  let i, j = start in
  trees
  |> List.map (fun (ii, jj) -> (ii - i, jj - j))
  |> List.filter (fun (di, dj) -> di >= 0 && dj > 0)
  |> List.filter (is_square grid start)
  |> List.length

let grid =
  In_channel.with_open_bin "03/input.txt" In_channel.input_lines
  |> List.map (fun row -> String.to_seq row |> List.of_seq)

let trees =
  grid
  |> List.mapi (fun i row ->
      List.mapi (fun j ch -> if ch = '#' then Some (i, j) else None) row)
  |> List.concat
  |> List.filter_map (fun x -> x)

let () =
  let squares =
    trees |> List.map (squares grid trees) |> List.fold_left ( + ) 0
  in
  Printf.printf "%d\n" squares
