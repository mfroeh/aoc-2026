module StringSet = Set.Make (String)

let add_edge u v graph =
  match Hashtbl.find graph u with
  | vs -> Hashtbl.replace graph u (StringSet.add v vs)
  | exception Not_found -> Hashtbl.add graph u (StringSet.singleton v)

let remove_edge u v graph =
  match Hashtbl.find graph u with
  | vs -> Hashtbl.replace graph u (StringSet.remove v vs)
  | exception Not_found -> ()

let graph =
  let graph = Hashtbl.create ~random:false 8192 in
  In_channel.with_open_bin "06/input.txt" In_channel.input_lines
  |> List.iter (fun l ->
      match String.split_on_char '-' l with
      | [ u; vs ] ->
          String.split_on_char ',' vs
          |> List.iter (fun v ->
              add_edge u v graph;
              add_edge v u graph)
      | _ -> raise (Failure "invalid argument"));
  graph

let edges u = Hashtbl.find graph u
let deg u = edges u |> StringSet.cardinal

let rec exterior graph =
  let rec inner' seen u =
    edges u |> StringSet.to_seq
    |> Seq.find (fun v -> deg v >= 2 && deg v <= 3 && not (List.mem v seen))
    |> Option.map (fun v -> inner' (seen @ [ u ]) v)
    |> Option.value ~default:(seen @ [ u ])
  in
  Hashtbl.to_seq_keys graph
  |> Seq.find (fun u -> deg u == 2)
  |> Option.map (inner' [])
  |> Option.value ~default:[]

let unique xs =
  let rec inner' cur xs =
    match xs with
    | [] -> cur
    | x :: xs ->
        if List.mem x cur then inner' cur xs else inner' (cur @ [ x ]) xs
  in
  inner' [] xs

let rec iter graph =
  let rec inner' level =
    let vs =
      level
      |> List.map (fun u ->
          let vs = edges u |> StringSet.to_list in
          List.iter (fun v -> remove_edge v u graph) vs;
          Hashtbl.remove graph u;
          vs)
      |> List.concat |> unique
    in
    let next = vs |> List.filter (fun v -> Hashtbl.mem graph v) in
    if List.is_empty next then [ level ] else [ level ] @ inner' next
  in
  inner' (exterior graph)

let enumerate grid =
  let enumerate' level (x, y) =
    let side = (level |> List.length) / 4 in
    let slice lo hi l = l |> List.drop lo |> List.take (hi - lo) in
    let right =
      level |> slice 0 side |> List.mapi (fun dx u -> (x + dx, y, u))
    in
    let down =
      level
      |> slice side (2 * side)
      |> List.mapi (fun dy u -> (x + side, y + dy, u))
    in
    let left =
      level
      |> slice (2 * side) (3 * side)
      |> List.mapi (fun dx u -> (x + side - dx, y + side, u))
    in
    let up =
      level
      |> slice (3 * side) (4 * side)
      |> List.mapi (fun dy u -> (x, y + side - dy, u))
    in
    right @ down @ left @ up
  in
  grid |> List.mapi (fun i level -> enumerate' level (i, i)) |> List.concat

let ( @+ ) a b = (fst a +. fst b, snd a +. snd b)
let ( @- ) a b = (fst a -. fst b, snd a -. snd b)
let ( @/ ) a b = (fst a /. fst b, snd a /. snd b)
let ( @* ) a b = (fst a *. fst b, snd a *. snd b)

let () =
  let grid = iter graph |> enumerate in
  let idx u =
    grid
    |> List.find_map (fun (x, y, v) -> if v = u then Some (x, y) else None)
    |> Option.map (fun (x, y) -> (float_of_int x, float_of_int y))
    |> Option.get
  in
  let p1 = (47.0, 30.0) in
  let p2 = (29.0, 59.0) in
  (* Unscaled vector from 1 -> 2 *)
  let v1_2 = idx "2" @- idx "1" in
  let factor = (p2 @- p1) @/ v1_2 in
  (* Unscaled vector from 1 -> 2026 *)
  let v1_2026 = idx "2026" @- idx "1" in
  let p2026 = p1 @+ v1_2026 @* factor in
  Printf.printf "%f, %f\n" (fst p2026) (snd p2026)
