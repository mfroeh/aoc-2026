type hint =
  | Exact of int * int
  | Offset of int * int * string
  | Between of string * string
[@@deriving show]

let r = Re.Perl.re "^(\\w+) is (.+)" |> Re.compile
let at = Re.Perl.re "at (-?\\d+),(-?\\d+)" |> Re.compile
let from = Re.Perl.re "([+-]\\d+),([+-]\\d+) from (\\w+)" |> Re.compile
let between = Re.Perl.re "between (\\w+) and (\\w+)" |> Re.compile

let parse_at hint =
  Re.exec_opt at hint
  |> Option.map (fun m ->
      Exact
        (Re.Group.get m 1 |> int_of_string, Re.Group.get m 2 |> int_of_string))

let parse_from hint =
  Re.exec_opt from hint
  |> Option.map (fun m ->
      Offset
        ( Re.Group.get m 1 |> int_of_string,
          Re.Group.get m 2 |> int_of_string,
          Re.Group.get m 3 ))

let parse_between hint =
  Re.exec_opt between hint
  |> Option.map (fun m -> Between (Re.Group.get m 1, Re.Group.get m 2))

let parse hint =
  [ parse_at hint; parse_from hint; parse_between hint ]
  |> List.find_map (fun h -> h)
  |> Option.get

let hints =
  let hints = Hashtbl.create ~random:false 8192 in
  In_channel.with_open_bin "07/input.txt" In_channel.input_lines
  |> List.iter (fun line ->
      let m = Re.exec r line in
      let node = Re.Group.get m 1 in
      let hint = parse (Re.Group.get m 2) in
      match Hashtbl.find hints node with
      | existing -> Hashtbl.replace hints node (hint :: existing)
      | exception Not_found -> Hashtbl.add hints node [ hint ]);
  hints

let zip a b =
  match (a, b) with
  | None, _ -> None
  | _, None -> None
  | Some a, Some b -> Some (a, b)

let eval node =
  let memo = Hashtbl.create ~random:false 8192 in
  let rec eval' node =
    let eval_hint hint =
      match hint with
      | Exact (x, y) -> Some (x, y)
      | Offset (dx, dy, a) ->
          eval' a |> Option.map (fun (x, y) -> (x + dx, y + dy))
      | Between (a, b) ->
          zip (eval' a) (eval' b)
          |> Option.map (fun ((x, y), (xx, yy)) -> ((x + xx) / 2, (y + yy) / 2))
    in
    if Hashtbl.mem memo node then Hashtbl.find memo node
    else
      let hints = Hashtbl.find hints node in
      let res = hints |> List.map eval_hint |> List.find_map (fun x -> x) in
      Hashtbl.add memo node res;
      res
  in
  eval' node

let () =
  let pos = eval "SHOVEL" |> Option.get in
  Printf.printf "%d,%d\n" (fst pos) (snd pos)
