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

let rec center graph =
  match exterior graph with
  | [] -> Hashtbl.to_seq_keys graph |> List.of_seq |> List.hd
  | us ->
      us
      |> List.iter (fun u ->
          let vs = edges u |> StringSet.to_seq in
          Seq.iter (fun v -> remove_edge v u graph) vs;
          Hashtbl.remove graph u);
      center graph

let () = Printf.printf "%s\n" (center graph)
