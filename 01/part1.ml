let lines = In_channel.with_open_bin "01/input.txt" In_channel.input_lines
let nums = List.map int_of_string lines
let counts = Hashtbl.create ~random:false 8192

let () =
  List.iter
    (fun n ->
      Hashtbl.find_opt counts n
      |> Option.map (fun x -> x + 1)
      |> Option.value ~default:1 |> Hashtbl.replace counts n)
    nums;
  (* Could use a binary heap here instead of sorting to likely be faster *)
  Hashtbl.to_seq counts |> List.of_seq
  |> List.sort (fun (k1, v1) (k2, v2) -> Int.compare v2 v1)
  |> List.take 3 |> List.map fst
  |> List.fold_left (fun prod x -> prod * x) 1
  |> string_of_int |> print_endline
