let barcodes = In_channel.with_open_bin "04/input.txt" In_channel.input_lines

let instructable i len bc =
  let rec inner' cur i len bc =
    match (cur, bc.[i]) with
    | exception Invalid_argument _ -> true
    | _, '?' -> inner' cur (i + len) len bc
    | None, ch -> inner' (Some ch) (i + len) len bc
    | Some a, ch -> if a <> ch then false else inner' cur (i + len) len bc
  in
  inner' None i len bc

let program_exists len bc =
  Seq.ints 0
  |> Seq.take_while (( > ) len)
  |> Seq.for_all (fun i -> instructable i len bc)

let program_len bc =
  Seq.ints 1
  |> Seq.take_while (( >= ) (String.length bc))
  |> Seq.find (fun len -> program_exists len bc)
  |> Option.get

let () =
  let res = barcodes |> List.map program_len |> List.fold_left ( + ) 0 in
  Printf.printf "%d\n" res
