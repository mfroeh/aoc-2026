let seed, start, length =
  let lines =
    In_channel.with_open_bin "08/input.txt" In_channel.input_lines
    |> List.map (fun line -> List.nth (String.split_on_char ':' line) 1)
    |> List.map (fun s -> String.sub s 1 (String.length s - 1))
  in
  ( List.nth lines 0,
    List.nth lines 1 |> int_of_string |> ( + ) (100000000000000 - 1),
    List.nth lines 2 |> int_of_string )

(** The start index (0-based) of the string produced in the n-th (1-based)
    iteration. **)
let prod_start n =
  if n <= 0 then 0 else String.length seed + (n * (n + 1) / 2) - n

(** The iteration (1-based) which produces index i (0-based). **)
let has_prod_idx i =
  let i = float_of_int i in
  let seed_len = String.length seed |> float_of_int in
  let n = -0.5 +. sqrt (0.25 +. (2.0 *. (i +. 1.0 -. seed_len))) in
  ceil n |> int_of_float

let rec reverse str =
  let len = String.length str in
  String.init len (fun i -> str.[len - 1 - i])

(** Builds the string produced in the n-th (1-based) iteration. **)
let build n =
  let memo = Hashtbl.create ~random:false 8192 in
  Hashtbl.add memo 0 seed;
  let rec b' n =
    match Hashtbl.find_opt memo n with
    | Some res -> res
    | None ->
        let lo, hi = (has_prod_idx (n - 1), has_prod_idx ((2 * n) - 1)) in
        let lo_off = n - 1 - prod_start lo in
        let full =
          Seq.ints lo
          |> Seq.take_while (( >= ) hi)
          |> Seq.map b' |> List.of_seq |> String.concat ""
        in
        let res = String.sub full lo_off n |> reverse in
        Hashtbl.add memo n res;
        res
  in
  b' n

let () =
  let n = has_prod_idx start in
  let start_offset = start - prod_start n in
  let str = build n in
  print_endline (String.sub str start_offset length)
