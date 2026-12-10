open Core

module Pos = struct
  module T = struct
    type t = int * int [@@deriving compare, hash, sexp]
  end

  include T
  include Comparable.Make (T)
  include Hashable.Make (T)
end

let chunk_by l ~f =
  let rec inner' cur l =
    match l with
    | [] -> [ cur ]
    | x :: xs -> if f x then cur :: inner' [] xs else inner' (cur @ [ x ]) xs
  in
  inner' [] l

let regions =
  let lines = In_channel.with_file "10/input.txt" ~f:In_channel.input_lines in
  lines
  |> chunk_by ~f:String.is_empty
  |> List.map ~f:(fun lines ->
      lines |> List.map ~f:String.to_array |> Array.of_list)

let at (x, y) grid =
  match grid.(y) with
  | exception Invalid_argument _ -> None
  | row -> (
      match row.(x) with exception Invalid_argument _ -> None | c -> Some c)

let shortest_path grid start =
  let pq =
    Pairing_heap.create ~cmp:(fun (a, _, _) (b, _, _) -> compare a b) ()
  in
  let seen = Hash_set.create (module Pos) in
  let rec inner' pq =
    match Pairing_heap.pop pq with
    | Some (c, x, y) -> (
        match at (x, y) grid with
        | Some 'S' -> c
        | Some '@' | Some '.' ->
            if Hash_set.mem seen (x, y) then inner' pq
            else (
              Hash_set.add seen (x, y);
              Pairing_heap.add pq (c + 1, x - 1, y);
              Pairing_heap.add pq (c + 1, x + 1, y);
              Pairing_heap.add pq (c + 1, x, y - 1);
              Pairing_heap.add pq (c + 1, x, y + 1);
              inner' pq)
        | _ -> inner' pq)
    | None -> -1
  in
  Pairing_heap.add pq (0, fst start, snd start);
  inner' pq

let robots grid =
  grid |> Array.to_sequence
  |> Sequence.mapi ~f:(fun y row ->
      row |> Array.to_sequence
      |> Sequence.filter_mapi ~f:(fun x ch ->
          if Char.equal ch '@' then Some (x, y) else None))
  |> Sequence.concat

let () =
  let total =
    regions |> List.map ~f:(fun grid -> robots grid
      |> Sequence.map ~f:(shortest_path grid) |> Sequence.fold ~init:0 ~f:( + ))
    |> List.fold ~init:1 ~f:( * )
  in
  Printf.printf "%d\n" total
