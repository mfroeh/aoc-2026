open Core

module State = struct
  module T = struct
    type t = (int * int) list [@@deriving compare, hash, sexp]
  end

  include T
  include Comparable.Make (T)
  include Hashable.Make (T)
end

let ( ++ ) (a, b) (c, d) = (a + c, b + d)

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

let robots =
  regions
  |> List.map ~f:(fun grid ->
      grid.(1)
      |> Array.filter_mapi ~f:(fun x ch ->
          if Char.equal ch '@' then Some (x, 1) else None)
      |> List.of_array)

let goals =
  regions
  |> List.map ~f:(fun grid ->
      grid.(Array.length grid - 2)
      |> Array.filter_mapi ~f:(fun x ch ->
          if Char.equal ch 'S' then Some (x, Array.length grid - 2) else None)
      |> List.of_array)

let at grid (x, y) =
  match grid.(y) with
  | exception Invalid_argument _ -> None
  | row -> (
      match row.(x) with exception Invalid_argument _ -> None | c -> Some c)

let manhattan (ax, ay) (bx, by) = abs (ax - bx) + abs (ay - by)

let heuristic ps goals =
  List.zip_exn ps goals
  |> List.map ~f:(fun (a, b) -> manhattan a b)
  |> List.max_elt ~compare:Int.compare
  |> Option.value_exn

let shortest_path grid start goal =
  let open_list =
    Pairing_heap.create
      ~cmp:(fun (ag, ah, _) (bg, bh, _) -> compare (ag + ah) (bg + bh))
      ()
  in
  let closed_set = Hash_set.create (module State) in

  let s' positions dir =
    positions
    |> List.map ~f:(fun pos ->
        match at grid (pos ++ dir) with
        | Some '#' | None -> pos
        | _ -> pos ++ dir)
  in

  let rec inner' pq =
    match Pairing_heap.pop pq with
    | Some (g, h, s) ->
        (* Since our heuristic is consistent, the invariant: first visit = cheapest path holds. *)
        if Hash_set.mem closed_set s then inner' pq
        else (
          Hash_set.add closed_set s;
          if State.equal s goal then g
          else
            let successors =
              [ s' s (-1, 0); s' s (1, 0); s' s (0, -1); s' s (0, 1) ]
            in
            successors
            |> List.filter ~f:(fun s' -> not (Hash_set.mem closed_set s'))
            |> List.iter ~f:(fun s' ->
                Pairing_heap.add open_list (g + 1, heuristic s' goal, s'));
            inner' pq)
    | None -> -1
  in
  Pairing_heap.add open_list (0, heuristic start goal, start);
  inner' open_list

let () =
  let total =
    regions
    |> List.mapi ~f:(fun i grid ->
        shortest_path grid (List.nth_exn robots i) (List.nth_exn goals i))
    |> List.fold ~init:1 ~f:( * )
  in
  Printf.printf "%d\n" total
