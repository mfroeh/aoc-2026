open Core

let ( -- ) (a, b) n = (a - n, b - n)
let ( ++ ) (a, b) n = (a + n, b + n)
let ( @* ) (a, b) n = (min (a * n) (b * n), max (a * n) (b * n))

type conditional = LT of int | GT of int [@@deriving sexp]
type operand = Acc | Literal of int [@@deriving sexp]

type instruction =
  | Add of operand * operand * conditional option
  | Sub of operand * operand * conditional option
[@@deriving sexp]

let re_op = Re2.create_exn "acc = (acc|-?\\d+) ([+-]) (acc|-?\\d+)"
let re_conditional = Re2.create_exn "if acc ([<>]) (-?\\d+)"

let parse str =
  let inst =
    Re2.find_submatches_exn re_op str
    |> Array.map ~f:(fun x -> Option.value_exn x)
  in
  let cond =
    match Re2.find_submatches re_conditional str with
    | Error _ -> None
    | Ok res ->
        let operand = Int.of_string (Option.value_exn res.(2)) in
        let op = Option.value_exn res.(1) in
        if String.equal op "<" then Some (LT operand) else Some (GT operand)
  in
  match (inst.(1), inst.(2), inst.(3)) with
  | "acc", "-", n -> Sub (Acc, Literal (Int.of_string n), cond)
  | "acc", "+", n -> Add (Acc, Literal (Int.of_string n), cond)
  | n, "-", "acc" -> Sub (Literal (Int.of_string n), Acc, cond)
  | n, "+", "acc" -> Add (Literal (Int.of_string n), Acc, cond)
  | _ -> raise (Failure "unimplemented")

let apply_reverse inst cur =
  let cut cond inverse (a, b) =
    assert (a <= b);
    match (cond, inverse) with
    | LT m, true ->
        if a >= m then [ (a, b) ] else if b >= m then [ (m, b) ] else []
    | LT m, false ->
        if b < m then [ (a, b) ] else if a < m then [ (a, m - 1) ] else []
    | GT m, true ->
        if b <= m then [ (a, b) ] else if a <= m then [ (a, m) ] else []
    | GT m, false ->
        if a > m then [ (a, b) ] else if b > m then [ (m + 1, b) ] else []
  in

  match inst with
  | Add (Acc, Literal n, None) | Add (Literal n, Acc, None) -> [ cur -- n ]
  | Sub (Acc, Literal n, None) -> [ cur ++ n ]
  | Sub (Literal n, Acc, None) -> [ (cur -- n) @* -1 ]
  (* with condition *)
  | Add (Acc, Literal n, Some cond) | Add (Literal n, Acc, Some cond) ->
      cut cond true cur @ cut cond false (cur -- n)
  | Sub (Acc, Literal n, Some cond) ->
      cut cond true cur @ cut cond false (cur ++ n)
  | Sub (Literal n, Acc, Some cond) ->
      cut cond true cur @ cut cond false ((cur -- n) @* -1)
  | _ -> raise (Failure "unimplemented")

let merge intervals =
  let intervals =
    List.sort intervals ~compare:(fun (a, b) (c, d) -> compare a c)
  in
  let rec inner' (a, b) rest =
    match rest with
    | [] -> [ (a, b) ]
    | (c, d) :: xs ->
        if c <= b + 1 then inner' (a, max b d) xs
        else (a, b) :: inner' (c, d) xs
  in
  match intervals with [] -> [] | x :: xs -> inner' x xs

let rec expand level instructions =
  match instructions with
  | [] ->
      level
      |> List.map ~f:(fun (a, b) -> b - a + 1)
      |> List.fold_left ~init:0 ~f:( + )
  | inst :: rest ->
      let intervals =
        level |> List.map ~f:(apply_reverse inst) |> List.concat
      in
      expand (merge intervals) rest

let () =
  In_channel.with_file "11/input.txt" ~f:In_channel.input_lines
  |> List.map ~f:parse |> List.rev
  |> expand [ (2026, 2026) ]
  |> Printf.printf "%d\n"
