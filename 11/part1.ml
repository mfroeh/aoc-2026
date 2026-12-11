open Core

type conditional = LT of int | GT of int
type operand = Acc | Literal of int

type instruction =
  | Add of operand * operand * conditional option
  | Sub of operand * operand * conditional option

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

let eval acc inst =
  let n_or_acc n condition =
    match condition with
    | Some (LT m) -> if acc < m then n else acc
    | Some (GT m) -> if acc > m then n else acc
    | None -> n
  in
  match inst with
  | Add (Acc, Literal n, cond) -> n_or_acc (acc + n) cond
  | Sub (Acc, Literal n, cond) -> n_or_acc (acc - n) cond
  | Add (Literal n, Acc, cond) -> n_or_acc (n + acc) cond
  | Sub (Literal n, Acc, cond) -> n_or_acc (n - acc) cond
  | _ -> raise (Failure "unimplemented")

let () =
  let res =
    In_channel.with_file "11/input.txt" ~f:In_channel.input_lines
    |> List.map ~f:parse
    |> List.fold_left ~init:2026 ~f:eval
  in
  Printf.printf "%d\n" res
