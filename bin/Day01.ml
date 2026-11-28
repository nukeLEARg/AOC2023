open Core
open Advent

let () =
  let lines = read_lines "./inputs/d1input.txt" in
  List.fold lines ~init:0 ~f:(fun acc line ->
    let chars = String.to_list line in
    let numbers = List.filter chars ~f:Char.is_digit in
    let number =
      (Char.get_digit_exn (List.hd_exn numbers) * 10)
      + Char.get_digit_exn (List.last_exn numbers)
    in
    acc + number)
  |> Printf.printf "\nResult: %i\n"
;;
