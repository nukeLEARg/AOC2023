open Core
open Advent

(*Part 1*)
let () =
  let lines = read_lines "./inputs/d2input.txt" in
  List.foldi lines ~init:0 ~f:(fun i acc line ->
    let gfilter = Re.Pcre.re {|\d+( green)|} |> Re.compile in
    let bfilter = Re.Pcre.re {|\d+( blue)|} |> Re.compile in
    let rfilter = Re.Pcre.re {|\d+( red)|} |> Re.compile in
    let gres =
      Re.matches gfilter line |> List.map ~f:split_first |> List.map ~f:int_of_string
    in
    let bres =
      Re.matches bfilter line |> List.map ~f:split_first |> List.map ~f:int_of_string
    in
    let rres =
      Re.matches rfilter line |> List.map ~f:split_first |> List.map ~f:int_of_string
    in
    let gmax =
      List.fold_left ~init:(List.hd_exn gres) ~f:(fun a b -> if a > b then a else b) gres
    in
    let bmax =
      List.fold_left ~init:(List.hd_exn bres) ~f:(fun a b -> if a > b then a else b) bres
    in
    let rmax =
      List.fold_left ~init:(List.hd_exn rres) ~f:(fun a b -> if a > b then a else b) rres
    in
    if gmax > 13 || bmax > 14 || rmax > 12 then acc else acc + i + 1)
  |> Printf.printf "\nResult: %i\n"
;;

(*Part 2*)
let () =
  let lines =
    Stdio.In_channel.with_file "./inputs/d2input.txt" ~f:(fun chan ->
      let x = In_channel.input_all chan in
      String.split_lines x)
  in
  List.fold lines ~init:0 ~f:(fun acc line ->
    let gfilter = Re.Pcre.re {|\d+( green)|} |> Re.compile in
    let bfilter = Re.Pcre.re {|\d+( blue)|} |> Re.compile in
    let rfilter = Re.Pcre.re {|\d+( red)|} |> Re.compile in
    let gres =
      Re.matches gfilter line |> List.map ~f:split_first |> List.map ~f:int_of_string
    in
    let bres =
      Re.matches bfilter line |> List.map ~f:split_first |> List.map ~f:int_of_string
    in
    let rres =
      Re.matches rfilter line |> List.map ~f:split_first |> List.map ~f:int_of_string
    in
    let gmax =
      List.fold_left ~init:(List.hd_exn gres) ~f:(fun a b -> if a > b then a else b) gres
    in
    let bmax =
      List.fold_left ~init:(List.hd_exn bres) ~f:(fun a b -> if a > b then a else b) bres
    in
    let rmax =
      List.fold_left ~init:(List.hd_exn rres) ~f:(fun a b -> if a > b then a else b) rres
    in
    let pow = gmax * bmax * rmax in
    acc + pow)
  |> Printf.printf "\nResult: %i\n"
;;
