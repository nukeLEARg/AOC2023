open Core
open Advent

let () =
  let lines = read_lines "./inputs/d4input.txt" in
  let winning_nums =
    List.map lines ~f:(fun line ->
      String.split line ~on:':'
      |> List.last_exn
      |> String.split ~on:'|'
      |> List.hd_exn
      |> Re.matches num_filter
      |> List.map ~f:int_of_string)
  in
  let our_nums =
    List.map lines ~f:(fun line ->
      String.split line ~on:'|'
      |> List.last_exn
      |> Re.matches num_filter
      |> List.map ~f:int_of_string)
  in
  let res =
    List.fold2_exn winning_nums our_nums ~init:0 ~f:(fun acc winning_nums our_nums ->
      let _ = winning_nums, our_nums in
      let matches =
        List.fold our_nums ~init:0 ~f:(fun acc our_num ->
          if Stdlib.List.mem our_num winning_nums then acc + 1 else acc)
      in
      let score = if matches = 0 then 0 else Int.pow 2 (matches - 1) in
      acc + score)
  in
  let cards =
    List.mapi winning_nums ~f:(fun i winning_nums ->
      let our_nums = List.nth_exn our_nums i in
      let _ = winning_nums, our_nums, i in
      ( List.fold our_nums ~init:0 ~f:(fun acc our_num ->
          if Stdlib.List.mem our_num winning_nums then acc + 1 else acc)
      , 1 ))
    |> List.to_array
  in
  let _ =
    Array.iteri cards ~f:(fun i card ->
      let card, _ = card in
      let start = i - 10 in
      let prev_matches =
        Array.filteri cards ~f:(fun iF m ->
          let m, _ = m in
          iF >= start && iF < i && m > i - iF - 1)
      in
      let card =
        ( card
        , Array.fold prev_matches ~init:1 ~f:(fun acc m ->
            let _m, c = m in
            acc + c) )
      in
      cards.(i) <- card)
  in
  let res2 =
    Array.fold cards ~init:0 ~f:(fun acc c ->
      let _m, c = c in
      acc + c)
  in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
