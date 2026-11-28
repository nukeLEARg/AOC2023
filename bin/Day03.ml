open Core
open Advent

let num_filter = Re.Pcre.re {|\d+|} |> Re.compile

let () =
  let lines = read_lines "./inputs/d3input.txt" in
  let lines = List.map lines ~f:(fun line -> "0" ^ line) in
  let sym_list =
    List.mapi lines ~f:(fun ti line ->
      let chars = String.to_list line in
      let syms =
        List.mapi chars ~f:(fun i char ->
          let _ = char in
          let s = Char.is_digit char || Char.equal char '.' in
          let t = s, i, ti in
          t)
      in
      let symsf =
        List.filter syms ~f:(fun sym ->
          match sym with
          | s, _x, _y -> not s)
      in
      let sysc =
        List.map symsf ~f:(fun sym ->
          match sym with
          | _s, x, y -> x, y)
      in
      let _ = line in
      sysc)
    |> List.concat
  in
  let num_list =
    List.mapi lines ~f:(fun ti line ->
      let res = Re.all num_filter line in
      let res =
        List.map res ~f:(fun res ->
          let n = Re.Group.all res in
          let cord = Re.Group.all_offset res in
          let mapped =
            Array.mapi n ~f:(fun i n ->
              let c = cord.(i) in
              let c =
                match c with
                | x, y -> x, y, ti
              in
              n, c)
            |> Array.to_list
          in
          mapped)
        |> List.concat
      in
      (*let _ =
        List.iter res ~f:(fun res ->
        let s, c = res in
        let x, xe, y = c in
        if String.equal s "0"
        then Printf.printf ""
        else Printf.printf "%s : %i, %i, %i \n" s x xe y)
        in*)
      res)
    |> List.concat
  in
  (*let _ =
    List.iter sym_list ~f:(fun sym ->
    let x, y = sym in
    Printf.printf "%i, %i; " x y)
    in*)
  let res =
    List.fold num_list ~init:0 ~f:(fun acc num ->
      let s, num = num in
      let x, xe, y = num in
      if List.exists sym_list ~f:(fun sym ->
           let sym_x, sym_y = sym in
           if sym_y >= y - 1 && sym_y <= y + 1
           then sym_x >= x - 1 && sym_x <= xe
           else false)
      then (*let _ = Printf.printf "%i, " (int_of_string s) in*)
        acc + int_of_string s
      else acc)
  in
  Printf.printf "\nResult: %i\n" res
;;

let () =
  let lines = read_lines "./inputs/d3input.txt" in
  let lines = List.map lines ~f:(fun line -> "0" ^ line) in
  let sym_list =
    List.mapi lines ~f:(fun ti line ->
      let chars = String.to_list line in
      let syms =
        List.mapi chars ~f:(fun i char ->
          let _ = char in
          let s = Char.equal char '*' in
          let t = s, i, ti in
          t)
      in
      let symsf =
        List.filter syms ~f:(fun sym ->
          match sym with
          | s, _x, _y -> s)
      in
      let sysc =
        List.map symsf ~f:(fun sym ->
          match sym with
          | _s, x, y -> x, y)
      in
      let _ = line in
      sysc)
    |> List.concat
  in
  let num_list =
    List.mapi lines ~f:(fun ti line ->
      let res = Re.all num_filter line in
      let res =
        List.map res ~f:(fun res ->
          let n = Re.Group.all res in
          let cord = Re.Group.all_offset res in
          let mapped =
            Array.mapi n ~f:(fun i n ->
              let c = cord.(i) in
              let c =
                match c with
                | x, y -> x, y, ti
              in
              n, c)
            |> Array.to_list
          in
          mapped)
        |> List.concat
      in
      res)
    |> List.concat
  in
  let _ = num_list in
  let res =
    List.fold sym_list ~init:0 ~f:(fun acc sym ->
      let x, y = sym in
      let matches =
        List.filter num_list ~f:(fun num ->
          let s, num = num in
          let num_x, num_xe, num_y = num in
          let _ = s, num_x, num_xe, num_y in
          if y >= num_y - 1 && y <= num_y + 1
          then x >= num_x - 1 && x <= num_xe
          else false)
      in
      if List.length matches < 2
      then acc
      else (
        let match1 = List.hd_exn matches in
        let match2 = List.nth_exn matches 1 in
        let m1s, _m1i = match1 in
        let m2s, _m2i = match2 in
        let m1n = int_of_string m1s in
        let m2n = int_of_string m2s in
        let res = m1n * m2n in
        acc + res))
  in
  Printf.printf "\nResult: %i\n" res
;;
