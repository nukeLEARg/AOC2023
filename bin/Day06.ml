open Core
open Advent

let rec check_ltr n x =
  let t, d = n in
  if d < x * (t - x) then x else check_ltr n (x + 1)
;;

let rec check_rtl n x =
  let t, d = n in
  if d < x * (t - x) then x else check_rtl n (x - 1)
;;

let quad_solve (b : float) (c : float) =
  let x1 = (-.b +. sqrt (square b -. (4. *. c))) /. 2.
  and x2 = (-.b -. sqrt (square b -. (4. *. c))) /. 2. in
  let _ = Printf.printf "x1 =%.5f x2=%.5f \n" x1 x2 in
  x1, x2
;;

let () =
  let lines = read_lines "./inputs/d6testinput.txt" |> List.to_array in
  let distance =
    Re.matches num_filter lines.(1)
    |> List.map ~f:int_of_string
    |> List.map ~f:float_of_int
  in
  let time =
    Re.matches num_filter lines.(0)
    |> List.map ~f:(fun s ->
      let n = int_of_string s |> float_of_int in
      n *. -1.)
  in
  let races = List.zip_exn time distance in
  let res =
    List.map races ~f:(fun r ->
      let t, d = r in
      let x1, x2 = quad_solve t d in
      Float.iround_down_exn x1 - 1 - Float.iround_up_exn x2 + 1)
    |> List.fold ~init:1 ~f:(fun acc x -> acc * x)
  in
  Printf.printf "\nQuad part 1 : %i\n" res
;;

let () =
  let lines = read_lines "./inputs/d6testinput.txt" |> List.to_array in
  let time = Re.matches num_filter lines.(0) |> List.map ~f:int_of_string in
  let distance = Re.matches num_filter lines.(1) |> List.map ~f:int_of_string in
  let races = List.zip_exn time distance in
  let res =
    List.map races ~f:(fun r ->
      let t, _d = r in
      check_rtl r t - check_ltr r 0 + 1)
    |> List.fold ~init:1 ~f:(fun acc x -> acc * x)
  in
  let time2 = Re.matches num_filter lines.(0) |> String.concat |> int_of_string in
  let distance2 = Re.matches num_filter lines.(1) |> String.concat |> int_of_string in
  let r2 = time2, distance2 in
  let res2 = check_rtl r2 time2 - check_ltr r2 0 + 1 in
  Printf.printf "\nPart1: %i\nPart2: %i\n" res res2
;;
