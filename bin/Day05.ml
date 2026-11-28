open Core
open Advent

let traverse m n =
  let o =
    List.find m ~f:(fun m ->
      let _m2, m1, m3 = m in
      n >= m1 && n <= m1 + m3 - 1)
  in
  match o with
  | Some i ->
    let i1, i2, _i3 = i in
    n + (i1 - i2)
  | None -> n
;;

let () =
  let lines = read_lines "./inputs/d5input.txt" in
  let breaks =
    List.filter_mapi lines ~f:(fun i b ->
      let l = String.length b in
      match l with
      | 0 -> Some i
      | _ -> None)
  in
  let seeds = List.hd_exn lines |> Re.matches num_filter |> List.map ~f:int_of_string in
  let b = List.nth_exn breaks 0 in
  let _a, seed_map = List.split_n lines (b + 2) in
  let b = List.nth_exn breaks 1 - List.nth_exn breaks 0 in
  let seed_map, _a = List.split_n seed_map (b - 2) in
  let seed_map =
    List.map seed_map ~f:(fun line ->
      let nums = Re.matches num_filter line |> List.map ~f:int_of_string in
      let x = List.hd_exn nums, List.nth_exn nums 1, List.nth_exn nums 2 in
      x)
  in
  let b = List.nth_exn breaks 1 in
  let _a, soil_map = List.split_n lines (b + 2) in
  let b = List.nth_exn breaks 2 - List.nth_exn breaks 1 in
  let soil_map, _a = List.split_n soil_map (b - 2) in
  let soil_map =
    List.map soil_map ~f:(fun line ->
      let nums = Re.matches num_filter line |> List.map ~f:int_of_string in
      let x = List.hd_exn nums, List.nth_exn nums 1, List.nth_exn nums 2 in
      x)
  in
  let b = List.nth_exn breaks 2 in
  let _a, fert_map = List.split_n lines (b + 2) in
  let b = List.nth_exn breaks 3 - List.nth_exn breaks 2 in
  let fert_map, _a = List.split_n fert_map (b - 2) in
  let fert_map =
    List.map fert_map ~f:(fun line ->
      let nums = Re.matches num_filter line |> List.map ~f:int_of_string in
      let x = List.hd_exn nums, List.nth_exn nums 1, List.nth_exn nums 2 in
      x)
  in
  let b = List.nth_exn breaks 3 in
  let _a, water_map = List.split_n lines (b + 2) in
  let b = List.nth_exn breaks 4 - List.nth_exn breaks 3 in
  let water_map, _a = List.split_n water_map (b - 2) in
  let water_map =
    List.map water_map ~f:(fun line ->
      let nums = Re.matches num_filter line |> List.map ~f:int_of_string in
      let x = List.hd_exn nums, List.nth_exn nums 1, List.nth_exn nums 2 in
      x)
  in
  let b = List.nth_exn breaks 4 in
  let _a, light_map = List.split_n lines (b + 2) in
  let b = List.nth_exn breaks 5 - List.nth_exn breaks 4 in
  let light_map, _a = List.split_n light_map (b - 2) in
  let light_map =
    List.map light_map ~f:(fun line ->
      let nums = Re.matches num_filter line |> List.map ~f:int_of_string in
      let x = List.hd_exn nums, List.nth_exn nums 1, List.nth_exn nums 2 in
      x)
  in
  let b = List.nth_exn breaks 5 in
  let _a, temp_map = List.split_n lines (b + 2) in
  let b = List.nth_exn breaks 6 - List.nth_exn breaks 5 in
  let temp_map, _a = List.split_n temp_map (b - 2) in
  let temp_map =
    List.map temp_map ~f:(fun line ->
      let nums = Re.matches num_filter line |> List.map ~f:int_of_string in
      let x = List.hd_exn nums, List.nth_exn nums 1, List.nth_exn nums 2 in
      x)
  in
  let b = List.nth_exn breaks 6 in
  let _a, hum_map = List.split_n lines (b + 2) in
  let hum_map =
    List.map hum_map ~f:(fun line ->
      let nums = Re.matches num_filter line |> List.map ~f:int_of_string in
      let x = List.hd_exn nums, List.nth_exn nums 1, List.nth_exn nums 2 in
      x)
  in
  let mapped_seeds =
    List.map seeds ~f:(fun s ->
      traverse seed_map s
      |> traverse soil_map
      |> traverse fert_map
      |> traverse water_map
      |> traverse light_map
      |> traverse temp_map
      |> traverse hum_map)
  in
  let res1 =
    List.fold mapped_seeds ~init:(List.hd_exn mapped_seeds) ~f:(fun acc seed ->
      if acc < seed then acc else seed)
  in
  let seeds1 = List.filteri seeds ~f:(fun i _s -> i mod 2 = 0 || i = 0) in
  let seeds2 = List.filteri seeds ~f:(fun i _s -> i mod 2 = 1) in
  let seedRanges =
    List.map2_exn seeds1 seeds2 ~f:(fun x y -> List.range x (x + y)) |> List.concat
  in
  let mapped_seed_ranges =
    List.map seedRanges ~f:(fun s ->
      traverse seed_map s
      |> traverse soil_map
      |> traverse fert_map
      |> traverse water_map
      |> traverse light_map
      |> traverse temp_map
      |> traverse hum_map)
  in
  let res2 =
    List.fold
      mapped_seed_ranges
      ~init:(List.hd_exn mapped_seed_ranges)
      ~f:(fun acc seed -> if acc < seed then acc else seed)
  in
  let _ = seedRanges in
  Printf.printf "\nPart1: %i\nPart2: %i\n" res1 res2
;;
