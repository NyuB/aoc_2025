module Counter = Map.Make (Int)

let incr_counter label counter =
  Counter.update
    label
    (function
      | None -> Some 1
      | Some i -> Some (i + 1))
    counter
;;

let max_n counter n =
  counter
  |> Counter.to_list
  |> List.sort (fun (_, ca) (_, cb) -> Int.compare cb ca)
  |> List.map fst
  |> List.take n
;;

let min_n counter n =
  counter
  |> Counter.to_list
  |> List.sort (fun (_, ca) (_, cb) -> Int.compare ca cb)
  |> List.map fst
  |> List.take n
;;

let solve_part_one lines =
  let counted =
    List.fold_left
      (fun counter line -> incr_counter (int_of_string line) counter)
      Counter.empty
      lines
  in
  let max = max_n counted 3 in
  Shared.Reduction.ProdInt.reduce_list max
;;

let solve_part_two lines =
  let counted =
    List.fold_left
      (fun counter line -> incr_counter (int_of_string line) counter)
      Counter.empty
      lines
  in
  let min = min_n counted 3 in
  List.fold_left (fun prod m -> prod * m) 1 min
;;

let%expect_test "Solution Part One" =
  let solution = solve_part_one @@ Shared.read_input_lines "inputs/2026/01.txt" in
  print_endline @@ Printf.sprintf "%d" solution;
  [%expect {| 99912526 |}]
;;

let%expect_test "Example Part One" =
  let solution =
    solve_part_one
      [ "57"
      ; "57"
      ; "55"
      ; "57"
      ; "76"
      ; "78"
      ; "57"
      ; "45"
      ; "43"
      ; "78"
      ; "43"
      ; "76"
      ; "43"
      ; "78"
      ; "57"
      ; "45"
      ; "57"
      ; "76"
      ; "43"
      ; "43"
      ; "76"
      ]
  in
  print_endline @@ Printf.sprintf "%d" solution;
  [%expect {| 186276 |}]
;;

let%expect_test "Solution Part Two" =
  let solution = solve_part_two @@ Shared.read_input_lines "inputs/2026/01.txt" in
  print_endline @@ Printf.sprintf "%d" solution;
  [%expect {| 544753692 |}]
;;

let%expect_test "Example Part Two" =
  let solution =
    solve_part_two
      [ "57"
      ; "57"
      ; "55"
      ; "57"
      ; "76"
      ; "78"
      ; "57"
      ; "45"
      ; "43"
      ; "78"
      ; "43"
      ; "76"
      ; "43"
      ; "78"
      ; "57"
      ; "45"
      ; "57"
      ; "76"
      ; "43"
      ; "43"
      ; "76"
      ]
  in
  print_endline @@ Printf.sprintf "%d" solution;
  [%expect {| 193050 |}]
;;
