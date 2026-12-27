open Alcotest
open Day_1
open Base

let test_find_most_common_ids_prod ids expected_prod () =
  check int "Same product"  expected_prod (calc_prod_of_most_common_ids ids)

let test_find_least_common_ids_prod ids expected_prod () =
    check int "Same product"  expected_prod (calc_prod_of_least_common_ids ids)

let example_ids = [57 ; 57 ; 55 ; 57 ; 76 ; 78
                  ; 57 ; 45 ; 43 ; 78 ; 43 ; 76 ; 43
                  ; 78
                  ; 57
                  ; 45
                  ; 57
                  ; 76
                  ; 43
                  ; 43
                  ; 76
                  ]

let read_file (file: string): string = In_channel.with_open_bin file In_channel.input_all
let part_1_ids: int list = read_file "../input/day1.txt"
                           |> String.split_lines
                           |> List.map ~f:Int.of_string


let suite =
  [ "Small example", `Quick, test_find_most_common_ids_prod example_ids 186276;
    "First part input", `Quick, test_find_most_common_ids_prod part_1_ids 26547168;
    "Small example", `Quick, test_find_least_common_ids_prod example_ids 193050;
    "Second part ids", `Quick, test_find_least_common_ids_prod part_1_ids 44242704;
  ]

let () =
  Alcotest.run "Day 1" [ "Calculating most frequent id products", suite ]

