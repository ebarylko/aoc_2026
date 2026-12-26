open Alcotest
open Day_1

let test_find_most_common_ids_prod () =
  let ids = [57 ; 57 ; 55 ; 57 ; 76 ; 78
            ; 57 ; 45 ; 43 ; 78 ; 43 ; 76 ; 43
            ; 78
            ; 57
            ; 45
            ; 57
            ; 76
            ; 43
            ; 43
            ; 76
            ] in
  check int "Same product"  186276 (calc_prod_of_most_common_ids ids)

let suite =
  [ "Small example", `Quick, test_find_most_common_ids_prod]

let () =
  Alcotest.run "Day 1" [ "Calculating most frequent id products", suite ]

