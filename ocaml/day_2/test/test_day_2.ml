open Alcotest
open Day_2

let example_program = "obbvb"

let test_calc_distance_travelled program expected_distance () =
  check int "Same distance" expected_distance (calc_distance_traversed program)

let suite =
  [ "Small example", `Quick, test_calc_distance_travelled example_program 16;
  ]

let () =
  Alcotest.run "Day 2" [ "Calculating distance travelled by robot", suite ]
