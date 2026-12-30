open Alcotest
open Day_2
open Base

let example_program = "obbvb"

let test_calc_distance_travelled program expected_distance () =
  check int "Same distance" expected_distance (calc_distance_traversed program)

type test_input = {program: string; expected_distance: int}

(** Takes a scenario to check and generates the test case corresponding to it*)
let to_test_case (scenario: test_input) = "Example", `Quick, test_calc_distance_travelled scenario.program scenario.expected_distance

let gen_test_suite = List.map ~f:to_test_case

let read_file (file: string): string = In_channel.with_open_bin file In_channel.input_all
let program_input = read_file "../input/colors.txt" |> String.rstrip

let suite = gen_test_suite [{program = example_program; expected_distance = 16};
                            {program = "roygbv"; expected_distance = 11};
                            {program = "vbgyor"; expected_distance = 30};
                            {program = "vvvvvv"; expected_distance = 35};
                            {program = program_input; expected_distance = 3914}]


let test_waypoints_were_rearranged_correctly program expected_distance () =
  check int "Same distance" expected_distance (calc_distance_of_rearranged_program program)

(** Takes a scenario to check and generates the test case corresponding to it*)
let to_part_2_test_case (scenario: test_input) = "Example rearrangement", `Quick, test_waypoints_were_rearranged_correctly scenario.program scenario.expected_distance

let gen_part_2_suite = List.map ~f:to_part_2_test_case

let part_2_suite = gen_part_2_suite [{program = "rybryb"; expected_distance = 32};
                                     {program = "vrvbvg"; expected_distance = 33};
                                     {program = "groovyyoyo"; expected_distance = 55};
                                     {program = "roygbvroygbvroygbv"; expected_distance = 103};
                                     {program = program_input; expected_distance = 6451}
                                    ]


let () =
  Alcotest.run "Day 2" [ "Calculating distance travelled by robot", suite @ part_2_suite]
