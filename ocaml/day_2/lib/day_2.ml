open Base
module Seq = Sequence

type program = string

module Waypoint = struct
  module T = struct
    type t =
        Red
      | Orange
      | Yellow
      | Green
      | Blue
      | Violet
    [@@deriving enum, eq, compare, sexp_of]
  end
  include T
  include Comparator.Make(T)
end

(* type waypoint = *)
(*     Red *)
(*   | Orange *)
(*   | Yellow *)
(*   | Green *)
(*   | Blue *)
(*   | Violet *)
(* [@@deriving enum, eq] *)



let char_to_waypoint: (char, Waypoint.t, Char.comparator_witness) Map.t  = Map.of_alist_exn (module Char) [('r', Waypoint.Red);
                                                                                                         ('g', Waypoint.Green);
                                                                                                         ('b', Waypoint.Blue);
                                                                                                         ('o', Waypoint.Orange);
                                                                                                         ('v', Waypoint.Violet);
                                                                                                         ('y', Waypoint.Yellow);]

let to_waypoint : char -> Waypoint.t = Map.find_exn char_to_waypoint

let ( >> ) f g = Fn.flip Fn.compose f g

(** Takes two waypoints and calculates the distance between them *)
let distance_from (starting_pos: Waypoint.t) (end_pos: Waypoint.t) : int =
  let open Waypoint in
  if equal starting_pos end_pos then 6 else (to_enum end_pos - to_enum starting_pos) % 6

let waypoints_of_program: program -> Waypoint.t Seq.t =
  String.to_list
  >> Seq.of_list
  >> Seq.map ~f:to_waypoint

(** Takes a program of waypoint transitions and returns an analogue to the transitions
    where the initial waypoint is always Red*)
let add_initial_waypoint: program -> Waypoint.t Seq.t =
  waypoints_of_program
  >> Fn.flip Seq.shift_right Waypoint.Red

let gen_sliding_window_of_2 (waypoints: Waypoint.t Seq.t) : (Waypoint.t * Waypoint.t) Seq.t =
  Seq.zip waypoints (Seq.drop waypoints 1)

(** Takes a program describing the waypoints travelled to and returns a
    collection of all of the consecutive waypoints in the program*)
let to_consecutive_waypoints  : program -> (Waypoint.t * Waypoint.t) Seq.t =
  add_initial_waypoint
  >> gen_sliding_window_of_2

let uncurry (f: 'a -> 'b -> 'c): ('a * 'b) -> 'c = fun (x, y) -> f x y

let calc_distance_between_waypoints = uncurry distance_from

(** Takes a program and returns the distance traversed by the robot
    starting from the initial red waypoint*)
let calc_distance_traversed: program -> int =
  to_consecutive_waypoints
  >> Seq.map ~f:calc_distance_between_waypoints
  >> Seq.fold ~f: ( + ) ~init: 0


(** This type represents the waypoints that can be travelled to and the number of
    such waypoints*)
type available_waypoints = (Waypoint.t, int, Waypoint.comparator_witness) Map.t

(** This type represents the result of selecting a new waypoint to travel to, recording the current waypoint, the
    distance travelled from the initial to the current waypoint, and the waypoints that remain to be traversed*)
type waypoint_selection_result = {curr_waypoint: Waypoint.t; total_distance: int; remaining_waypoints: available_waypoints}
[@@deriving fields]

let option_of_pred (pred: ('a -> bool)) (data: 'a): 'a option =
  if pred data then Some data else None

let can_go_to_another_waypoint: available_waypoints -> bool =
  Fn.non Map.is_empty

let compare_by_distance_from (initial_point: Waypoint.t) : Waypoint.t -> Waypoint.t -> int =
  Comparable.lift (Fn.flip Int.compare) ~f:(distance_from initial_point)


(** Takes a waypoint, a collection of available waypoints to travel to, and returns the waypoint that is farthest
    from the one given*)
let select_farthest_waypoint (curr_waypoint: Waypoint.t) (potential_waypoints: available_waypoints): Waypoint.t =
  potential_waypoints
  |> Map.keys
  |> List.max_elt ~compare:(compare_by_distance_from curr_waypoint)
  |> Option.value_exn

let decrement_if_possible : int -> int option =
  let dec = Fn.flip (-) 1 in
  dec >> option_of_pred ((<>) 0)

let remove_waypoint: Waypoint.t -> available_waypoints -> available_waypoints =
  Fn.flip Map.change ~f:(Option.bind ~f:decrement_if_possible)

let update_travel_log ({curr_waypoint; total_distance; remaining_waypoints}: waypoint_selection_result) (next_waypoint: Waypoint.t) : waypoint_selection_result =
  {curr_waypoint = next_waypoint;
   total_distance = total_distance + distance_from curr_waypoint next_waypoint;
   remaining_waypoints = remove_waypoint next_waypoint remaining_waypoints}


(** Takes the result of travelling to a previous waypoint and updates the given information with the result
    of traveling to the farthest available waypoint*)
let travel_to_farthest_waypoint (prior_choice: waypoint_selection_result) : waypoint_selection_result =
  let open Option in
  prior_choice.remaining_waypoints
  |> option_of_pred can_go_to_another_waypoint
  >>| select_farthest_waypoint prior_choice.curr_waypoint
  >>| update_travel_log prior_choice
  |> value ~default:prior_choice

let inc_count : int option -> int =
  Option.map ~f:((+) 1)
  >> Option.value ~default:1

let frequencies : Waypoint.t Seq.t -> available_waypoints =
  Seq.fold ~init:(Map.empty (module Waypoint)) ~f:(Map.update ~f:inc_count)

let calc_num_of_waypoints : available_waypoints -> int =
  Map.data
  >> List.fold ~init:0 ~f:(+)

let calc_optimal_distance (all_waypoints: available_waypoints): int =
  let init = {curr_waypoint = Waypoint.Red;
              total_distance = 0;
              remaining_waypoints = all_waypoints} in
  Fn.apply_n_times ~n:(calc_num_of_waypoints all_waypoints) travel_to_farthest_waypoint init
  |> Field.get Fields_of_waypoint_selection_result.total_distance


let calc_distance_of_rearranged_program: program -> int =
  waypoints_of_program
  >> frequencies
  >> calc_optimal_distance
