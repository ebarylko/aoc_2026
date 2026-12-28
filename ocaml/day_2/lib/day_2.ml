open Base

type program = string

type waypoint =
        Red
      | Orange
      | Yellow
      | Green
      | Blue
      | Violet
[@@deriving enum, eq]



let char_to_waypoint: (char, waypoint, Char.comparator_witness) Map.t  = Map.of_alist_exn (module Char) [('r', Red);
                                                                                                         ('g', Green);
                                                                                                         ('b', Blue);
                                                                                                         ('o', Orange);
                                                                                                         ('v', Violet);
                                                                                                         ('y', Yellow);]
let to_waypoint : char -> waypoint = Map.find_exn char_to_waypoint

let ( >> ) f g = Fn.flip Fn.compose f g

(** This type represents the current waypoint and the distance travelled
    from the initial waypoint up to it*)
type waypoint_distance = waypoint * int



(** Takes two waypoints and calculates the distance between them *)
let distance_from (starting_pos: waypoint) (end_pos: waypoint) : int =
  if equal_waypoint starting_pos end_pos then 6 else (waypoint_to_enum end_pos - waypoint_to_enum  starting_pos) % 6

(** Takes information about how much distance was covered since the initial waypoint and the current waypoint,
    the next waypoint and updates the information to include the distance to the new waypoint and the new waypoint
*)
let calc_distance_between_waypoints ((curr_waypoint, curr_distance): waypoint_distance) (next_waypoint:waypoint): waypoint_distance =
  (next_waypoint, curr_distance + distance_from curr_waypoint next_waypoint)

let extract_distance_travelled : waypoint_distance -> int = snd

(** Takes a program and returns the distance traversed by the robot
    starting from the initial red waypoint*)
let calc_distance_traversed: program -> int =
  String.to_list
  >> List.map ~f:to_waypoint
  >> List.fold ~init:(Red, 0) ~f:calc_distance_between_waypoints
  >> extract_distance_travelled
