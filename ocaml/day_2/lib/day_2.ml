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

(** Takes a program of waypoint transitions and returns an analogue to the transitions
    where the initial waypoint is always Red*)
let add_initial_waypoint: program -> Waypoint.t Seq.t =
  String.to_list
  >> Seq.of_list
  >> Seq.map ~f:to_waypoint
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

let calc_distance_of_rearranged_program: program -> int = Fn.const 0
