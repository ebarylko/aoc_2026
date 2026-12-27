open Base

let frequencies ~(compare: 'a -> 'a -> int) (lst: 'a list ):  ('a * int) list  =
  List.sort_and_group lst ~compare
  |> List.map ~f:(fun group -> (List.hd_exn group, List.length group))

let compare_by_freq : (int * int) -> (int * int) -> int
  = Comparable.lift (Fn.flip Int.compare) ~f:snd

let ( |. ) = Fn.compose

let take_first_three_ids : (int * int) list -> int list =
  List.map ~f:Base.fst
  |.
  Fn.flip List.take 3

let get_three_most_common_ids : (int * int) list -> int list =
  take_first_three_ids
  |.
  List.sort ~compare:compare_by_freq

let calc_prod_of_most_common_ids : int list -> int =
  List.fold ~init:1 ~f:( * )
  |. get_three_most_common_ids
  |. frequencies ~compare:Int.compare


let compare_by_ascending_freq : (int * int) -> (int * int) -> int
  = Comparable.lift Int.compare ~f:snd

let get_three_least_common_ids : (int * int) list -> int list =
  take_first_three_ids
  |.
  List.sort ~compare:compare_by_ascending_freq

let calc_prod_of_least_common_ids: int list -> int =
  List.fold ~init:1 ~f:( * )
  |. get_three_least_common_ids
  |. frequencies ~compare:Int.compare
