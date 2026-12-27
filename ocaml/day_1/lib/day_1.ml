open Base

let frequencies ~(compare: 'a -> 'a -> int) (lst: 'a list ):  ('a * int) list  =
  List.sort_and_group lst ~compare
  |> List.map ~f:(fun group -> (List.hd_exn group, List.length group))

let compare_by_descending_freq : (int * int) -> (int * int) -> int
  = Comparable.lift (Fn.flip Int.compare) ~f:snd

let ( >> ) f g = Fn.flip Fn.compose f g

let take_first_three_ids : (int * int) list -> int list =
  Fn.flip List.take 3
  >> List.map ~f:Base.fst

let compare_by_ascending_freq : (int * int) -> (int * int) -> int
  = Comparable.lift Int.compare ~f:snd

type id_comparator = (int * int) -> (int * int) -> int


let get_first_three_ids (id_sorter: id_comparator): (int * int) list -> int list =
  List.sort ~compare:id_sorter
  >> take_first_three_ids

(** Takes a function for sorting ids by their frequency, a collection of ids, and
    returns the product of the first three ids obtained after ordering them by their
    frequencies*)
let calc_prod_of_first_three_ids (id_classifier: id_comparator): int list -> int =
  frequencies ~compare:Int.compare
  >> get_first_three_ids id_classifier
  >> List.fold ~init:1 ~f:( * )

let calc_prod_of_most_common_ids = calc_prod_of_first_three_ids compare_by_descending_freq
let calc_prod_of_least_common_ids = calc_prod_of_first_three_ids compare_by_ascending_freq
