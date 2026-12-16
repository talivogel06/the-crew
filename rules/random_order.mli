(** Randomness is driven by a seed carried in the action, so applying the same
    action to the same room always gives the same result. *)

val shuffle : int -> 'a list -> 'a list
(** The order depends only on the seed. *)

val take : int -> 'a list -> 'a list * 'a list
(** Split off the first [n] items, or all of them if there are fewer. *)
