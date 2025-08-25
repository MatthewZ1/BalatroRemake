open Jokers

exception Empty
(** Raised when attempting to access an element from an empty joker list. *)

exception Full
(** Raised when attempting to add to a full joker inventory. *)

val inventory_size : int ref
(** [inventory_size] is the maximum allowed number of jokers. *)

val empty : joker list
(** [empty] is an empty list representing no jokers in the inventory. *)

val is_empty : joker list -> bool
(** [is_empty lst] returns true if lst is empty and false otherwise. *)

val add : joker -> joker list -> joker list
(** [add j lst] adds j to the lst. Raises [Full] if the inventory is full. *)
