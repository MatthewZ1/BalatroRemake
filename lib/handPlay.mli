open Card
open Hands

val empty : card list
(** [empty] is an empty list representing an empty hand. *)

val hand_limit : int ref
(** [hand_limit] is a the maximum number of cards allowed in a hand. *)

val compare_cards_desc : card -> card -> int
(** [compare_cards_desc c1 c2] compares two cards in descending order based on
    their rank. *)

val string_to_command : string -> int list
(** [string_to_command str] returns a list of integers from the string delinated
    by commas *)

val played_hand : 'a list -> int list -> 'a list
(** [played_hand hand command_list acc] returns the cards at the indices of the
    [command list]. *)

val draw_update_deck : card list -> card list -> card list
(** [draw_update_deck deck drawn] returns the deck after removing the drawn
    cards *)

val draw_update_hand : card list -> card list -> card list
(** [draw_update_hand hand drawn] returns the hand after adding cards and adds
    card until hand is back to hand limit. *)

val hand_size : card list -> int
(** [hand_size hand] returns the number of cards currently in [hand]. *)

val hand_after_discard : card list -> card list -> card list -> card list
(** [hand_after_discard discard hand acc] returns the hand after discarding
    cards *)
