open Card
open Jokers
open Hands

type base_info = {
  base_chips : int;
  mult : float;
  values : card list -> int list;
}
(** [base_info] represents the base value of chips and mult of a hand and the
    function needed to extract the scoring values of the hand *)

type poker_values
(** [poker_values] stores the chip score, additive multiplier score, and
    multiplicative multiplier score for a poker hand. *)

val get_turn_score : card list -> joker list -> bool -> float
(** [get_turn_score cards jokers] calculates the final total score for a hand *)

val add_planet_bonus : hands -> int -> float -> unit
(** [add_planet_bonus hand_type chips mult] upgrades a planet's base stats *)

val hand_stats : (hands * base_info ref) list ref
(** [hand_stats] is the list of base stats for hands *)
