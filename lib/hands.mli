open Card

type hands =
  | StraightFlush
  | FourOfAKind
  | FullHouse
  | Flush
  | Straight
  | ThreeOfAKind
  | TwoPair
  | Pair
  | HighCard

(** [hands] represents the different types of poker hands, ranked from highest
    (StraightFlush) to lowest (HighCard). *)

val determine_hand : card list -> hands
(** [determine_hand] determines the highest played combination in order of
    highest scoring given a list of cards and must be sorted. The maximum size
    of the list is 5. The list must not be empty**)

val is_flush : card list -> bool
(** [is_flush cards] returns true if a list of cards contains a flush. *)

val is_straight : card list -> bool
(** [is_straight cards] returns true if a list of cards contains a straight. *)

val is_house : card list -> bool
(** [is_house cards] returns true if a list of cards contains a full house. *)

val value_of_pair : card list -> bool * int list
(** [value_of_pair cards] Returns int list of the scoring pair. *)

val value_of_trips : card list -> bool * int list
(** [value_of_trips cards] Returns int list of the scoring triple. *)

val value_of_two_pair : card list -> bool * int list
(** [value_of_two_pair cards] Returns int list of the scoring two-pair. *)

val value_of_quads : card list -> bool * int list
(** [value_of_quads cards] Returns int list of the scoring quad. *)

val value_of_five_combo : card list -> int list
(** [value_of_five_combo cards] Returns int list of the scoring list of five
    cards. *)

val hands_to_string : hands -> string
(** [hands_to_string hands] returns the string representation of a hand type. *)

val string_to_hands : string -> hands
(** [string_to_hands s] returns hand representation of a string. *)

val value_of_high_card : card list -> int list
(** [value_of_high_card cards] Returns int list of the scoring list of high
    cards. *)

val hands_assoc : (string * hands) list
(** [hands_assoc] is an association list of a hand and its string *)
