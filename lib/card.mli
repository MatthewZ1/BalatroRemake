type suit
(** [suit] represents the suit of a card: Diamond, Club, Heart, or Spade. *)

type rank
(** [rank] represents the value of a card *)

type card = rank * suit
(** [card] represents a playing card. *)

val standard_deck : card list
(** [standard deck] is the deck of 52 cards **)

val create_card : string -> string -> card
(** [create_card r s] creates a card given a rank and suit **)

val rank_of : card -> rank
(** [rank_of c] returns rank of card **)

val suit_of : card -> suit
(** [suit_of c] returns suit of card **)

val suit_to_string : suit -> string
(** [suit_to_string s] returns stringified suit **)

val rank_to_string_int : rank -> string * int
(** [suit_to_string s] returns a tuple of a rank's string and number **)

val string_to_variant : (string * 'a) list -> string -> 'a
(** [string_to_variant assoc s] looks up s in the association list and returns
    the variant *)

val variant_to_string : (string * 'a) list -> 'a -> string
(** [variant_to_string assoc v] finds the string associated with variant in the
    association list*)
