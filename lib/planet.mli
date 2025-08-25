open Hands
open Scoring

type planet
(** The type representing a planet card which enhances scoring by adding chips
    and multipliers to the base hand score *)

val planet_list : planet list ref
(** [planet_list] is a list of planets available to purchase *)

val all_planets : planet list
(** [all_planets] is the list of all planet cards *)

val planet_cost : planet -> int
(** [planet_cost p] returns the cost of planet [p] *)

val planet_to_string : planet -> string
(** [planet_to_string p] returns a string representation of planet [p] *)

val hand_effected : planet -> hands
(** [hand_effected p] returns the hand that planet [p] affects. Example: Pair *)

val chips : planet -> int
(** [chips p] returns the number of chips added to hand's base chips *)

val mult : planet -> float
(** [mult p] returns the multiplier bonus added to hand's base mult *)

val planet_name : planet -> string
(** [planet_name p] returns the name of planet [p]. *)

val effect : planet -> unit -> unit
(** [effect p] returns the planet's effect *)

val pluto : planet
(** [pluto] boosts HighCard *)

val mercury : planet
(** [mercury] boosts Pair *)

val uranus : planet
(** [uranus] boosts TwoPair *)

val venus : planet
(** [venus] boosts ThreeOfAKind *)

val saturn : planet
(** [saturn] boosts Straight *)

val jupiter : planet
(** [jupiter] boosts Flush *)

val earth : planet
(** [earth] boosts FullHouse *)

val mars : planet
(** [mars] boosts FourOfAKind *)

val neptune : planet
(** [neptune] boosts StraightFlush *)
