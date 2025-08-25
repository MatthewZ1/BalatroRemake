open Jokers

exception InsufficientFunds
(** Raised when attempting to purchase an item without enough money. *)

val choose_item : int -> joker list -> joker * int
(** [choose_item funds jokers] returns a tuple of a joker and new amount of cash
    if player can buy a joker from the list. Raises [InsufficientFunds] if
    player does not have enough money *)


val choose : joker list -> int -> joker * joker list
(** [choose] returns the selected joker and the resulting list of possible
    jokers to purchase*)

val refresh : unit -> joker list
(** [refresh] refreshes a current possible jokers that a player can purchase
    from the shop and returns those possible jokers and refreshes shop in
    general *)
