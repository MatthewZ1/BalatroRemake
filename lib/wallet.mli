val default_reward : int
(** [default_reward] is the base cash reward granted after each round *)

val reset : unit -> unit
(** [reset] sets the wallet amount back to 0. *)

val add_reward : unit -> int
(** [add_reward] adds current finished round's cash reward to the wallet, then
    return the amount in wallet, which is non-negative. The current round's
    reward is rounded to an integer. *)

val check_balance : unit -> int
(** [check_balance] Return the current amount in wallet. Current amount is
    non-negative. *)

val set_amount : int -> int
(** [set_amount amt] sets the wallet to [amt] If parameter value is negative,
    will return -1 and not modify the amount in wallet; otherwise will return
    the new wallet value. *)
