type voucher
(** The type representing a voucher that can be purchased and applied
    immediately for power ups *)

val voucher_name : voucher -> string
(** [voucher_name v] returns the name of voucher [v]. *)

val voucher_description : voucher -> string
(** [voucher_description v] returns a description of voucher [v]'s effect. *)

val voucher_cost : voucher -> int
(** [voucher_cost v] returns the cost to purchase voucher [v]. *)

val apply_voucher : voucher -> unit
(** [apply_voucher v] applies the effect of voucher [v] *)

val all_vouchers : voucher list
(** [all_vouchers] is the complete list of all available vouchers *)

val available_vouchers : voucher list ref
(** [available_vouchers] is a list of vouchers currently available in the shop. *)

val num_of_hands : int ref
(** [num_of_hands] is the number of hands the player can play per round. *)

val shop_size : int ref
(** [shop_size] is how many card slots are shown in the shop. *)

val reroll_cost : int ref
(** [reroll_cost] represents how much it costs to reroll the shop. *)

val take : int -> 'a list -> 'a list
(** [take n lst] returns the first n elements of list *)

val used_vouchers : voucher list ref
(** [used_vouchers] is a list of vouchers that have been used *)

val voucher_to_string : voucher -> string
(** [voucher_to_string v] returns a string representation of voucher v *)

val update_money : bool -> unit
(** [update_money amt] updates money after a completed ante *)

val hand_voucher : voucher
(** [hand_voucher] gives +1 hands to play *)

val paint_brush : voucher
(** [hand_voucher] gives +1 hand size *)

val anti : voucher
(** [anti] gives +1 inventory size *)

val overstock : voucher
(** [overstock] gives +1 shop size *)

val reroll : voucher
(** [reroll] makes reroll $2 cheaper *)
