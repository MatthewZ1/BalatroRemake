open Wallet

let num_of_hands = ref 4
let shop_size = ref 4
let reroll_cost = ref 5

type voucher = {
  name : string;
  description : string;
  cost : int;
  effect : unit -> unit;
}

let make_voucher name description cost effect =
  { name; description; cost; effect }

let voucher_name v = v.name
let voucher_description v = v.description
let voucher_cost v = v.cost
let apply_voucher v = v.effect ()

let voucher_to_string v =
  Printf.sprintf "%s\nDescription: %s\nCost: $%d" v.name v.description v.cost

let hand_voucher =
  make_voucher "Grabber"
    (Printf.sprintf "Permanently gain +1 hand per round. Currently %d"
       !num_of_hands) 5 (fun () -> incr num_of_hands)

let paint_brush =
  make_voucher "Paint Brush"
    (Printf.sprintf "+1 hand size. Currently %d" !HandPlay.hand_limit) 6
    (fun () -> incr HandPlay.hand_limit)

let anti =
  make_voucher "Antimatter"
    (Printf.sprintf "+1 Joker slot. Currently %d" !Inventory.inventory_size) 5
    (fun () -> incr Inventory.inventory_size)

let overstock =
  make_voucher "Overstock" "+1 card slot available in shop" 6 (fun () ->
      incr shop_size)

let reroll =
  make_voucher "Reroll Surplus"
    (Printf.sprintf "Rerolls cost $2 less. Currently %d" !reroll_cost) 6
    (fun () -> reroll_cost := !reroll_cost - 2)

let take n lst = List.init (min n (List.length lst)) (List.nth lst)
let all_vouchers = [ hand_voucher; paint_brush; anti; overstock; reroll ]
let available_vouchers = ref (take 2 (Jokers.knuth_shuffle_list all_vouchers))
let used_vouchers = ref []

let update_money print =
  let balance_before = Wallet.check_balance () in
  let interest = balance_before / 5 in
  let hand_bonus = !num_of_hands in
  let after_reward = Wallet.add_reward () in
  let new_total = after_reward + hand_bonus in
  ignore (Wallet.set_amount new_total);
  if print then
    Printf.printf
      "Enemy Defeated! Base Reward         : $%d\n\
       Balance Before Reward               : $%d\n\
       + Interest ($1 per $5 held)         : $%d\n\
       + Leftover Hands Bonus              : $%d\n\
       → New Balance                       : $%d\n\
       ========================================\n"
      Wallet.default_reward balance_before interest hand_bonus
      (check_balance ())
