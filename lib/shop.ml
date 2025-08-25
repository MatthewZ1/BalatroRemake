open Jokers
open Random
open Card
open Wallet
open Planet

exception InsufficientFunds

let joker_data = ref (Jokers.create_joker_deck "data/JokerListTest.csv")
let joker_card_list = ref (Jokers.randomize_list joker_data)

let choose_item item list =
  let cost = cost_of (List.nth list item) in
  if cost > check_balance () then raise InsufficientFunds
  else
    let new_amount = set_amount (check_balance () - cost) in
    (List.nth list item, new_amount)

(**[first] takes in a number of jokers to take from the joker list and returns a
   list with the first [num] elem of the [jlist]*)
let first num =
  let joker_list = !joker_card_list in
  List.init num (fun i -> List.nth joker_list i)

(**[back] takes in a number and takes away [num] elements of the joker list and
   we are using that for the current joker list that is for sale in the shop*)
let back num =
  for _ = 1 to num do
    joker_card_list := List.tl !joker_card_list
  done

(**[choose] returns the selected joker and the resulting list of possible jokers
   to purchase*)
let choose lst x =
  let item = List.nth lst x in
  (fst (choose_item x lst), List.filter (fun j -> j <> item) lst)

let simulate jlist num =
  let front = first num in
  back num;
  front

let refresh () =
  let result = simulate !joker_card_list !Voucher.shop_size in
  Planet.planet_list :=
    Voucher.take 2 (Jokers.knuth_shuffle_list Planet.all_planets);
  result
