open Card
open Hands
open Jokers

let () = Random.self_init ()

type poker_values = {
  mutable chips : float;
  mutable additive_mult : float;
  mutable multiplicative_mult : float;
}

type base_info = {
  base_chips : int;
  mult : float;
  values : card list -> int list;
}

(** [make_stat h c m v] makes the stats for a hand. *)
let make_stat hand chips mult values =
  (hand, ref { base_chips = chips; mult; values })

let hand_stats =
  ref
    [
      make_stat StraightFlush 100 8. value_of_five_combo;
      make_stat FourOfAKind 60 7. (fun cards -> snd (value_of_quads cards));
      make_stat FullHouse 40 4. value_of_five_combo;
      make_stat Flush 35 4. value_of_five_combo;
      make_stat Straight 30 4. value_of_five_combo;
      make_stat ThreeOfAKind 30 3. (fun cards -> snd (value_of_trips cards));
      make_stat TwoPair 20 2. (fun cards -> snd (value_of_two_pair cards));
      make_stat Pair 10 2. (fun cards -> snd (value_of_pair cards));
      make_stat HighCard 5 1. value_of_high_card;
    ]

(** [base_stat card_lst] returns the base info for a given hand. *)
let base_stat (card_lst : card list) : base_info =
  let htype = determine_hand card_lst in
  let rec find = function
    | [] -> failwith "hand type not found"
    | (ht, info_ref) :: t -> if ht = htype then !info_ref else find t
  in
  find !hand_stats

let add_planet_bonus htype chip_delta mult_delta =
  let rec apply = function
    | [] -> print_endline "Hand type not found"
    | (ht, info_ref) :: t ->
        if ht = htype then
          let info = !info_ref in
          let updated_info =
            {
              info with
              base_chips = info.base_chips + chip_delta;
              mult = info.mult +. mult_delta;
            }
          in
          info_ref := updated_info
        else apply t
  in
  apply !hand_stats

(** [chips_total base values] returns the total chips for a card list *)
let chips_total base values =
  let sum = List.fold_left ( + ) 0 values in
  let total = base + sum in
  total

(**[generate_random_number] takes an input and generates a random number from 0
   to that number, not including it*)
let generate_random_number input () = Random.int input

(**[rank_check] takes in a list of [ranks] and the [card_list] and checks if any
   of the ranks exist in the current [card_list]*)
let rank_check ranks card_list =
  List.exists
    (fun card ->
      let rank = fst (Card.rank_to_string_int (rank_of card)) in
      List.exists (fun target_rank -> rank = target_rank) ranks)
    card_list

(**[suit_check] takes in a list of [suits] and the [card_list] and checks if any
   of the suits exist in the current [card_list]*)
let suit_check suits card_list =
  List.exists
    (fun card ->
      let suit = Card.suit_to_string (suit_of card) in
      List.exists (fun target_suit -> suit = target_suit) suits)
    card_list

(**[count_num_rank] takes in a list of [ranks] and the [card_list] and checks
   how many times the ranks exist in the current [card_list]*)
let count_num_rank ranks card_list =
  List.fold_left
    (fun acc card ->
      let rank = fst (Card.rank_to_string_int (Card.rank_of card)) in
      if List.exists (fun target_rank -> rank = target_rank) ranks then acc + 1
      else acc)
    0 card_list

(**[count_num_suit] takes in a list of [suits] and the [card_list] and checks
   how many times the suits exist in the current [card_list]*)
let count_num_suit suits card_list =
  List.fold_left
    (fun acc card ->
      let suit = Card.suit_to_string (Card.suit_of card) in
      if List.exists (fun target_suit -> suit = target_suit) suits then acc + 1
      else acc)
    0 card_list

(**[chips_output] adds [value * num] to the chip total*)
let chips_output result value num =
  result.chips <- result.chips +. float_of_int (value * num)

(**[additive_mult_output] adds [value * num] to the multiplier total*)
let additive_mult_output result value num =
  result.additive_mult <- result.additive_mult +. float_of_int (value * num)

(**[multiplicative_mult_output] multiplies [value * num] to the multiplier total*)
let multiplicative_mult_output result num =
  result.multiplicative_mult <- result.multiplicative_mult *. num

(**[chip_calculation] handles the calculations for chip scoring*)
let chip_calculation result value condition card_list =
  let amount =
    match Jokers.condition_to_string condition with
    | "Face" -> count_num_rank [ "Queen"; "King"; "Jack" ] card_list
    | "Odd" ->
        count_num_rank [ "Ace"; "Three"; "Five"; "Seven"; "Nine" ] card_list
    | "Arrowhead" -> count_num_suit [ "Spades" ] card_list
    | "Bull" -> Wallet.check_balance ()
    | _ -> 1
  in
  chips_output result value amount

(**[additive_mult_calculation] handles the calculations for multiplier scoring*)
let additive_mult_calculation result value condition card_list =
  let amount =
    match Jokers.condition_to_string condition with
    | "Money" -> Wallet.check_balance () / 5
    | "Even" ->
        count_num_rank [ "Two"; "Four"; "Six"; "Eight"; "Ten" ] card_list
    | "None" -> Random.int 24
    | "QueenCheck" -> count_num_rank [ "Queen" ] card_list
    | "Fibonacci" ->
        count_num_rank [ "Ace"; "Two"; "Three"; "Five"; "Eight" ] card_list
    | "OnyxAgate" -> count_num_suit [ "Clubs" ] card_list
    | _ -> 1
  in
  additive_mult_output result value amount

(** [apply_blackboard result value card_list] applies a multiplier if there are
    no Diamonds or Hearts in the hand. *)
let apply_blackboard result value card_list =
  if count_num_suit [ "Diamonds"; "Hearts" ] card_list = 0 then
    multiplicative_mult_output result (float_of_int value)

(** [apply_flowerpot result value card_list] applies the multiplier only if all
    four suits are in the hand. *)
let apply_flowerpot result value card_list =
  let has suit =
    List.exists (fun c -> Card.suit_to_string (Card.suit_of c) = suit) card_list
  in
  if has "Spades" && has "Clubs" && has "Hearts" && has "Diamonds" then
    multiplicative_mult_output result (float_of_int value)

(** [apply_baron result value card_list] applies the multiplier based on the
    number of Kings in the hand. *)
let apply_baron result value card_list =
  let count = count_num_rank [ "King" ] card_list in
  multiplicative_mult_output result (float_of_int count *. float_of_int value)

(** [apply_ancient result value card_list] randomly selects one suit and applies
    the multiplier based on how many cards of that suit are in the hand. *)
let apply_ancient result value card_list =
  let suits = [| "Spades"; "Clubs"; "Hearts"; "Diamonds" |] in
  let selected_suit = suits.(generate_random_number 4 ()) in
  let count = count_num_suit [ selected_suit ] card_list in
  let mult =
    if count = 0 then 1. else float_of_int count *. float_of_int value
  in
  multiplicative_mult_output result mult

(** [apply_triboulet result value card_list] applies the multiplier based on the
    number of Kings and Queens in the hand. *)
let apply_triboulet result value card_list =
  let count = count_num_rank [ "King"; "Queen" ] card_list in
  multiplicative_mult_output result (float_of_int (count * value))

(** [multiplicative_mult_calculation] calculates the multiplier for hand *)
let multiplicative_mult_calculation result value condition card_list =
  match Jokers.condition_to_string condition with
  | "BlackBoard" -> apply_blackboard result value card_list
  | "FlowerPot" -> apply_flowerpot result value card_list
  | "Baron" -> apply_baron result value card_list
  | "Ancient" -> apply_ancient result value card_list
  | "Triboulet" -> apply_triboulet result value card_list
  | _ -> multiplicative_mult_output result (float_of_int value)

(** [apply_bonus result card_type condition value card_list] applies the bonus
    to the result based on card type and joker condition. *)
let apply_bonus result card_type condition value card_list =
  match card_type with
  | Chips -> chip_calculation result value condition card_list
  | Additive_Mult -> additive_mult_calculation result value condition card_list
  | Multiplicative_Mult ->
      multiplicative_mult_calculation result value condition card_list
  | MoneyChange ->
      let num = count_num_suit [ "Diamonds" ] card_list in
      let wa = Wallet.check_balance () in
      ignore (Wallet.set_amount (wa + (num * value)))
  | IncHandSize -> failwith "There should not be an IncHandSize joker card kept"

(** [poker_chip_multiplier_score cards jokers] takes a list of cards and a list
    of jokers and returns the poker_values to be applied to hand *)
let poker_chip_multiplier_score card_list (joker_list : joker list) =
  let result =
    { chips = 0.0; additive_mult = 0.0; multiplicative_mult = 1.0 }
  in
  List.iter
    (fun (card_type, condition, _, value) ->
      let condition_applies =
        match condition with
        | Suite_check n -> List.exists (fun card -> suit_of card = n) card_list
        | Card_check n -> List.exists (fun card -> rank_of card = n) card_list
        | Hand StraightFlush -> is_flush card_list && is_straight card_list
        | Hand FourOfAKind -> fst (value_of_quads card_list)
        | Hand FullHouse -> is_house card_list
        | Hand Flush -> is_flush card_list
        | Hand Straight -> is_straight card_list
        | Hand ThreeOfAKind -> fst (value_of_trips card_list)
        | Hand TwoPair -> fst (value_of_two_pair card_list)
        | Hand Pair -> fst (value_of_pair card_list)
        | Face -> rank_check [ "Jack"; "Queen"; "King" ] card_list
        | Even -> rank_check [ "Two"; "Four"; "Six"; "Eight"; "Ten" ] card_list
        | Odd ->
            rank_check [ "Ace"; "Three"; "Five"; "Seven"; "Nine" ] card_list
        | QueenCheck -> rank_check [ "Queen" ] card_list
        | Fibonacci ->
            rank_check [ "Ace"; "Two"; "Three"; "Five"; "Eight" ] card_list
        | BlackBoard -> suit_check [ "Spades"; "Clubs" ] card_list
        | Arrowhead -> suit_check [ "Spades" ] card_list
        | OnyxAgate -> suit_check [ "Clubs" ] card_list
        | Baron -> rank_check [ "King" ] card_list
        | RoughGem -> suit_check [ "Diamonds" ] card_list
        | Triboulet -> rank_check [ "Queen"; "King" ] card_list
        | Hand HighCard | Money | FlowerPot | Bull | Ancient | None -> true
      in
      if condition_applies then
        apply_bonus result card_type condition value card_list)
    joker_list;
  result

let get_turn_score card_lst joker_lst print =
  let info = base_stat card_lst in
  let rank_sum = List.fold_left ( + ) 0 (info.values card_lst) in
  let total_chips =
    float_of_int (chips_total info.base_chips (info.values card_lst))
  in
  let poker_val = poker_chip_multiplier_score card_lst joker_lst in
  let total_mult =
    (info.mult +. poker_val.additive_mult) *. poker_val.multiplicative_mult
  in
  let final_score = (total_chips +. poker_val.chips) *. total_mult in
  if print then (
    print_endline "\n=== Score Breakdown ===";
    print_endline
      ("Hand Type                : "
      ^ Hands.hands_to_string (determine_hand card_lst));
    print_endline ("Base Chips               : " ^ string_of_int info.base_chips);
    print_endline ("Sum of Card Ranks        : " ^ string_of_int rank_sum);
    print_endline
      ("+ Joker Chips            : " ^ string_of_float poker_val.chips);
    print_endline
      ("= Total Chips            : "
      ^ string_of_float (total_chips +. poker_val.chips));
    print_endline ("Base Multiplier          : " ^ string_of_float info.mult);
    print_endline
      ("+ Additive Multiplier    : " ^ string_of_float poker_val.additive_mult);
    print_endline
      ("× Multiplicative Mult    : "
      ^ string_of_float poker_val.multiplicative_mult);
    print_endline ("= Final Multiplier       : " ^ string_of_float total_mult);
    print_endline ("Score (Chips × Mult)     : " ^ string_of_float final_score);
    print_endline "===============================")
  else ();
  final_score
