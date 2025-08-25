open Card
open Hands

let () = Random.self_init ()

type card_type =
  | Chips
  | Additive_Mult
  | Multiplicative_Mult
  | IncHandSize
  | MoneyChange

type condition =
  | Suite_check of suit
  | Card_check of rank
  | Hand of hands
  | Money
  | Face
  | Even
  | Odd
  | QueenCheck
  | Fibonacci
  | BlackBoard
  | Arrowhead
  | OnyxAgate
  | FlowerPot
  | Baron
  | Bull
  | Ancient
  | RoughGem
  | Triboulet
  | None

let condition_assoc =
  [
    ("Money", Money);
    ("Face", Face);
    ("Even", Even);
    ("Odd", Odd);
    ("QueenCheck", QueenCheck);
    ("Fibonacci", Fibonacci);
    ("BlackBoard", BlackBoard);
    ("Arrowhead", Arrowhead);
    ("OnyxAgate", OnyxAgate);
    ("FlowerPot", FlowerPot);
    ("Baron", Baron);
    ("Bull", Bull);
    ("Ancient", Ancient);
    ("RoughGem", RoughGem);
    ("Triboulet", Triboulet);
    ("None", None);
  ]

let card_type_assoc =
  [
    ("Chips", Chips);
    ("Additive_Mult", Additive_Mult);
    ("Multiplicative_Mult", Multiplicative_Mult);
    ("IncHandSize", IncHandSize);
    ("MoneyChange", MoneyChange);
  ]

type joker = card_type * condition * int * int

let joker_data path = Csv.load path

let create_joker card_type condition cost value : joker =
  let c = string_to_variant card_type_assoc card_type in
  let cond =
    match String.split_on_char ' ' condition with
    | [ "Suite_check"; x ] -> Suite_check (suit_of (create_card "Ace" x))
    | [ "Card_check"; x ] -> Card_check (rank_of (create_card x "Hearts"))
    | [ s ] -> (
        try Hand (string_to_hands s)
        with _ -> (
          try string_to_variant condition_assoc s
          with _ -> failwith ("Invalid condition: " ^ s)))
    | _ -> failwith "Condition not recognized"
  in
  ((c, cond, cost, value) : joker)

let knuth_shuffle_list lst =
  let arr = Array.of_list lst in
  let n = Array.length arr in
  for i = n - 1 downto 1 do
    let k = Random.int (i + 1) in
    let temp = arr.(k) in
    arr.(k) <- arr.(i);
    arr.(i) <- temp
  done;
  Array.to_list arr

let create_joker_deck path =
  let data = joker_data path in
  List.fold_left
    (fun acc lst ->
      match lst with
      | card_type :: condition :: cost :: value :: _ ->
          create_joker card_type condition (int_of_string cost)
            (int_of_string value)
          :: acc
      | _ -> acc)
    [] data
  |> List.rev

let joker_list path = ref (create_joker_deck path)
let randomize_list jlist = knuth_shuffle_list !jlist
let get_cond (_, cond, _, _) = cond
let get_card_type (card_type, _, _, _) = card_type
let cost_of (_, _, cost, _) = cost
let value_of (_, _, _, value) = value
let card_type_to_string = variant_to_string card_type_assoc

let condition_to_string cond =
  match cond with
  | Suite_check suit -> suit_to_string suit
  | Card_check rank -> fst (rank_to_string_int rank)
  | Hand h -> variant_to_string hands_assoc h
  | _ -> variant_to_string condition_assoc cond

let shuffled_deck = knuth_shuffle_list standard_deck

let card_type_to_string_simplified joker =
  let c = get_card_type joker in
  let cond = get_cond joker in
  let value = value_of joker in
  match c with
  | Chips -> "Adds " ^ string_of_int value ^ " to total chip amount"
  | Additive_Mult ->
      if cond = Money then
        "Adds " ^ string_of_int value
        ^ " to multiplier for every $5 you possess"
      else "Adds " ^ string_of_int value ^ " to multiplier"
  | Multiplicative_Mult ->
      "Multiplies " ^ string_of_int value ^ " to multiplier"
  | IncHandSize -> "Increases hand size by 1"
  | MoneyChange ->
      "Changes wallet balance by " ^ string_of_int value
      ^ " * multipler of joker card"

let print_card_simplified joker =
  let string_type =
    match get_cond joker with
    | Face -> (" if hand has a Jack, Queen, or King", false)
    | Odd -> (" if hand has a Ace, 3, 5, 7, or 9", false)
    | Even -> (" if hand has a 2, 4, 6, 8 or 10", false)
    | QueenCheck -> (" if hand has a Queen (scales with each Queen)", false)
    | Fibonacci -> (" if hand has a Ace, 2, 3, 5, or 8", false)
    | BlackBoard -> (" if all cards in hand are clubs or spades", false)
    | Arrowhead -> (" if hand has a spades (scales with each spades)", false)
    | OnyxAgate -> (" if hand a clubs (scales with each clubs)", false)
    | FlowerPot -> (" if hand has a Diamonds, Hearts, Clubs and Spades", false)
    | Baron -> (" if hand has a King (scales with Kings)", false)
    | Bull -> (" for each $1 you have", false)
    | Ancient -> (" if hand has the specified suit (randomized)", false)
    | Triboulet ->
        (" if hand has a Queen or King (scaled with each Queen/King)", false)
    | RoughGem | None | Money -> ("", false)
    | _ -> (" if hand has a ", true)
  in
  let c, cond, cost, value = joker in
  "Joker Ability: "
  ^ card_type_to_string_simplified joker
  ^ (if snd string_type then fst string_type ^ condition_to_string cond
     else fst string_type)
  ^ "\nCost: $" ^ string_of_int cost
