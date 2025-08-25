open OUnit2
open Final_project
open Hands
open Scoring
open Wallet
open Jokers
open HandPlay
open Card
open HandPlay
open Card

(** [string_of_list] allows the test functions to be able to output the result
    of list function we have implemented in a readable format*)
let rec string_of_list f lst =
  match lst with
  | [] -> "" (* Base case *)
  | h :: t -> f h ^ "," ^ string_of_list f t

(** [make_card_from_string str] is function that takes in a string that
    represents a Poker cards. Precondition: Card's format is rank, suit,
    bonus_type. The string appears as 'rank, suit, bonus_type'. RETURN: a
    Card.t. *)
let make_card_from_string card =
  match String.split_on_char ',' card with
  | [ h1; h2 ] -> Card.create_card h1 h2
  | _ -> failwith "Incorrect card input."

(** [make_card_list str] is function that takes in a string that represents a
    list of Poker cards. Precondition: Each card's format is rank, suit,
    bonus_type, separated by '|', such that the string appears as 'rank1, suit1,
    bonus_type1|rank2, suit2, bonus_type2|...'. RETURN: a Card.t list. *)
let make_card_list str =
  if str = "" then []
  else
    let list = String.split_on_char '|' str in
    List.map (fun x -> make_card_from_string x) list

(** [determine_hand_test] takes in a string representing a card list, as defined
    for the method [make_card_list], and checks that the hand type equals
    expected output [output]. *)
let determine_hand_test hand_list_string output =
  "Corerct Hand" >:: fun _ ->
  let card_lst = make_card_list hand_list_string in
  assert_equal output (determine_hand card_lst) ~printer:(fun x ->
      hands_to_string x)

(**[determine_value_test] takes in a string representation representing a card
   list in which we only want to extract the second value in the tuple and
   checks that the values that are detected for the inputted card list equals
   the expected [output] *)
let determine_value_test value_fn list_string output =
  "Correct values " >:: fun _ ->
  let cards = make_card_list list_string in
  assert_equal output
    (snd (value_fn cards))
    ~printer:(string_of_list string_of_int)

(**[determine_value_simp_test] takes in a string representation representing a
   card list and checks that the values that are detected for the inputted card
   list equals the expected [output] *)
let determine_value_simp_test value_fn list_string output =
  "Correct values " >:: fun _ ->
  let cards = make_card_list list_string in
  assert_equal output (value_fn cards) ~printer:(string_of_list string_of_int)

(**[determine_values] contains all the test cases for testing that the values of
   a hand of cards is what is expected*)
let determine_values =
  [
    determine_value_simp_test value_of_five_combo
      "Two,Spades|Three,Spades|Four,Spades|Five,Spades|Six,Spades"
      [ 2; 3; 4; 5; 6 ];
    determine_value_simp_test value_of_five_combo
      "Six,Spades|Five,Spades|Four,Spades|Three,Spades|Two,Spades"
      [ 6; 5; 4; 3; 2 ];
    determine_value_simp_test value_of_five_combo
      "Ace,Spades|Two,Spades|Three,Spades|Four,Spades|Five,Spades"
      [ 14; 2; 3; 4; 5 ];
    determine_value_simp_test value_of_five_combo
      "Ten,Hearts|Nine,Hearts|Eight,Hearts|Seven,Hearts|Three,Hearts"
      [ 10; 9; 8; 7; 3 ];
    determine_value_simp_test value_of_five_combo
      "Ten,Spades|Nine,Spades|Eight,Spades|Seven,Spades|Three,Spades"
      [ 10; 9; 8; 7; 3 ];
    determine_value_simp_test value_of_five_combo
      "Ten,Diamonds|Nine,Diamonds|Eight,Diamonds|Seven,Diamonds|Three,Diamonds"
      [ 10; 9; 8; 7; 3 ];
    determine_value_simp_test value_of_five_combo
      "Ten,Clubs|Nine,Clubs|Eight,Clubs|Seven,Diamonds|Three,Clubs"
      [ 10; 9; 8; 7; 3 ];
    determine_value_simp_test value_of_five_combo
      "Jack,Diamonds|Ten,Hearts|Nine,Spades|Eight,Clubs|Seven,Diamonds"
      [ 11; 10; 9; 8; 7 ];
    determine_value_simp_test value_of_five_combo
      "Ace,Hearts|King,Hearts|Queen,Hearts|Jack,Hearts|Ten,Hearts"
      [ 14; 13; 12; 11; 10 ];
    determine_value_simp_test value_of_five_combo
      "Three,Spades|Three,Hearts|Three,Diamonds|Two,Clubs|Two,Hearts"
      [ 3; 3; 3; 2; 2 ];
    determine_value_simp_test value_of_high_card
      "Ace,Clubs|Queen,Diamonds|Ten,Spades|Five,Hearts|Four,Spades" [ 14 ];
    determine_value_simp_test value_of_high_card
      "King,Spades|Jack,Clubs|Nine,Hearts|Six,Diamonds|Two,Clubs" [ 13 ];
    determine_value_simp_test value_of_high_card
      "Ten,Spades|Seven,Diamonds|Three,Clubs|Two,Hearts|Four,Spades" [ 10 ];
    determine_value_simp_test value_of_high_card
      "King,Hearts|Ten,Diamonds|Seven,Clubs|Three,Spades|Two,Hearts" [ 13 ];
    (* Two Pair *)
    determine_value_test value_of_two_pair
      "Four,Spades|Four,Hearts|Two,Clubs|Two,Diamonds|Nine,Hearts"
      [ 4; 4; 2; 2 ];
    determine_value_test value_of_two_pair
      "Five,Clubs|Five,Diamonds|Three,Hearts|Three,Spades|King,Spades"
      [ 5; 5; 3; 3 ];
    (* Pairs *)
    determine_value_test value_of_pair "Seven,Spades|Seven,Diamonds" [ 7; 7 ];
    determine_value_test value_of_pair "Seven,Spades|Five,Diamonds|Five,Spades"
      [ 5; 5 ];
    determine_value_test value_of_pair
      "Eight,Hearts|Seven,Spades|Seven,Spades|Two,Hearts" [ 7; 7 ];
    determine_value_test value_of_pair
      "Eight,Hearts|Seven,Spades|Two,Spades|Two,Hearts" [ 2; 2 ];
    determine_value_test value_of_pair
      "Nine,Hearts|Eight,Hearts|Seven,Spades|Two,Spades|Two,Hearts" [ 2; 2 ];
    (* Trips *)
    determine_value_test value_of_trips
      "Two,Spades|Three,Hearts|Three,Diamonds|Three,Spades" [ 3; 3; 3 ];
    determine_value_test value_of_trips
      "Three,Hearts|Three,Diamonds|Three,Spades|Two,Spades" [ 3; 3; 3 ];
    determine_value_test value_of_trips
      "Seven,Spades|Five,Spades|Two,Spades|Two,Hearts|Two,Diamonds" [ 2; 2; 2 ];
    determine_value_test value_of_trips
      "Ace,Spades|Seven,Spades|Seven,Hearts|Seven,Diamonds|Five,Spades"
      [ 7; 7; 7 ];
    determine_value_test value_of_trips
      "Ace,Spades|Ace,Spades|Ace,Hearts|Seven,Diamonds|Five,Spades"
      [ 14; 14; 14 ];
    determine_value_test value_of_quads
      "Ace,Spades|Ace,Spades|Ace,Hearts|Ace,Diamonds|Five,Spades"
      [ 14; 14; 14; 14 ];
    determine_value_test value_of_quads
      "Queen,Hearts|Queen,Clubs|Queen,Diamonds|Queen,Spades|Two,Hearts"
      [ 12; 12; 12; 12 ];
    determine_value_simp_test value_of_five_combo
      "Ten,Spades|Ten,Hearts|Ten,Clubs|Three,Diamonds|Three,Spades"
      [ 10; 10; 10; 3; 3 ];
    determine_value_simp_test value_of_five_combo
      "King,Spades|Nine,Spades|Seven,Spades|Four,Spades|Two,Spades"
      [ 13; 9; 7; 4; 2 ];
    determine_value_simp_test value_of_high_card
      "Ace,Clubs|Ten,Diamonds|Seven,Hearts|Four,Spades|Two,Hearts" [ 14 ];
  ]

(**[deteremine_hands] contains all the test cases for testing that our functions
   can reliably determine the hand type of a hand of cards *)
let determine_hands =
  [
    determine_hand_test "Two,Spades" HighCard;
    determine_hand_test "Five,Spades|Three,Spades|Two,Hearts" HighCard;
    determine_hand_test "Two,Spades|Two,Hearts" Pair;
    determine_hand_test "Three,Spades|Two,Spades|Two,Hearts" Pair;
    determine_hand_test "Eight,Hearts|Seven,Spades|Seven,Spades|Two,Hearts" Pair;
    determine_hand_test
      "Jack,Spades|Nine,Spades|Five,Hearts|Two,Hearts|Two,Hearts" Pair;
    determine_hand_test
      "Four,Spades|Four,Hearts|Three,Hearts|Two,Spades|Two,Hearts" TwoPair;
    determine_hand_test
      "Five,Spades|Four,Spades|Four,Hearts|Two,Spades|Two,Hearts" TwoPair;
    determine_hand_test
      "Seven,Spades|Five,Spades|Two,Spades|Two,Hearts|Two,Diamonds" ThreeOfAKind;
    determine_hand_test "Two,Spades|Two,Hearts|Two,Diamonds" ThreeOfAKind;
    determine_hand_test "Two,Spades|Three,Hearts|Three,Diamonds|Three,Spades"
      ThreeOfAKind;
    determine_hand_test "Two,Spades|Two,Hearts|Two,Diamonds|Two,Clubs"
      FourOfAKind;
    determine_hand_test "Ace,Diamonds|Eight,Spades|Six,Diamonds|Two,Spades"
      HighCard;
    determine_hand_test
      "Two,Spades|Three,Hearts|Four,Diamonds|Five,Clubs|Six,Clubs" Straight;
    determine_hand_test
      "Queen,Spades|Jack,Hearts|Ten,Diamonds|Nine,Clubs|Eight,Clubs" Straight;
    determine_hand_test
      "Ace,Spades|King,Hearts|Queen,Diamonds|Jack,Clubs|Ten,Clubs" Straight;
    determine_hand_test
      "Two,Spades|Three,Spades|Four,Spades|Five,Spades|Six,Spades" StraightFlush;
    determine_hand_test
      "Ten,Spades|Three,Spades|Four,Spades|Five,Spades|Six,Spades" Flush;
    determine_hand_test
      "Ten,Diamonds|Three,Diamonds|Four,Diamonds|Five,Diamonds|Six,Diamonds"
      Flush;
    determine_hand_test "Ten,Clubs|Three,Clubs|Four,Clubs|Five,Clubs|Six,Clubs"
      Flush;
    determine_hand_test
      "Ten,Hearts|Three,Hearts|Four,Hearts|Five,Hearts|Six,Hearts" Flush;
    determine_hand_test
      "Eight,Diamonds|Eight,Spades|Eight,Spades|Nine,Diamonds|Nine,Spades"
      FullHouse;
    determine_hand_test
      "Ace,Diamonds|Ace,Spades|Ace,Spades|King,Diamonds|King,Spades" FullHouse;
    determine_hand_test
      "Eight,Diamonds|Eight,Spades|Nine,Spades|Nine,Diamonds|Nine,Clubs"
      FullHouse;
    determine_hand_test
      "Ace,Diamonds|Eight,Spades|Seven,Spades|Six,Diamonds|Two,Spades" HighCard;
  ]

(** [print_int_list] is a function that takes in an integer list and returns a
    readable format for that list*)
let print_int_list lst =
  List.fold_left (fun str x -> str ^ string_of_int x ^ " ") "" lst

(** [make_joker_list str] is function that takes in a string that represents a
    list of Joker cards. Precondition: Each card's properties is separated by
    commas, with cards separated by '|', such that the string appears as
    'field,field,field,field|field,field,field,field|...', with the last two
    fields of each card being integer. RETURN: a Joker.t list. *)
let make_joker_list str =
  if str = "" then []
  else
    let list = String.split_on_char '|' str in
    List.map
      (fun x ->
        match String.split_on_char ',' x with
        | [ h2; h3; h4; h5 ] ->
            Jokers.create_joker h2 h3 (int_of_string h4) (int_of_string h5)
        | _ -> failwith "Invalid test input format")
      list

(**[test_money_joker] specifically tests for the money joker as it has to use
   the current wallet balance to calculate the score*)
let test_money_joker list_string plist_string input output =
  "Correct turn score for value " ^ string_of_float output >:: fun _ ->
  let _ = Wallet.set_amount input in
  let card_lst = make_card_list list_string in
  let poker_lst = make_joker_list plist_string in
  assert_equal output
    (get_turn_score card_lst poker_lst false)
    ~printer:string_of_float

(**[test_misprint_joker] takes in a list of cards that represents the hand and a
   list of joker cards and tests if the misprint joker is correctly creating a
   random multiplier from 0 to 23 inclusive*)
let test_misprint_joker plist_string =
  "Misprint joker test" >:: fun _ ->
  let poker_lst = make_joker_list plist_string in
  let value = Jokers.value_of (List.hd poker_lst) in
  assert_equal true (value > -1 && value < 24) ~printer:string_of_bool

(**[test_ancient_joker] takes in a list of cards that represents the hand and a
   list of joker cards tests that a valid suite is calculated for the joker
   condition*)
let test_ancient_joker list_string plist_string possible_output =
  "Test Ancient Joker" >:: fun _ ->
  let card_lst = make_card_list list_string in
  let poker_lst = make_joker_list plist_string in
  let output = get_turn_score card_lst poker_lst false in
  let matches = List.exists (fun x -> x = output) possible_output in
  assert_equal true matches ~printer:string_of_bool

(**[test_rough_gem_joker] specifically tests for the RoughGem joker to check
   that the current money held correctly increases in proportion to Diamonds
   held*)
let test_rough_gem_joker list_string plist_string input =
  "Testing Rough Gem Joker" >:: fun _ ->
  let _ = Wallet.set_amount 10 in
  let card_lst = make_card_list list_string in
  let poker_lst = make_joker_list plist_string in
  let _ = get_turn_score card_lst poker_lst false in
  assert_equal (10 + input) (Wallet.check_balance ()) ~printer:string_of_int

(**[get_turn_score_test] takes in a list of cards and a list of poker cards and
   checks that the score generated from the provided list of cards and applied
   poker cards matched the expected [output]. *)
let get_turn_score_test list_string plist_string output input =
  "Correct turn score for value " ^ string_of_float output >:: fun _ ->
  let card_lst = make_card_list list_string in
  let poker_lst = make_joker_list plist_string in
  assert_equal output
    (get_turn_score card_lst poker_lst input)
    ~printer:string_of_float

(** [joker_score] contains all the test cases for testing the joker card
    implementations *)
let joker_score =
  [
    get_turn_score_test
      "Five,Spades|Four,Spades|Four,Hearts|Two,Spades|Two,Hearts"
      "Chips,FullHouse,10,10" 64. false;
    get_turn_score_test
      "Five,Spades|Four,Spades|Four,Hearts|Two,Spades|Two,Hearts"
      "Chips,FullHouse,20,20" 64. false;
    get_turn_score_test "Two,Spades|Two,Hearts|Two,Diamonds|Two,Clubs"
      "Chips,FullHouse,10,0" 476. false;
    get_turn_score_test
      "Six,Clubs|Five,Clubs|Four,Diamonds|Three,Hearts|Two,Spades"
      "Chips,FullHouse,10,0" 200. false;
    get_turn_score_test
      "Six,Spades|Five,Spades|Four,Spades|Three,Spades|Two,Spades"
      "Chips,FullHouse,10,0" 960. false;
    get_turn_score_test
      "Ten,Spades|Six,Spades|Five,Spades|Four,Spades|Three,Spades"
      "Chips,FullHouse,10,0" 252. false;
    get_turn_score_test
      "Nine,Diamonds|Nine,Spades|Eight,Diamonds|Eight,Spades|Eight,Spades"
      "Chips,FullHouse,10,0" 328. false;
    get_turn_score_test
      "Nine,Diamonds|Nine,Spades|Eight,Diamonds|Eight,Spades|Eight,Spades"
      "Chips,FullHouse,10,30" 448. false;
    get_turn_score_test
      "Nine,Diamonds|Nine,Spades|Eight,Diamonds|Eight,Spades|Eight,Spades"
      "Chips,FullHouse,10,10" 368. false;
    get_turn_score_test
      "Nine,Diamonds|Nine,Spades|Eight,Diamonds|Eight,Spades|Eight,Spades"
      "Additive_Mult,FullHouse,10,5" 738. false;
    get_turn_score_test
      "Nine,Diamonds|Nine,Spades|Eight,Diamonds|Eight,Spades|Eight,Spades"
      "Multiplicative_Mult,FullHouse,10,5" 1640. false;
    get_turn_score_test
      "Nine,Diamonds|Nine,Spades|Eight,Diamonds|Eight,Spades|Eight,Spades"
      "Additive_Mult,FullHouse,10,5|Chips,FullHouse,10,10" 828. false;
    get_turn_score_test
      "Nine,Diamonds|Nine,Spades|Eight,Diamonds|Eight,Spades|Eight,Spades"
      "Multiplicative_Mult,FullHouse,10,5|Chips,FullHouse,10,10" 1840. false;
    get_turn_score_test
      "Nine,Diamonds|Nine,Spades|Eight,Diamonds|Eight,Spades|Eight,Spades"
      "Multiplicative_Mult,FullHouse,10,5|Chips,FullHouse,10,10|Additive_Mult,FullHouse,10,5"
      4140. false;
    get_turn_score_test
      "Nine,Diamonds|Nine,Spades|Eight,Diamonds|Eight,Spades|Eight,Spades"
      "Chips,Suite_check Diamonds,10,10" 368. false;
    get_turn_score_test "Nine,Spades" "Chips,Suite_check Spades,10,10" 24. false;
    get_turn_score_test "Nine,Clubs" "Chips,Suite_check Clubs,10,10" 24. false;
    get_turn_score_test "Nine,Diamonds" "Chips,Suite_check Diamonds,10,10" 24.
      false;
    get_turn_score_test "Nine,Hearts" "Chips,Suite_check Hearts,10,10" 24. false;
    get_turn_score_test
      "Nine,Diamonds|Nine,Spades|Eight,Diamonds|Eight,Spades|Eight,Spades"
      "Chips,Suite_check Hearts,10,10" 328. false;
    get_turn_score_test
      "Nine,Diamonds|Nine,Spades|Eight,Diamonds|Eight,Spades|Eight,Spades"
      "Chips,StraightFlush,10,10" 328. false;
    get_turn_score_test
      "Six,Spades|Five,Spades|Four,Spades|Three,Spades|Two,Spades"
      "Additive_Mult,StraightFlush,10,5|Chips,StraightFlush,10,10" 1690. false;
    get_turn_score_test
      "Six,Spades|Five,Spades|Four,Hearts|Three,Spades|Two,Spades"
      "Additive_Mult,StraightFlush,10,5|Chips,StraightFlush,10,10" 200. false;
    get_turn_score_test
      "Six,Spades|Five,Spades|Four,Spades|Three,Spades|Two,Spades"
      "Additive_Mult,FourOfAKind,10,10" 960. false;
    get_turn_score_test "Two,Spades|Two,Hearts|Two,Diamonds|Two,Clubs"
      "Additive_Mult,FourOfAKind,10,10" 1156. false;
    get_turn_score_test
      "Ten,Spades|Six,Spades|Five,Spades|Four,Spades|Three,Spades"
      "Chips,Flush,10,10|Multiplicative_Mult,Flush,10,10" 2920. false;
    get_turn_score_test
      "Ace,Spades|King,Hearts|Queen,Diamonds|Jack,Clubs|Ten,Clubs"
      "Multiplicative_Mult,Straight,10,5" 1800. false;
    get_turn_score_test "Two,Spades|Two,Hearts|Two,Diamonds"
      "Additive_Mult,Straight,10,5|Additive_Mult,ThreeOfAKind,10,5" 288. false;
    get_turn_score_test
      "Jack,Spades|Nine,Spades|Five,Hearts|Two,Hearts|Two,Hearts"
      "Multiplicative_Mult,Pair,10,5|Additive_Mult,TwoPair,10,5" 140. false;
    get_turn_score_test
      "Five,Spades|Four,Spades|Four,Hearts|Two,Spades|Two,Hearts"
      "Multiplicative_Mult,Pair,10,5|Additive_Mult,TwoPair,10,5" 1120. false;
    get_turn_score_test "Two,Spades|Two,Hearts|Two,Diamonds|Two,Clubs"
      "Chips,TwoPair,10,10|Chips,FourOfAKind,10,10" 616. false;
    get_turn_score_test "Two,Spades|Two,Hearts|Two,Diamonds|Two,Clubs"
      "Chips,Card_check Queen,10,10" 476. false;
    get_turn_score_test "Two,Spades|Two,Hearts|Two,Diamonds|Two,Clubs"
      "Chips,Card_check Ace,10,10" 476. false;
    get_turn_score_test "Ace,Spades|Ace,Hearts|Ace,Diamonds|Ace,Clubs"
      "Chips,Card_check Ace,10,10" 882. false;
    (*Testing money joker*)
    test_money_joker "Ace,Spades|Ace,Hearts|Ace,Diamonds|Ace,Clubs"
      "Additive_Mult,Money,10,2" 10 1276.;
    (*Test face joker*)
    get_turn_score_test "Ace,Spades|Ace,Hearts|Ace,Diamonds|Ace,Clubs"
      "Chips,Face,10,10" 812. false;
    get_turn_score_test "King,Spades|King,Hearts|King,Diamonds|King,Clubs"
      "Chips,Face,10,10" 1064. false;
    get_turn_score_test "Queen,Spades|Queen,Hearts|Queen,Diamonds|Queen,Clubs"
      "Chips,Face,10,10" 1036. false;
    get_turn_score_test "King,Hearts|King,Diamonds|Queen,Clubs|Queen,Spades"
      "Chips,Face,10,10" 220. false;
    (*Test odd joker*)
    get_turn_score_test "Ace,Spades|Ace,Hearts|Ace,Diamonds|Ace,Clubs"
      "Chips,Odd,10,31" 1680. false;
    get_turn_score_test "Ace,Spades" "Chips,Odd,10,31" 50. false;
    get_turn_score_test "Ace,Spades|Ace,Diamonds|Ace,Clubs|Three,Hearts"
      "Chips,Odd,10,31" 588. false;
    get_turn_score_test "Ace,Spades|Four,Clubs|Three,Diamonds|Two,Hearts"
      "Chips,Odd,10,31" 81. false;
    get_turn_score_test
      "Five,Spades|Four,Spades|Four,Hearts|Two,Spades|Two,Hearts"
      "Chips,Odd,10,31" 126. false;
    (*Test even joker*)
    get_turn_score_test "Ace,Spades|Ace,Hearts|Ace,Diamonds|Ace,Clubs"
      "Additive_Mult,Even,10,2" 812. false;
    get_turn_score_test "Two,Spades|Two,Hearts|Two,Diamonds|Two,Clubs"
      "Additive_Mult,Even,10,2" 1020. false;
    get_turn_score_test "Two,Spades" "Additive_Mult,Even,10,2" 21. false;
    get_turn_score_test "Ace,Spades|Ace,Diamonds|Ace,Clubs|Three,Hearts"
      "Chips,Even,10,31" 216. false;
    get_turn_score_test "Ace,Spades|Four,Clubs|Three,Diamonds|Two,Hearts"
      "Additive_Mult,Even,10,2" 95. false;
    get_turn_score_test
      "Five,Spades|Four,Spades|Four,Hearts|Two,Spades|Two,Hearts"
      "Additive_Mult,Even,10,2" 320. false;
    (*Test QueenCheck Joker*)
    get_turn_score_test "Ace,Spades|Four,Clubs|Three,Diamonds|Two,Hearts"
      "Additive_Mult,QueenCheck,10,13" 19. false;
    get_turn_score_test "Queen,Spades|Four,Clubs|Three,Diamonds|Two,Hearts"
      "Additive_Mult,QueenCheck,10,13" 238. false;
    get_turn_score_test "Queen,Spades|Queen,Hearts|Four,Clubs|Three,Diamonds"
      "Additive_Mult,QueenCheck,10,13" 952. false;
    (*Test Misprint Joker*)
    test_misprint_joker "Additive_Mult,HighCard,10,1";
    (*Test Fibonacci Joker*)
    get_turn_score_test "Queen,Spades|Queen,Hearts|Four,Clubs|Three,Diamonds"
      "Additive_Mult,Fibonacci,10,8" 340. false;
    get_turn_score_test "Queen,Spades|Queen,Hearts|Six,Diamonds|Four,Clubs"
      "Additive_Mult,Fibonacci,10,8" 68. false;
    (*Test Blackboard Joker*)
    get_turn_score_test "Queen,Spades|Queen,Hearts|Six,Diamonds|Four,Clubs"
      "Multiplicative_Mult,BlackBoard,10,3" 68. false;
    get_turn_score_test "Queen,Spades|Queen,Clubs|Six,Spades|Four,Clubs"
      "Multiplicative_Mult,BlackBoard,10,3" 204. false;
    (*Test Arrowhead Joker*)
    get_turn_score_test "Queen,Spades|Queen,Clubs|Six,Spades|Four,Clubs"
      "Chips,Arrowhead,10,50" 268. false;
    get_turn_score_test "Queen,Hearts|Queen,Clubs|Six,Spades|Four,Clubs"
      "Chips,Arrowhead,10,50" 168. false;
    get_turn_score_test "Queen,Hearts|Queen,Diamonds|Six,Hearts|Four,Clubs"
      "Chips,Arrowhead,10,50" 68. false;
    (*Test OnyxAgate Joker*)
    get_turn_score_test "Queen,Spades|Queen,Clubs|Six,Spades|Four,Clubs"
      "Additive_Mult,OnyxAgate,10,7" 544. false;
    get_turn_score_test "Queen,Hearts|Queen,Hearts|Six,Spades|Four,Clubs"
      "Additive_Mult,OnyxAgate,10,7" 306. false;
    get_turn_score_test "Queen,Hearts|Queen,Diamonds|Six,Hearts|Four,Hearts"
      "Additive_Mult,OnyxAgate,10,7" 68. false;
    (*Test FlowerPot Joker*)
    get_turn_score_test "Queen,Hearts|Queen,Diamonds|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,FlowerPot,10,3" 68. false;
    get_turn_score_test "Queen,Hearts|Queen,Diamonds|Six,Clubs|Four,Spades"
      "Multiplicative_Mult,FlowerPot,10,3" 204. false;
    (*Test Baron Joker*)
    get_turn_score_test "Queen,Hearts|Queen,Diamonds|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,Baron,10,2" 68. false;
    get_turn_score_test "King,Hearts|King,Diamonds|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,Baron,10,2" 288. false;
    get_turn_score_test
      "King,Hearts|Queen,Hearts|Queen,Diamonds|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,Baron,10,2" 136. false;
    (*Test Bull Joker*)
    test_money_joker "Ace,Spades|Ace,Hearts|Ace,Diamonds|Ace,Clubs"
      "Chips,Bull,10,2" 100 2212.;
    test_money_joker "Ace,Spades|Ace,Hearts|Ace,Diamonds|Ace,Clubs"
      "Chips,Bull,10,2" 10 952.;
    (*Test Ancient Joker*)
    test_ancient_joker
      "King,Hearts|Queen,Hearts|Queen,Diamonds|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,Ancient,10,2" [ 68.; 136.; 544. ];
    test_ancient_joker "Queen,Spades|Queen,Hearts|Four,Clubs|Three,Diamonds"
      "Multiplicative_Mult,Ancient,10,2" [ 136. ];
    (*Test RoughGem Joker*)
    test_rough_gem_joker "Ace,Spades|Ace,Hearts|Ace,Diamonds|Ace,Clubs"
      "MoneyChange,RoughGem,10,1" 1;
    test_rough_gem_joker
      "Ace,Diamonds|King,Diamonds|Queen,Diamonds|Jack,Diamonds"
      "MoneyChange,RoughGem,10,1" 4;
    (*Test Condition Jokers*)
    (*TwoPair*)
    get_turn_score_test
      "King,Hearts|Queen,Hearts|Queen,Diamonds|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,TwoPair,10,2" 68. false;
    get_turn_score_test
      "King,Hearts|Jack,Hearts|Jack,Diamonds|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,TwoPair,10,2" 64. false;
    get_turn_score_test
      "King,Hearts|King,Diamonds|Queen,Hearts|Queen,Diamonds|Six,Hearts"
      "Multiplicative_Mult,TwoPair,10,2" 280. false;
    (*ThreeOfAKind*)
    get_turn_score_test
      "King,Hearts|Queen,Hearts|Queen,Diamonds|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,ThreeOfAKind,10,2" 68. false;
    get_turn_score_test
      "King,Hearts|King,Diamonds|King,Clubs|Queen,Diamonds|Six,Hearts"
      "Multiplicative_Mult,ThreeOfAKind,10,2" 414. false;
    get_turn_score_test
      "Ten,Hearts|Ten,Diamonds|Ten,Clubs|Seven,Diamonds|Six,Hearts"
      "Multiplicative_Mult,ThreeOfAKind,10,4" 720. false;
    (*Flush*)
    get_turn_score_test
      "King,Hearts|Queen,Hearts|Queen,Diamonds|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,Flush,10,2" 68. false;
    get_turn_score_test
      "Queen,Hearts|Jack,Hearts|Seven,Hearts|Six,Hearts|Five,Hearts"
      "Multiplicative_Mult,Flush,10,2" 608. false;
    get_turn_score_test
      "Six,Hearts|Five,Hearts|Four,Hearts|Three,Hearts|Two,Hearts"
      "Additive_Mult,Flush,10,10" 2160. false;
    (*Straight*)
    get_turn_score_test
      "King,Hearts|Queen,Hearts|Queen,Diamonds|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,Straight,10,2" 68. false;
    get_turn_score_test
      "King,Hearts|Queen,Diamonds|Jack,Clubs|Ten,Diamonds|Nine,Hearts"
      "Multiplicative_Mult,Straight,10,2" 680. false;
    (*Test Triboulet Joker*)
    get_turn_score_test
      "Ace,Hearts|Ace,Diamonds|King,Hearts|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,Triboulet,10,2" 152. false;
    get_turn_score_test
      "Ace,Hearts|Queen,Hearts|Queen,Diamonds|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,Triboulet,10,2" 272. false;
    get_turn_score_test
      "King,Hearts|Queen,Hearts|Queen,Diamonds|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,Triboulet,10,2" 408. false;
    get_turn_score_test
      "Ace,Hearts|Ace,Hearts|Ace,Diamonds|Six,Hearts|Four,Hearts"
      "Multiplicative_Mult,Triboulet,10,2" 216. false;
    (*Test running multiple jokers at the same time*)
    get_turn_score_test
      "King,Hearts|Queen,Hearts|Jack,Hearts|Ten,Hearts|Nine,Hearts"
      "Multiplicative_Mult,Straight,10,2|Multiplicative_Mult,Flush,10,2|Additive_Mult,StraightFlush,10,10"
      11160. false;
  ]

(** [test_print_card_simplified] is a function that takes in a string
    representation of a joker and tests that it is created correctly and as
    expected *)
let test_print_card_simplified joker_string output =
  "Correct string of card simplified: " ^ joker_string >:: fun _ ->
  let joker =
    (fun x ->
      match String.split_on_char ',' x with
      | [ h2; h3; h4; h5 ] ->
          Jokers.create_joker h2 h3 (int_of_string h4) (int_of_string h5)
      | _ -> failwith "Invalid test input format")
      joker_string
  in
  assert_equal output (Jokers.print_card_simplified joker) ~printer:(fun x -> x)

(** [joker_string] contains the test cases for testing that the string
    representation of the inputted jokers is as expected *)
let joker_string =
  [
    test_print_card_simplified "Chips,Suite_check Diamonds,10,10"
      "Joker Ability: Adds 10 to total chip amount if hand has a Diamonds\n\
       Cost: $10";
    test_print_card_simplified "Multiplicative_Mult,Card_check Seven,10,5"
      "Joker Ability: Multiplies 5 to multiplier if hand has a Seven\nCost: $10";
    test_print_card_simplified "Multiplicative_Mult,FullHouse,10,5"
      "Joker Ability: Multiplies 5 to multiplier if hand has a FullHouse\n\
       Cost: $10";
    test_print_card_simplified "Additive_Mult,StraightFlush,10,10"
      "Joker Ability: Adds 10 to multiplier if hand has a StraightFlush\n\
       Cost: $10";
    test_print_card_simplified "Chips,Flush,10,5"
      "Joker Ability: Adds 5 to total chip amount if hand has a Flush\n\
       Cost: $10";
    test_print_card_simplified "Multiplicative_Mult,Straight,10,5"
      "Joker Ability: Multiplies 5 to multiplier if hand has a Straight\n\
       Cost: $10";
    test_print_card_simplified "Multiplicative_Mult,ThreeOfAKind,10,5"
      "Joker Ability: Multiplies 5 to multiplier if hand has a ThreeOfAKind\n\
       Cost: $10";
    test_print_card_simplified "Additive_Mult,TwoPair,10,5"
      "Joker Ability: Adds 5 to multiplier if hand has a TwoPair\nCost: $10";
    test_print_card_simplified "Additive_Mult,Pair,10,5"
      "Joker Ability: Adds 5 to multiplier if hand has a Pair\nCost: $10";
    test_print_card_simplified "Chips,HighCard,10,5"
      "Joker Ability: Adds 5 to total chip amount if hand has a HighCard\n\
       Cost: $10";
  ]

(** [wallet_add] tests that the expected [output] is what is in the wallet by
    the end of the first round if the player wins *)
let wallet_add output =
  "Correct value for round 1" >:: fun _ ->
  assert_equal output
    (reset ();
     add_reward ())
    ~printer:string_of_int

(** [wallet_add_check_add] tests that the expected [output] is what is in the
    wallet by the end of the second round if the player wins *)
let wallet_add_check_add output =
  "Correct wallet value round 2" >:: fun _ ->
  assert_equal output
    (reset ();
     let a = add_reward () in
     let b = check_balance () in
     let c = add_reward () in
     [ a; b; c ])
    ~printer:print_int_list

(**[test_3] Given the expected output, check that the series of operations of adding reward, checking balance and adding reward again returns the right results. *)
let test_3 output =
  "Correct wallet value after round 3" >:: fun _ ->
  assert_equal output
    (reset ();
     let a = add_reward () in
     let b = check_balance () in
     let c = add_reward () in
     let f = check_balance () in
     [ a; b; c; f ])
    ~printer:print_int_list

(**[test_4] Given the expected output, check that the series of operations of adding reward, checking balance and adding reward again and setting the amount returns the right results.*)
let test_4 output =
  "Correct wallet value after round 4" >:: fun _ ->
  assert_equal output
    (reset ();
     let a = add_reward () in
     let b = check_balance () in
     let c = add_reward () in
     let e = set_amount 3 in
     let f = check_balance () in
     [ a; b; c; e; f ])
    ~printer:print_int_list

(**[test_5] Given the expected output, check that the series of operations of adding reward, checking balance and setting amount and checking balance returns the right results.*)
let test_5 output =
  "Correct wallet value round 5" >:: fun _ ->
  assert_equal output
    (reset ();
     let a = add_reward () in
     let b = check_balance () in
     let c = set_amount (-5) in
     let d = check_balance () in
     [ a; b; c; d ])
    ~printer:print_int_list

(**[test_6] Given the expected output, check that the series of operations of setting amount, adding reward and checking balance returns the right results.*)
let test_6 =
  "Correct wallet value round 4" >:: fun _ ->
  assert_equal [ 4; 9; 9 ]
    (let a = set_amount 4 in
     let b = add_reward () in
     let c = check_balance () in
     [ a; b; c ])
    ~printer:print_int_list

let wallet_test =
  [
    wallet_add 5;
    wallet_add_check_add [ 5; 5; 11 ];
    test_3 [ 5; 5; 11; 11 ];
    test_4 [ 5; 5; 11; 3; 3 ];
    test_5 [ 5; 5; -1; 5 ];
    test_6;
  ]

(** [test_voucher_effect s v i e b] tests that voucher applies its effect to the
    global variable *)
let test_voucher_effect state voucher init expected b =
  "Test Voucher effect" >:: fun _ ->
  state := init;
  Voucher.apply_voucher voucher;
  let actual = !state in
  if b then assert_equal expected actual ~printer:string_of_int
  else assert_equal false (actual = expected)

let voucher_tests =
  [
    (* hand_voucher tests *)
    test_voucher_effect Voucher.num_of_hands Voucher.hand_voucher 4 5 true;
    test_voucher_effect Voucher.num_of_hands Voucher.hand_voucher 4 4 false;
    test_voucher_effect Voucher.num_of_hands Voucher.hand_voucher 0 1 true;
    test_voucher_effect Voucher.num_of_hands Voucher.hand_voucher 5 4 false;
    test_voucher_effect Voucher.num_of_hands Voucher.hand_voucher 2 4 false;
    (* paint_brush tests *)
    test_voucher_effect HandPlay.hand_limit Voucher.paint_brush 2 4 false;
    test_voucher_effect HandPlay.hand_limit Voucher.paint_brush 4 5 true;
    test_voucher_effect HandPlay.hand_limit Voucher.paint_brush 0 0 false;
    (* anti tests *)
    test_voucher_effect Inventory.inventory_size Voucher.anti 2 3 true;
    test_voucher_effect Inventory.inventory_size Voucher.anti 1 2 true;
    test_voucher_effect Inventory.inventory_size Voucher.anti 0 1 true;
    test_voucher_effect Inventory.inventory_size Voucher.anti 2 2 false;
    test_voucher_effect Inventory.inventory_size Voucher.anti 3 5 false;
    (* overstock tests *)
    test_voucher_effect Voucher.shop_size Voucher.overstock 2 3 true;
    test_voucher_effect Voucher.shop_size Voucher.overstock 0 1 true;
    test_voucher_effect Voucher.shop_size Voucher.overstock 5 5 false;
    test_voucher_effect Voucher.shop_size Voucher.overstock 3 5 false;
    (* reroll tests *)
    test_voucher_effect Voucher.reroll_cost Voucher.reroll 5 3 true;
    test_voucher_effect Voucher.reroll_cost Voucher.reroll 4 2 true;
    test_voucher_effect Voucher.reroll_cost Voucher.reroll 2 0 true;
    test_voucher_effect Voucher.reroll_cost Voucher.reroll 5 5 false;
    test_voucher_effect Voucher.reroll_cost Voucher.reroll 5 2 false;
  ]

(** [test_planet planet hand apply_n init_chips init_mult expected_chips
    expected_mult]
    tests that the planet applies its bonus to the hand type *)
let test_planet planet hand apply_n init_chips init_mult expected_chips
    expected_mult =
  "Test Planet " >:: fun _ ->
  let stat_ref = List.assoc hand !Scoring.hand_stats in
  stat_ref := { !stat_ref with base_chips = init_chips; mult = init_mult };
  for _ = 1 to apply_n do
    Scoring.add_planet_bonus hand (Planet.chips planet) (Planet.mult planet)
  done;
  let final = !stat_ref in
  assert_equal expected_chips final.base_chips ~printer:string_of_int;
  assert_equal expected_mult final.mult ~printer:string_of_float

let planet_tests =
  [
    test_planet Planet.pluto HighCard 1 5 1. 15 2.;
    test_planet Planet.pluto HighCard 2 5 1. 25 3.;
    test_planet Planet.pluto HighCard 3 5 1. 35 4.;
    test_planet Planet.mercury Pair 1 10 2. 25 3.;
    test_planet Planet.mercury Pair 2 10 2. 40 4.;
    test_planet Planet.mercury Pair 3 10 2. 55 5.;
    test_planet Planet.uranus TwoPair 1 20 2. 40 3.;
    test_planet Planet.uranus TwoPair 2 20 2. 60 4.;
    test_planet Planet.uranus TwoPair 3 20 2. 80 5.;
    test_planet Planet.venus ThreeOfAKind 1 30 3. 50 5.;
    test_planet Planet.venus ThreeOfAKind 2 30 3. 70 7.;
    test_planet Planet.venus ThreeOfAKind 3 30 3. 90 9.;
    test_planet Planet.saturn Straight 1 30 4. 60 7.;
    test_planet Planet.saturn Straight 2 30 4. 90 10.;
    test_planet Planet.saturn Straight 3 30 4. 120 13.;
    test_planet Planet.jupiter Flush 1 35 4. 50 6.;
    test_planet Planet.jupiter Flush 2 35 4. 65 8.;
    test_planet Planet.jupiter Flush 3 35 4. 80 10.;
    test_planet Planet.earth FullHouse 1 40 4. 65 6.;
    test_planet Planet.earth FullHouse 2 40 4. 90 8.;
    test_planet Planet.earth FullHouse 3 40 4. 115 10.;
    test_planet Planet.mars FourOfAKind 1 60 7. 90 10.;
    test_planet Planet.mars FourOfAKind 2 60 7. 120 13.;
    test_planet Planet.mars FourOfAKind 3 60 7. 150 16.;
    test_planet Planet.neptune StraightFlush 1 100 8. 140 12.;
    test_planet Planet.neptune StraightFlush 2 100 8. 180 16.;
    test_planet Planet.neptune StraightFlush 3 100 8. 220 20.;
    test_planet Planet.neptune StraightFlush 4 100 8. 260 24.;
  ]

(**[test_hand_size] tests if length of list of card hand is correct, based on
   different card lists that is made from their string forms. *)
let test_hand_size _ =
  assert_equal 0 (hand_size []);
  assert_equal 3
    (hand_size (make_card_list "Ace,Hearts|King,Spades|Queen,Diamonds"))

(**[test_string_to_command] tests turning string form of request for a card list
   into a card index list. *)
let test_string_to_command _ =
  assert_equal [ 1; 2; 3 ] (string_to_command "1,2,3");
  assert_equal [] (string_to_command "a,b,c")

(**[test_played_hand] tests if correct hand is returned from a card list request
   command string. *)
let test_played_hand _ =
  let hand =
    make_card_list "Ace,Hearts|King,Spades|Queen,Diamonds|Jack,Clubs|Ten,Hearts"
  in
  assert_equal
    (make_card_list "Ace,Hearts|Queen,Diamonds")
    (played_hand hand [ 1; 3 ]);
  assert_equal [] (played_hand hand [ 1; 3; 10 ]);
  assert_equal [] (played_hand hand [ 1; 1 ])

(**[test_draw_update_deck] tests updating deck of cards given a card list for
   the deck and a card list for the hand to be drawn.*)
let test_draw_update_deck _ =
  hand_limit := 3;
  let hand = make_card_list "Ace,Hearts|King,Spades" in
  let deck = make_card_list "Queen,Diamonds|Jack,Clubs|Ten,Hearts" in

  assert_equal
    (make_card_list "Jack,Clubs|Ten,Hearts")
    (draw_update_deck deck hand);

  hand_limit := 2;
  assert_equal deck (draw_update_deck deck hand);

  hand_limit := 5;
  assert_equal [] (draw_update_deck deck hand)

(**[test_draw_update_deck] tests updating hand of cards given a card list for
   the deck, a card list for the hand that draws from the deck.*)
let test_draw_update_hand _ =
  hand_limit := 3;
  let hand = make_card_list "Ace,Hearts|King,Spades" in
  let deck = make_card_list "Queen,Diamonds|Jack,Clubs|Ten,Hearts" in
  assert_equal
    (make_card_list "Ace,Hearts|King,Spades|Queen,Diamonds")
    (draw_update_hand deck hand);

  hand_limit := 2;
  assert_equal hand (draw_update_hand deck hand);

  hand_limit := 5;
  assert_equal
    (make_card_list
       "Ace,Hearts|King,Spades|Queen,Diamonds|Jack,Clubs|Ten,Hearts")
    (draw_update_hand deck hand)

(**[test_hand_after_discard] tests updating hand after discarding the given list
   of discarded cards from the given hand. *)
let test_hand_after_discard _ =
  let hand =
    make_card_list "Ace,Hearts|King,Spades|Queen,Diamonds|Jack,Clubs"
  in
  assert_equal
    (make_card_list "Ace,Hearts|Queen,Diamonds|Jack,Clubs")
    (hand_after_discard (make_card_list "King,Spades") hand []);
  assert_equal
    (make_card_list "Ace,Hearts|King,Spades")
    (hand_after_discard (make_card_list "Queen,Diamonds|Jack,Clubs") hand []);
  assert_equal hand (hand_after_discard (make_card_list "Ten,Hearts") hand [])

let handplay_tests =
  [
    "Hand size" >:: test_hand_size;
    "String to command" >:: test_string_to_command;
    "Played hand" >:: test_played_hand;
    "Draw update deck" >:: test_draw_update_deck;
    "Draw update hand" >:: test_draw_update_hand;
    "Hand after discard" >:: test_hand_after_discard;
  ]

(** [is_empty_test plist output] tests that a joker list is empty *)
let is_empty_test plist output =
  "Inventory is empty" >:: fun _ ->
  assert_equal output
    (Inventory.is_empty (make_joker_list plist))
    ~printer:string_of_bool

(** [add_test plist joker_str expected_str] tests that a joker is added to joker
    list *)
let add_test plist joker_str expected_str =
  "Prepend Joker" >:: fun _ ->
  Inventory.inventory_size := 5;
  let new_l = List.hd (make_joker_list joker_str) in
  assert_equal
    (make_joker_list expected_str)
    (Inventory.add new_l (make_joker_list plist))

(** [add_full_test plist joker_str] tests that Full is raised if the joker list
    is full*)
let add_full_test plist joker_str =
  "Add Joker Raises Full" >:: fun _ ->
  Inventory.inventory_size := 5;
  let new_joker = List.hd (make_joker_list joker_str) in
  assert_raises Inventory.Full (fun () ->
      ignore (Inventory.add new_joker (make_joker_list plist)))

let inventory_test =
  [
    is_empty_test "" true;
    is_empty_test "Multiplicative_Mult,Triboulet,10,2" false;
    add_test "" "Multiplicative_Mult,Triboulet,10,2"
      "Multiplicative_Mult,Triboulet,10,2";
    add_test "Multiplicative_Mult,Straight,10,2|Multiplicative_Mult,Flush,10,2"
      "Multiplicative_Mult,Triboulet,10,2"
      "Multiplicative_Mult,Triboulet,10,2|Multiplicative_Mult,Straight,10,2|Multiplicative_Mult,Flush,10,2";
    add_test
      "Multiplicative_Mult,Straight,10,2|Multiplicative_Mult,Flush,10,2|Multiplicative_Mult,Flush,10,4|Multiplicative_Mult,Flush,10,5"
      "Multiplicative_Mult,Triboulet,10,2"
      "Multiplicative_Mult,Triboulet,10,2|Multiplicative_Mult,Straight,10,2|Multiplicative_Mult,Flush,10,2|Multiplicative_Mult,Flush,10,4|Multiplicative_Mult,Flush,10,5";
    add_full_test
      "Multiplicative_Mult,Straight,10,2|Multiplicative_Mult,Flush,10,2|Multiplicative_Mult,Flush,10,4|Multiplicative_Mult,Flush,10,5|Multiplicative_Mult,Flush,10,1"
      "Multiplicative_Mult,Triboulet,10,2";
  ]

let all_tests =
  "tests"
  >::: List.flatten
         [
           determine_hands;
           determine_values;
           joker_score;
           joker_string;
           wallet_test;
           voucher_tests;
           planet_tests;
           handplay_tests;
           inventory_test;
         ]

let _ = run_test_tt_main all_tests
