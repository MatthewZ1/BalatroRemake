open Final_project
open Hands
open Card
open HandPlay
open String
open Jokers
open Wallet
open ANSITerminal
open Shop

type blind =
  | Small
  | Mid
  | Big

type stage =
  | Entry
  | ScoreSummary
  | Play_Input
  | Play_Turnscore of int
  | Shop_Entry
  | Shop_Voucher
  | Shop_Planet
  | Info
  | Inventory

type play_result =
  | Continue
  | RoundOver

type gameState = {
  mutable deck : card list;
  mutable hand : card list;
  mutable jokers : joker list;
  mutable blind_type : blind;
  mutable small_score : int;
  mutable score_needed : int;
  mutable score_current : int;
  mutable hand_count : int;
  mutable n_discards_remain : int;
  mutable round : int;
  mutable max_hand_count : int;
  mutable max_discards : int;
  mutable last_played_hand : card list;
}

let game_state =
  {
    deck = Jokers.shuffled_deck;
    hand = [];
    jokers = Inventory.empty;
    blind_type = Small;
    small_score = 300;
    score_needed = 300;
    score_current = 0;
    hand_count = 4;
    n_discards_remain = 3;
    round = 0;
    max_hand_count = !Voucher.num_of_hands;
    max_discards = 3;
    last_played_hand = [];
  }

(** [read_info_file] reads the text from a file named filename, filename format
    must be valid to run in main. *)
let read_info_file filename =
  try
    let channel = open_in filename in
    let content = ref "" in
    try
      while true do
        content := !content ^ input_line channel ^ "\n"
      done;
      !content
    with End_of_file ->
      close_in channel;
      !content
  with Sys_error _ -> "File not found"

let joker_list = ref (Shop.refresh ())

(** [get_list f lst] converts lst into a string using f *)
let get_list (to_string : 'a -> string) (lst : 'a list) : string =
  List.mapi
    (fun i item -> "[" ^ string_of_int (i + 1) ^ "] " ^ to_string item ^ "\n")
    lst
  |> String.concat ""

(** [header] clears the screen, prints the gameplay header. *)
let header () =
  set_cursor 1 1;
  erase Screen;
  print_endline "\n\n\n\n";
  print_string [ Bold ] "=== OCaml Balatro ==="

(** [show_status] prints the last completed round and wallet value. *)
let show_status () =
  Printf.printf "\nNext Round: %d  | Wallet: $%d\n" game_state.round
    (check_balance ())

(** [status_line] is used during play rounds to print basic information like
    number of turns, etc. *)
let status_line () =
  Printf.sprintf
    "\n\
     Round %d | Wallet $%d\n\
     Current Score: %d, Round Requirement: %d\n\
     Hands: %d | Discards: %d \n"
    game_state.round (check_balance ()) game_state.score_current
    game_state.score_needed game_state.hand_count game_state.n_discards_remain

(** [score_summary] returns the round score *)
let score_summary () =
  header ();
  show_status ();
  Printf.printf
    "Round Score: %d, Round Requirement: %d\n\
     %s\n\
     Options:\n\
     [E]ntry [I]nfo [Q]uit\n"
    game_state.score_current game_state.score_needed
    (if game_state.score_current >= game_state.score_needed then
       "You just won the round!"
     else "The next round looms ahead...");
  read_line ()

(** [player_input] handles the player playing cards. *)
let player_input () =
  header ();
  print_endline (status_line ());
  print_endline
    ((get_list (fun (r, s) ->
          fst (rank_to_string_int r) ^ ", " ^ suit_to_string s))
       game_state.hand);
  print_endline (read_info_file "data/play.txt");
  read_line ()

(** [draw_ui_state] draws the UI state for all stages except for shop. *)
let draw_ui_state = function
  | Entry ->
      header ();
      show_status ();
      print_endline "\nOptions: [S]hop  [P]lay  [I]nfo [Q]uit\n";
      flush stdout;
      read_line ()
  | ScoreSummary -> score_summary ()
  | Play_Input -> player_input ()
  | Play_Turnscore score ->
      header ();
      print_endline (status_line ());
      ignore
        (Scoring.get_turn_score game_state.last_played_hand game_state.jokers
           true);
      Printf.printf
        "The hand you played earns a score of %d!\n\nOptions: [P]lay [I]nfo\n"
        score;
      read_line ()
  | Info ->
      header ();
      print_endline ("\n" ^ read_info_file "data/info.txt");
      read_line ()
  | Inventory -> begin
      print_endline "=========== Inventory =============\nJoker List:";
      Printf.printf "\n%s\n"
        (get_list Jokers.print_card_simplified game_state.jokers);
      print_endline "===================================";
      print_endline "Press any letter to return to previous page.";
      read_line ()
    end
  | _ ->
      header ();
      print_endline "\n";
      read_line ()

(**[update_hands_and_deck] updates current hand and deck after one turn. *)
let update_hands_and_deck () =
  let hand_temp = game_state.hand in
  game_state.hand <- draw_update_hand game_state.deck game_state.hand;
  game_state.deck <- draw_update_deck game_state.deck hand_temp

(**[validate_play] validates length of list of played cards. *)
let validate_play cards = List.length cards >= 1 && List.length cards <= 5

(**[play_hand] updates and returns the int form of the current play score. *)
let play_hand cards_to_play =
  game_state.last_played_hand <- cards_to_play;
  let played_score =
    int_of_float (Scoring.get_turn_score cards_to_play game_state.jokers true)
  in
  let hand_after =
    HandPlay.hand_after_discard cards_to_play game_state.hand []
  in
  game_state.score_current <- game_state.score_current + played_score;
  game_state.hand_count <- game_state.hand_count - 1;
  game_state.hand <- HandPlay.draw_update_hand game_state.deck hand_after;
  game_state.deck <- HandPlay.draw_update_deck game_state.deck hand_after;
  played_score

(** [validate_discard] checks if length of list of discarded cards is valid. *)
let validate_discard cards =
  let len = List.length cards in
  len >= 1 && len <= 5

(** Performs discard operation given that the length of discarded card list is
    valid. *)
let discard_operation input =
  let cards_discarded =
    HandPlay.played_hand game_state.hand (string_to_command input)
  in
  if cards_discarded = [] then (
    print_endline
      "Invalid input! Please enter numbers between 1 and 8 separated by \
       commas, with no repeats. Press any letter to continue.";
    ignore (read_line ()))
  else if not (validate_discard cards_discarded) then (
    print_endline
      "Invalid discard! You can only discard 1-5 cards and must have remaining \
       discards. Press any letter to continue.";
    ignore (read_line ()))
  else (
    print_endline "Hand is updating.";
    game_state.hand <- hand_after_discard cards_discarded game_state.hand [];
    update_hands_and_deck ();
    game_state.n_discards_remain <- game_state.n_discards_remain - 1)

(**[update_wallet_after_game] updates the wallet after a play round if user
   wins, and prints a message if user does not. *)
let update_wallet_after_game () =
  print_endline "============= Wallet Summary ===============";
  if game_state.score_current < game_state.score_needed then
    Printf.printf "You lost so no reward; Current balance is $%d\n"
      (check_balance ())
  else Voucher.update_money true;
  print_endline
    "============================================\n\
     Press any letter to continue >>";
  ignore (read_line ())

(**[discard_option] Decides if eligible for a discard operation given number of
   discards (int) left. *)
let discard_option num_of_discards =
  if num_of_discards = 0 then (
    print_endline
      "No more discards left. Please re-choose. Press any letter to continue.";
    ignore (read_line ()))
  else (
    print_endline
      "Choose up to 5 cards to discard from your hand (which will not \
       contribute to score)! Must be separated by commas. (e.g '1,2,3,4,5').";
    discard_operation (read_line ()))

(**[play_stage] runs one play round. *)
let play_stage () =
  while
    game_state.hand_count <> 0
    && game_state.score_current < game_state.score_needed
  do
    update_hands_and_deck ();
    let input = draw_ui_state Play_Input in
    let card_index = HandPlay.string_to_command input in
    match card_index with
    | [ 0 ] -> discard_option game_state.n_discards_remain
    | _ -> begin
        let cards_played =
          HandPlay.played_hand game_state.hand card_index
          |> List.sort HandPlay.compare_cards_desc
        in
        try
          if cards_played = [] then (
            print_endline ("Invalid input! " ^ read_info_file "data/play.txt");
            ignore (read_line ()))
          else
            let played_score = play_hand cards_played in
            print_endline "Reached";
            let next = draw_ui_state (Play_Turnscore played_score) in
            if next = "p" || next = "P" then ()
            else if next = "i" || next = "I" then
              let _ = draw_ui_state Info in
              ()
            else if next = "j" || next = "J" then
              let _ = draw_ui_state Inventory in
              ()
        with _ ->
          print_endline ("Invalid input! " ^ read_info_file "data/play.txt");
          ignore (read_line ())
      end
  done;
  update_wallet_after_game ()

(**helper for [draw_shop_ui_state]. *)
let shopentry () =
  print_endline "\nWelcome to the Shop!";
  print_endline ("\nYou have a balance of: $" ^ string_of_int (check_balance ()));
  Printf.printf
    "Select a number to buy a joker: \n\
     [8] Exit shop  [7] Refresh Costs: $%d  [6] Buy Vouchers  [5] Buy Planets\n"
    !Voucher.reroll_cost;
  print_endline "";
  Printf.printf "Joker Shop:\n%s\n"
    (get_list Jokers.print_card_simplified !joker_list);
  print_endline ">\n"

(**helper for [draw_shop_ui_state].*)
let shopvoucher () =
  Printf.printf "\nLast Completed Round: %d  | Wallet: $%d\n" game_state.round
    (check_balance ());
  Printf.printf "\nAvailable Vouchers:\n%s\n"
    (get_list Voucher.voucher_to_string !Voucher.available_vouchers);
  print_endline "Select a voucher to purchase or any other key to go back:"

(**helper for [draw_shop_ui_state].*)
let shopplanet () =
  Printf.printf "\nAvailable Planets:\n%s\n"
    (get_list Planet.planet_to_string !Planet.planet_list);
  print_endline "Select a planet to purchase or any other key to go back:"

(**Draw UI states for shop stage based on different stagetype commands which are
   strings. *)
let draw_shop_ui_state stage_type =
  header ();
  let shop_func, fallback =
    match stage_type with
    | Shop_Entry -> (shopentry, fun () -> 8)
    | Shop_Voucher ->
        (shopvoucher, fun () -> failwith "Invalid input entered a second time")
    | Shop_Planet ->
        (shopplanet, fun () -> failwith "Invalid input entered a second time")
    | _ -> failwith "Wrong function to call"
  in
  shop_func ();
  try read_int ()
  with _ -> (
    print_endline "Enter a valid number";
    match read_int_opt () with
    | Some v -> v
    | None -> fallback ())

(**Print a message that user should see before returning or continuing whatever
   previous page they were on.*)
let error_print message =
  Printf.printf "%s. Press any letter to return to shop entry.\n" message;
  ignore (read_line ())

(**[refresh] refreshes the shop. *)
let refresh () = joker_list := Shop.refresh ()

(**[refresh_vouchers] refreshes list of vouchers. *)
let refresh_vouchers () =
  let unused =
    List.filter
      (fun v ->
        not
          (List.exists
             (fun u -> Voucher.voucher_name u = Voucher.voucher_name v)
             !Voucher.used_vouchers))
      Voucher.all_vouchers
  in
  Voucher.available_vouchers :=
    Voucher.take 2 (Jokers.knuth_shuffle_list unused)

(**[purchase_voucher] takes in v as a voucher and does the purchase operation.
*)
let purchase_voucher v =
  if check_balance () - Voucher.voucher_cost v < 0 then
    error_print "Insufficient funds for this voucher"
  else
    let _ = set_amount (check_balance () - Voucher.voucher_cost v) in
    Voucher.apply_voucher v;
    Voucher.used_vouchers := v :: !Voucher.used_vouchers;
    Voucher.available_vouchers :=
      List.filter
        (fun x -> Voucher.voucher_name x <> Voucher.voucher_name v)
        !Voucher.available_vouchers;
    if Voucher.voucher_name v = "Overstock" then refresh () else ();
    error_print "\nYou just bought a voucher!"

(**[purchase_planet] takes in p as a planet and does the purchase operation.*)
let purchase_planet p =
  if set_amount (check_balance () - Planet.planet_cost p) >= 0 then (
    Scoring.add_planet_bonus (Planet.hand_effected p) (Planet.chips p)
      (Planet.mult p);
    Planet.planet_list :=
      List.filter
        (fun x -> Planet.planet_name x <> Planet.planet_name p)
        !Planet.planet_list;
    error_print "\nYou just bought a planet!")
  else error_print "Insufficient funds for this planet"

(**Given the stage type which must be Shop_Planet or Shop_Vouchers, purchase an
   item. *)
let shop_planet_or_voucher stage =
  try
    if stage = Shop_Voucher then
      if !Voucher.available_vouchers = [] then
        error_print "All vouchers have been purchased"
      else
        let choice = draw_shop_ui_state stage - 1 in
        if choice < 0 && choice >= List.length !Voucher.available_vouchers then
          error_print "Invalid voucher selection"
        else
          let v = List.nth !Voucher.available_vouchers choice in
          purchase_voucher v
    else if stage = Shop_Planet then
      if !Planet.planet_list = [] then
        error_print "All vouchers have been purchased"
      else
        let choice = draw_shop_ui_state stage - 1 in
        if choice < 0 && choice >= List.length !Planet.planet_list then
          error_print "Invalid voucher selection"
        else
          let p = List.nth !Planet.planet_list choice in
          purchase_planet p
  with _ -> ()

let update_jokers_after_purchase purchase =
  game_state.jokers <- Inventory.add purchase game_state.jokers;
  print_endline "Press [J] to see joker inventory";
  match read_line () |> lowercase_ascii with
  | "j" ->
      let _ = draw_ui_state Inventory in
      ()
  | _ -> ()

(**[shop_stage] runs a shop round until user enters the exit command. *)
let rec shop_stage () =
  try
    match draw_shop_ui_state Shop_Entry with
    | 8 ->
        print_endline "Exiting shop, press any letter to continue";
        ignore (read_line ())
    | 7 ->
        if set_amount (check_balance () - !Voucher.reroll_cost) < 0 then (
          print_endline
            "Not enough money to refresh list. Press any letter to continue.";
          ignore (read_line ()))
        else ();
        refresh ();
        shop_stage ()
    | 6 ->
        shop_planet_or_voucher Shop_Voucher;
        shop_stage ()
    | 5 ->
        shop_planet_or_voucher Shop_Planet;
        shop_stage ()
    | x when x = 1 || x = 2 || x = 3 || x = 4 -> buy_joker x
    | _ ->
        error_print "Invalid input";
        shop_stage ()
  with
  | Inventory.Full ->
      error_print "Inventory is full!";
      shop_stage ()
  | _ -> shop_stage ()

(**[buy_joker x] buys joker given user selection *)
and buy_joker x =
  try
    let purchase, new_joker_list = Shop.choose !joker_list (x - 1) in
    update_jokers_after_purchase purchase;
    let new_balance = check_balance () in
    Printf.printf "New Balance is: $%d" new_balance;
    print_endline "You bought a new Joker!";
    joker_list := new_joker_list;
    shop_stage ()
  with Shop.InsufficientFunds ->
    error_print "Not enough money";
    shop_stage ()

(**[update_game_state_for_play_round] updates the game_state record before a new
   play round. Takes in unit. *)
let update_game_state_for_play_round () =
  let n_blind_type, n_small_score =
    match game_state.blind_type with
    | Small -> (Mid, game_state.small_score)
    | Mid -> (Big, game_state.small_score)
    | Big -> (Small, game_state.small_score * 2)
  in
  let n_score_needed =
    match n_blind_type with
    | Small -> n_small_score
    | Mid ->
        if n_small_score = 0 then 0
        else float_of_int n_small_score *. 1.5 |> Float.round |> int_of_float
    | Big ->
        if n_small_score = 0 then 0
        else
          float_of_int n_small_score *. 4. /. 2. |> Float.round |> int_of_float
  in
  game_state.deck <- knuth_shuffle_list Card.standard_deck;
  game_state.hand <- [];
  game_state.blind_type <- n_blind_type;
  game_state.small_score <- n_small_score;
  game_state.score_needed <- n_score_needed;
  game_state.score_current <- 0;
  game_state.hand_count <- !Voucher.num_of_hands;
  game_state.n_discards_remain <- game_state.max_discards;
  game_state.round <- game_state.round + 1;
  draw_ui_state ScoreSummary

(**[game_loop] loops the program given command strings, and quits the program if
   given exit command string. *)
let rec game_loop command =
  if game_state.round < 24 then
    match command with
    | "q" | "Q" -> print_endline "Thanks for playing!"
    | "i" | "I" ->
        let _ = draw_ui_state Info in
        game_loop (if game_state.score_current > 0 then "scoresum" else "e")
    | "p" | "P" -> begin
        play_stage ();
        let next_command = update_game_state_for_play_round () in
        refresh ();
        if game_state.blind_type = Big then refresh_vouchers ();
        game_loop next_command
      end
    | "s" | "S" -> begin
        shop_stage ();
        game_loop "e"
      end
    | "e" | "E" -> game_loop (draw_ui_state Entry)
    | "scoresum" -> game_loop (draw_ui_state ScoreSummary)
    | _ -> game_loop (read_line ())
  else print_endline "You beat all the blinds!"

let _ =
  let _ = Wallet.set_amount 5 in

        game_loop "e"
