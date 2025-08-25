open Card

type hands =
  | StraightFlush
  | FourOfAKind
  | FullHouse
  | Flush
  | Straight
  | ThreeOfAKind
  | TwoPair
  | Pair
  | HighCard

let hands_assoc =
  [
    ("StraightFlush", StraightFlush);
    ("FourOfAKind", FourOfAKind);
    ("FullHouse", FullHouse);
    ("Flush", Flush);
    ("Straight", Straight);
    ("ThreeOfAKind", ThreeOfAKind);
    ("TwoPair", TwoPair);
    ("Pair", Pair);
    ("HighCard", HighCard);
  ]

let value_of_high_card (cards : card list) : int list =
  match cards with
  | h :: t -> [ snd (rank_to_string_int (rank_of h)) ]
  | _ -> [ 0 ]

let value_of_pair (cards : card list) : bool * int list =
  let card_ranks =
    List.map (fun c -> (c, snd (rank_to_string_int (rank_of c)))) cards
  in
  let rec find_pair lst =
    match lst with
    | (c1, v1) :: (c2, v2) :: t ->
        if rank_of c1 = rank_of c2 then (true, [ v1; v2 ])
        else find_pair ((c2, v2) :: t)
    | _ -> (false, [ 0 ])
  in
  find_pair card_ranks

let value_of_trips (cards : card list) =
  let card_ranks =
    List.map (fun c -> (c, snd (rank_to_string_int (rank_of c)))) cards
  in
  let rec find_trips lst =
    match lst with
    | (c1, v1) :: (c2, v2) :: (c3, v3) :: t ->
        if rank_of c1 = rank_of c2 && rank_of c1 = rank_of c3 then
          (true, [ v1; v2; v3 ])
        else find_trips ((c2, v2) :: (c3, v3) :: t)
    | _ -> (false, [ 0 ])
  in
  find_trips card_ranks

let value_of_two_pair (cards : card list) : bool * int list =
  let map_list lst =
    List.map (fun x -> snd (rank_to_string_int (rank_of x))) lst
  in
  match cards with
  | [ h; h1; h2; h3 ] ->
      if rank_of h = rank_of h1 && rank_of h2 = rank_of h3 then
        (true, map_list [ h; h1; h2; h3 ])
      else (false, [ 0 ])
  | h :: h1 :: h2 :: h3 :: h4 :: _ ->
      if rank_of h = rank_of h1 && rank_of h2 = rank_of h3 then
        (true, map_list [ h; h1; h2; h3 ])
      else if rank_of h = rank_of h1 && rank_of h3 = rank_of h4 then
        (true, map_list [ h; h1; h3; h4 ])
      else if rank_of h1 = rank_of h2 && rank_of h3 = rank_of h4 then
        (true, map_list [ h1; h2; h3; h4 ])
      else (false, [ 0 ])
  | _ -> (false, [ 0 ])

let value_of_quads (cards : card list) : bool * int list =
  let rec find_quads lst =
    match lst with
    | c1 :: c2 :: c3 :: c4 :: t ->
        if
          rank_of c1 = rank_of c2
          && rank_of c1 = rank_of c3
          && rank_of c1 = rank_of c4
        then
          ( true,
            List.map
              (fun c -> snd (rank_to_string_int (rank_of c)))
              [ c1; c2; c3; c4 ] )
        else find_quads (c2 :: c3 :: c4 :: t)
    | _ -> (false, [ 0 ])
  in
  find_quads cards

let value_of_five_combo cards =
  match cards with
  | h :: h1 :: h2 :: h3 :: h4 :: t ->
      List.map (fun x -> snd (rank_to_string_int (rank_of x))) cards
  | _ -> failwith "Wrong function call"

let is_flush (cards : card list) =
  match cards with
  | h :: h1 :: h2 :: h3 :: h4 :: t ->
      suit_of h = suit_of h1
      && suit_of h = suit_of h2
      && suit_of h = suit_of h3
      && suit_of h = suit_of h4
  | _ -> false

let is_straight cards =
  let unique_sorted =
    cards
    |> List.map (fun (r, _) -> snd (rank_to_string_int r))
    |> List.sort_uniq compare
  in
  match unique_sorted with
  | [ a; b; c; d; e ] ->
      (b = a + 1 && c = b + 1 && d = c + 1 && e = d + 1)
      || unique_sorted = [ 2; 3; 4; 5; 14 ]
  | _ -> false

let is_house cards =
  match cards with
  | [ h; h1; h2; h3; h4 ] ->
      rank_of h = rank_of h1
      && rank_of h = rank_of h2
      && rank_of h3 = rank_of h4
      || rank_of h = rank_of h1
         && rank_of h2 = rank_of h3
         && rank_of h2 = rank_of h4
  | _ -> false

let determine_hand card_list =
  let three =
    if fst (value_of_trips card_list) then ThreeOfAKind
    else if fst (value_of_two_pair card_list) then TwoPair
    else if fst (value_of_pair card_list) then Pair
    else HighCard
  in
  match List.length card_list with
  | 1 -> HighCard
  | 2 -> if fst (value_of_pair card_list) then Pair else HighCard
  | 3 -> three
  | 4 -> if fst (value_of_quads card_list) then FourOfAKind else three
  | 5 ->
      if is_flush card_list && is_straight card_list then StraightFlush
      else if fst (value_of_quads card_list) then FourOfAKind
      else if is_house card_list then FullHouse
      else if is_flush card_list then Flush
      else if is_straight card_list then Straight
      else three
  | _ -> failwith "Invalid"

let string_to_hands = string_to_variant hands_assoc
let hands_to_string = variant_to_string hands_assoc
