type suit =
  | Diamonds
  | Clubs
  | Hearts
  | Spades

type rank =
  | Two
  | Three
  | Four
  | Five
  | Six
  | Seven
  | Eight
  | Nine
  | Ten
  | Jack
  | Queen
  | King
  | Ace

type card = rank * suit

let rank_assoc =
  [
    ("Two", Two, 2);
    ("Three", Three, 3);
    ("Four", Four, 4);
    ("Five", Five, 5);
    ("Six", Six, 6);
    ("Seven", Seven, 7);
    ("Eight", Eight, 8);
    ("Nine", Nine, 9);
    ("Ten", Ten, 10);
    ("Jack", Jack, 11);
    ("Queen", Queen, 12);
    ("King", King, 13);
    ("Ace", Ace, 14);
  ]

let suit_assoc =
  [
    ("Diamonds", Diamonds);
    ("Clubs", Clubs);
    ("Hearts", Hearts);
    ("Spades", Spades);
  ]

let string_to_variant assoc s =
  try List.assoc s assoc
  with _ -> failwith ("Unrecognized string: " ^ s)

let variant_to_string assoc v =
  try List.find (fun (_, v') -> v = v') assoc |> fst
  with _ -> failwith "Unrecognized variant"

let all_suits = List.map snd suit_assoc
let all_ranks = List.map (fun (_, r, _) -> r) rank_assoc

let standard_deck : card list =
  List.flatten
    (List.map (fun s -> List.map (fun r -> (r, s)) all_ranks) all_suits)

let create_card (rank : string) (suit : string) : card =
  let r =
    try List.find (fun (s, _, _) -> s = rank) rank_assoc |> fun (_, r, _) -> r
    with _ -> failwith ("Wrong Rank: " ^ rank)
  in
  let s = string_to_variant suit_assoc suit in
  (r, s)

let rank_of card = fst card
let suit_of card = snd card

let rank_to_string_int (r : rank) : string * int =
  try List.find (fun (_, r', _) -> r = r') rank_assoc |> fun (s, _, i) -> (s, i)
  with _ -> failwith "Invalid rank"

let string_to_suit = string_to_variant suit_assoc
let suit_to_string = variant_to_string suit_assoc
