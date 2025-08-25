open Card
open Hands

let empty = []
let hand_limit = ref 8
let hand_size = List.length

let compare_cards_desc (c1 : card) (c2 : card) =
  match (c1, c2) with
  | (r1, _), (r2, _) -> compare r2 r1

let string_to_command str =
  try str |> String.split_on_char ',' |> List.map int_of_string
  with Failure _ -> []

let card_at index hand = try Some (List.nth hand (index - 1)) with _ -> None

let has_repeats lst =
  let rec check seen = function
    | [] -> false
    | h :: t -> if List.mem h seen then true else check (h :: seen) t
  in
  check [] lst

let played_hand hand command_list =
  if has_repeats command_list then []
  else
    let is_valid_index idx = idx >= 1 && idx <= 8 in
    let selected_cards =
      command_list |> List.filter is_valid_index
      |> List.filter_map (fun idx -> card_at idx hand)
    in
    if List.length selected_cards = List.length command_list then selected_cards
    else []

let rec draw_update_deck deck hand =
  if hand_size hand >= !hand_limit then deck
  else
    match deck with
    | [] -> []
    | h :: t -> draw_update_deck t (hand @ [ h ])

let rec draw_update_hand deck hand =
  if hand_size hand >= !hand_limit then List.sort compare_cards_desc hand
  else
    match deck with
    | [] -> List.sort compare_cards_desc hand
    | h :: t -> draw_update_hand t (hand @ [ h ])

let hand_after_discard discards hand _ =
  hand
  |> List.filter (fun card -> not (List.mem card discards))
  |> List.sort compare_cards_desc
