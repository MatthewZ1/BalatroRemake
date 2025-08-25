open Jokers
open Card

exception Empty
exception Full

let inventory_size = ref 5
let empty : joker list = []
let is_empty (lst : joker list) = lst = []

let add card (list : joker list) =
  if List.length list >= !inventory_size then raise Full else card :: list
