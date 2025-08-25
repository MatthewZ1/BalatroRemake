open Hands

type planet = {
  name : string;
  chips : int;
  mult : float;
  hand : hands;
  description : string;
  cost : int;
  effect : unit -> unit;
}

let make_planet name chips mult hand cost =
  let description =
    Printf.sprintf "Adds %d chips and +%.0f mult to %s" chips mult
      (Hands.hands_to_string hand)
  in
  let rec self =
    {
      name;
      chips;
      mult;
      hand;
      description;
      cost;
      effect =
        (fun () -> Scoring.add_planet_bonus self.hand self.chips self.mult);
    }
  in
  self

let pluto = make_planet "Pluto" 10 1. Hands.HighCard 1
let mercury = make_planet "Mercury" 15 1. Hands.Pair 2
let uranus = make_planet "Uranus" 20 1. Hands.TwoPair 2
let venus = make_planet "Venus" 20 2. Hands.ThreeOfAKind 3
let saturn = make_planet "Saturn" 30 3. Hands.Straight 4
let jupiter = make_planet "Jupiter" 15 2. Hands.Flush 4
let earth = make_planet "Earth" 25 2. Hands.FullHouse 4
let mars = make_planet "Mars" 30 3. Hands.FourOfAKind 7
let neptune = make_planet "Neptune" 40 4. Hands.StraightFlush 8

let all_planets =
  [ pluto; mercury; uranus; venus; saturn; jupiter; earth; mars; neptune ]

let planet_list = ref (Voucher.take 2 (Jokers.knuth_shuffle_list all_planets))
let planet_cost p = p.cost
let planet_description p = p.description
let planet_cost p = p.cost
let planet_name p = p.name
let chips p = p.chips
let mult p = p.mult
let hand_effected p = p.hand
let effect p = p.effect

let planet_to_string p =
  planet_name p ^ "\nDescription: " ^ planet_description p ^ "\nCost: $"
  ^ string_of_int (planet_cost p)

