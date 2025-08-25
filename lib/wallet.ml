let default_reward = 5
let savings = ref 10.
let reset () = savings := 0.

let add_reward () =
  let interest = floor (!savings /. 5.) in
  savings := !savings +. interest +. float_of_int default_reward;
  int_of_float !savings

let check_balance () = int_of_float !savings

let set_amount amount =
  if amount < 0 then -1
  else (
    savings := float_of_int amount;
    int_of_float !savings
  )