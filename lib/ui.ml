let dollars n =
  if n < 0 then Printf.sprintf "-$%d" (-n) else Printf.sprintf "$%d" n

(* A warning line while the restaurant is in debt but not yet bankrupt. *)
let debt_warning state =
  let days = State.days_in_debt state in
  if days = 0 || State.is_bankrupt state then ""
  else
    Printf.sprintf
      "\n\
       In debt: day %d of %d. Get back above $0 or the restaurant goes \
       bankrupt."
      days State.bankruptcy_days

(* A line breaking down who was served, or "" on a day of only regulars. *)
let guests (r : Simulation.day_report) =
  if r.budget_served = 0 && r.critics_served = 0 then ""
  else
    let regulars = r.customers_served - r.budget_served - r.critics_served in
    Printf.sprintf "\nGuests: %d budget, %d regular, %d food critic%s"
      r.budget_served regulars r.critics_served
      (if r.critics_served = 1 then "" else "s")

let format_report (report : Simulation.day_report) state =
  Printf.sprintf
    "\n\
     Day %d\n\
     Customers served: %d of %d\n\
     Turned away: %d%s\n\
     Revenue: $%d\n\
     Tips: $%d\n\
     Ingredients: $%d\n\
     Wages: $%d\n\
     Upkeep: $%d\n\
     Net profit: $%d\n\
     Cash: %s\n\
     Reputation: %d (%+d)%s"
    report.day report.customers_served report.customers_arrived
    report.turned_away (guests report) report.revenue report.tips
    report.ingredient_costs report.wages report.upkeep report.net_profit
    (dollars (State.money state))
    report.reputation report.reputation_change (debt_warning state)

let format_shop state =
  let heading =
    Printf.sprintf "\nShop before day %d | Cash: %s" (State.day state)
      (dollars (State.money state))
  in
  let items =
    List.map
      (fun (item, cost) ->
        Printf.sprintf "  $%d - %s" cost (Shop.describe item))
      Shop.catalog
  in
  let upgrades =
    List.map
      (fun (recipe : State.recipe) ->
        Printf.sprintf "  %s: $%d" recipe.name (Shop.upgrade_cost recipe))
      (State.recipes state)
  in
  let training =
    List.mapi
      (fun i (worker : State.worker) ->
        Printf.sprintf "  %d. %s: $%d" (i + 1) worker.name
          (Shop.train_cost worker))
      (State.workers state)
  in
  let owned =
    List.map (fun (r : State.room) -> Shop.Room r) (State.rooms state)
    @ List.map (fun (p : State.perk) -> Shop.Perk p) (State.perks state)
  in
  let resale =
    List.map
      (fun item ->
        Printf.sprintf "  %s: +$%d" (Shop.item_name item)
          (Shop.resale_value item))
      owned
  in
  let prices =
    List.map
      (fun (r : State.recipe) ->
        let low, high = Shop.price_range r in
        Printf.sprintf "  %s: $%d (normally $%d, can be $%d-$%d)" r.name r.price
          (Shop.list_price r) low high)
      (State.recipes state)
  in
  String.concat "\n"
    ([ heading ] @ items @ [ "Recipe upgrades:" ] @ upgrades
   @ [ "Worker training:" ] @ training
    @ [ "Prices (price <dish> <amount>):" ]
    @ prices
    @ if resale = [] then [] else "Sell back:" :: resale)

let format_status state =
  let menu =
    List.map
      (fun (recipe : State.recipe) ->
        Printf.sprintf "  %s: $%d" recipe.name recipe.price)
      (State.recipes state)
  in
  let staff =
    List.mapi
      (fun i (worker : State.worker) ->
        Printf.sprintf "  %d. %s ($%d/day)" (i + 1) worker.name worker.wage)
      (State.workers state)
  in
  let owned =
    List.map (fun (room : State.room) -> "  " ^ room.name) (State.rooms state)
    @ List.map (fun (perk : State.perk) -> "  " ^ perk.name) (State.perks state)
  in
  String.concat "\n"
    ([
       Printf.sprintf "Day %d | Cash: %s | Seats: %d | Reputation: %d"
         (State.day state)
         (dollars (State.money state))
         (State.seats state) (State.reputation state);
       "Menu:";
     ]
    @ menu @ [ "Staff:" ] @ staff
    @ if owned = [] then [] else "Rooms and perks:" :: owned)

let format_game_over state =
  let ending =
    if State.is_bankrupt state then
      Printf.sprintf
        "Bankrupt! The restaurant ended %d days in a row in debt and closed \
         early."
        State.bankruptcy_days
    else Printf.sprintf "All %d days are done." State.total_days
  in
  Printf.sprintf
    "\n\
     Game over. %s\n\
     Final cash: %s\n\
     Items owned: worth $%d\n\
     Final score: %s\n\
     Reputation: %d"
    ending
    (dollars (State.money state))
    (Shop.asset_value state)
    (dollars (Shop.score state))
    (State.reputation state)

let format_event (e : Events.event) =
  let impacts = function
    | [] -> "nothing happens"
    | l -> String.concat ", " (List.map Events.describe_impact l)
  in
  let body =
    match e.outcome with
    | Events.Good l | Events.Bad l ->
        [ String.capitalize_ascii (impacts l) ^ "." ]
    | Events.Choose choices ->
        "What do you do?"
        :: List.mapi
             (fun i (c : Events.choice) ->
               Printf.sprintf "  %d. %s (%s)" (i + 1) c.label
                 (impacts c.effects))
             choices
  in
  String.concat "\n"
    (Printf.sprintf "\nEvent: %s! %s" e.name e.description :: body)

let difficulty_prompt =
  Printf.sprintf
    "Choose a difficulty:\n\
    \  1. Easy ($%d to start, fewer bad events)\n\
    \  2. Normal ($%d to start)\n\
    \  3. Hard ($%d to start, more events, more of them bad)"
    (Shop.starting_money_for Easy)
    (Shop.starting_money_for Normal)
    (Shop.starting_money_for Hard)

let choice_help count = Printf.sprintf "Enter a number from 1 to %d." count

let format_high_score ~score ~previous =
  match previous with
  | _ when not (High_score.is_new_best score previous) ->
      Printf.sprintf "High score: %s (this game: %s)"
        (dollars (Option.get previous))
        (dollars score)
  | None -> Printf.sprintf "New high score: %s!" (dollars score)
  | Some best ->
      Printf.sprintf "New high score: %s! (the old one was %s)" (dollars score)
        (dollars best)

let help =
  "Commands: buy <item>, upgrade <recipe>, train <number>, fire <number>, sell \
   <room or perk>, price <dish> <amount>, status, save, load, help, next, \
   quit."
